defmodule Exhub.Redaction.Vault do
  @moduledoc """
  Masks values stored in `SecretVault` inside MCP tool responses.

  This is the envless redactor adapted to Elixir: a cached matcher is built from
  the vault (key + decrypted value), sorted longest-value-first, and every
  occurrence of a stored value in a response is replaced with `[REDACTED:KEY]`.

  ## Why

  A tool can echo a live credential without knowing it: `execute_command` runs
  `env`, `read_file` reads a `.env`, `web_fetch` reflects a request, an upstream
  MCP server logs its own config. Pattern-based scrubbing (`Exhub.Redaction`,
  `Exhub.Redaction.Scrub`) only knows token *shapes*; it cannot recognise a key
  whose format it does not model. Here the value itself is the signal, so the
  match is exact and nothing depends on a heuristic.

  ## Matching rules (ported from envless)

  - values shorter than `:min_secret_len` are ignored — masking a short value
    would rewrite ordinary output for no security gain
  - a value equal to the OS user, login name or home-directory basename is also
    skipped: a vault can mix credentials with identifiers (a password that *is*
    the login name), and masking the user name would rewrite every path
  - entries are matched longest-value-first, so a secret that contains another
    is masked whole instead of split
  - the placeholder `[REDACTED:KEY]` does not contain the value, so masking is
    idempotent

  ## Performance

  The values are compiled once per response into a single
  `:binary.compile_pattern/1`, and each string is scanned with one
  `:binary.matches/2` call. The hot path — a string that contains no secret —
  therefore costs one pass over the string instead of one pass per stored value.
  When a stored value is a prefix of another, the compiled pattern cannot
  guarantee longest-first, so that (rare) entry set falls back to the per-entry
  matcher that resolves overlaps explicitly.

  ## Boundary

  The mask runs at the two places every `tools/call` response leaves ExHub:
  `Exhub.MCP.ConcurrentToolDispatcher` (all `/*.mcp` and `/mcp-hub` endpoints)
  and `Exhub.MCP.Hub.ProxyPlug` (virtual `/:group/mcp` routes). It walks the
  decoded term — not the encoded JSON — so a secret is matched against its raw
  bytes even when JSON would escape it. Map keys are left alone; `image` /
  `audio` content parts are skipped so base64 payloads are never corrupted.

  The matcher lives in `:persistent_term`, so a tool response pays one hash
  lookup, not a vault decrypt. `refresh/0` rebuilds it at boot and whenever keys
  are reloaded (`Exhub.Router.Config.reload_from_scr/0`), so a rotated value is
  masked by its new bytes and the old one stops being a target.
  """

  require Logger

  defmodule Matcher do
    @moduledoc false
    defstruct entries: [], pattern: nil, by_value: %{}, conflict?: false

    @type t :: %__MODULE__{
            entries: [map()],
            pattern: term(),
            by_value: %{optional(binary()) => binary()},
            conflict?: boolean()
          }
  end

  @persistent_key {__MODULE__, :entries}
  @prefix "[REDACTED:"
  @suffix "]"

  @defaults [enabled: true, min_secret_len: 12, exclude_keys: []]

  @doc "Effective configuration, merging `:exhub, Exhub.Redaction.Vault` over defaults."
  @spec config() :: keyword()
  def config, do: Keyword.merge(@defaults, Application.get_env(:exhub, __MODULE__, []))

  @doc "Whether masking is on at all."
  @spec enabled?() :: boolean()
  def enabled?, do: Keyword.get(config(), :enabled, true)

  @doc "Shortest stored value that is masked."
  @spec min_secret_len() :: non_neg_integer()
  def min_secret_len, do: Keyword.get(config(), :min_secret_len, 12)

  @doc "Vault keys whose values are never masked."
  @spec exclude_keys() :: [String.t()]
  def exclude_keys, do: Keyword.get(config(), :exclude_keys, [])

  @doc """
  Rebuilds the cached matcher from the vault.

  Safe to call when the vault is unavailable: the matcher is then emptied and
  masking becomes a no-op. Never raises.
  """
  @spec refresh() :: :ok
  def refresh do
    pairs =
      case vault_pairs() do
        {:ok, pairs} -> pairs
        :error -> []
      end

    load_entries(pairs)
  rescue
    e ->
      Logger.warning("[Redaction.Vault] refresh failed: #{Exception.message(e)}")
      load_entries([])
  end

  @doc """
  Replaces the cache with a matcher compiled from `pairs`.

  `pairs` is a list of `{key, value}`; short values, excluded keys and OS
  identity values are dropped. Exposed for tests and `refresh/0`.
  """
  @spec load_entries([{binary(), binary()}]) :: :ok
  def load_entries(pairs) when is_list(pairs) do
    :persistent_term.put(@persistent_key, build_matcher(compile(pairs)))
    :ok
  end

  @doc "Cached matcher, lazily refreshed once if the cache is absent."
  @spec matcher() :: Matcher.t()
  def matcher do
    case :persistent_term.get(@persistent_key, :missing) do
      :missing ->
        refresh()
        :persistent_term.get(@persistent_key, %Matcher{})

      matcher ->
        matcher
    end
  end

  @doc "Compiled entries, lazily refreshed once if the cache is absent."
  @spec entries() :: [map()]
  def entries, do: matcher().entries

  @doc "Masks a binary; non-binaries pass through unchanged."
  @spec mask(term()) :: term()
  def mask(text) when is_binary(text) do
    if enabled?(), do: walk(text, matcher()), else: text
  end

  def mask(other), do: other

  @doc """
  Recursively masks every string value in a tool response term.

  Map keys, non-string terms and `image`/`audio` content parts are preserved.
  """
  @spec mask_term(term()) :: term()
  def mask_term(term) do
    if enabled?(), do: walk(term, matcher()), else: term
  end

  @doc """
  Masks a term with an explicit target: a compiled `Matcher` or an entry list.

  Used by tests and the benchmark; `mask_term/1` uses the cached matcher.
  """
  @spec mask_term(term(), Matcher.t() | [map()] | []) :: term()
  def mask_term(term, []), do: term
  def mask_term(term, %Matcher{} = matcher), do: walk(term, matcher)
  def mask_term(term, entries) when is_list(entries), do: walk(term, build_matcher(entries))

  # --- Compilation ---

  defp compile(pairs) do
    min_len = min_secret_len()
    excluded = MapSet.new(exclude_keys())
    identities = identity_values()

    pairs
    |> Enum.reject(fn {key, _value} -> MapSet.member?(excluded, key) end)
    |> Enum.flat_map(&variants/1)
    |> Enum.filter(fn {_key, value} -> byte_size(value) >= min_len end)
    |> Enum.reject(fn {_key, value} -> MapSet.member?(identities, value) end)
    |> Enum.uniq_by(fn {_key, value} -> value end)
    |> Enum.sort_by(fn {key, value} -> {-byte_size(value), key} end)
    |> Enum.map(fn {key, value} -> %{key: key, value: value} end)
  end

  # A stored value may carry a trailing newline (a file written with `echo`).
  # Match both the raw bytes and the trimmed form so a tool echoing the value
  # the way the app reads it is still caught.
  defp variants({key, value}) when is_binary(value) do
    trimmed = String.trim(value)

    cond do
      trimmed == value -> [{key, value}]
      trimmed == "" -> [{key, value}]
      true -> [{key, value}, {key, trimmed}]
    end
  end

  defp variants(_pair), do: []

  defp build_matcher([]), do: %Matcher{}

  defp build_matcher(entries) do
    if prefix_conflict?(entries) do
      # One stored value is a prefix of another: the compiled multi-pattern does
      # not promise longest-first, so resolve overlaps explicitly.
      %Matcher{entries: entries, conflict?: true}
    else
      values = Enum.map(entries, & &1.value)

      %Matcher{
        entries: entries,
        pattern: :binary.compile_pattern(values),
        by_value: Map.new(entries, fn entry -> {entry.value, entry.key} end)
      }
    end
  end

  defp prefix_conflict?(entries) do
    values = Enum.map(entries, & &1.value)

    Enum.any?(values, fn a ->
      Enum.any?(values, fn b -> byte_size(b) > byte_size(a) and String.starts_with?(b, a) end)
    end)
  end

  defp identity_values do
    [
      System.get_env("USER"),
      System.get_env("LOGNAME"),
      home_basename()
    ]
    |> Enum.filter(&(is_binary(&1) and &1 != ""))
    |> MapSet.new()
  end

  defp home_basename do
    case System.user_home() do
      nil -> nil
      home -> Path.basename(home)
    end
  rescue
    _ -> nil
  end

  # --- Masking ---

  defp walk(term, _matcher) when is_number(term) or is_atom(term), do: term

  defp walk(term, matcher) when is_binary(term), do: mask_binary(term, matcher)

  defp walk(%{__struct__: _} = term, _matcher), do: term

  defp walk(%{"type" => type} = part, _matcher) when type in ["image", "audio"], do: part

  defp walk(%{} = map, matcher) do
    Map.new(map, fn {key, value} -> {key, walk(value, matcher)} end)
  end

  defp walk(list, matcher) when is_list(list), do: Enum.map(list, &walk(&1, matcher))

  defp walk(other, _matcher), do: other

  defp mask_binary(text, %Matcher{entries: []}), do: text

  defp mask_binary(text, %Matcher{conflict?: true, entries: entries}),
    do: mask_by_entry(text, entries)

  defp mask_binary(text, %Matcher{pattern: pattern, by_value: by_value}) do
    case :binary.matches(text, pattern) do
      [] -> text
      matches -> rebuild_fast(text, matches, by_value)
    end
  end

  # Fast path: matches are leftmost, non-overlapping and unique (no prefix
  # conflicts), so each hit maps straight to its key.
  defp rebuild_fast(text, matches, by_value) do
    {segments, cursor} =
      Enum.reduce(matches, {[], 0}, fn {start, len}, {acc, cursor} ->
        if start < cursor do
          {acc, cursor}
        else
          value = binary_part(text, start, len)
          key = Map.fetch!(by_value, value)
          piece = binary_part(text, cursor, start - cursor)
          {[[piece, @prefix <> key <> @suffix] | acc], start + len}
        end
      end)

    tail = binary_part(text, cursor, byte_size(text) - cursor)
    IO.iodata_to_binary([Enum.reverse(segments), tail])
  end

  # Fallback for entry sets with prefix conflicts: scan per value, prefer the
  # longest match at each position, and drop overlaps.
  defp mask_by_entry(text, entries) do
    matches =
      entries
      |> Enum.flat_map(fn %{key: key, value: value} ->
        text
        |> :binary.matches(value)
        |> Enum.map(fn {start, len} -> {start, len, key} end)
      end)
      |> Enum.sort_by(fn {start, len, key} -> {start, -len, key} end)

    case matches do
      [] -> text
      _ -> rebuild_entries(text, matches)
    end
  end

  defp rebuild_entries(text, matches) do
    {segments, cursor} =
      Enum.reduce(matches, {[], 0}, fn {start, len, key}, {acc, cursor} ->
        if start < cursor do
          {acc, cursor}
        else
          piece = binary_part(text, cursor, start - cursor)
          {[[piece, @prefix <> key <> @suffix] | acc], start + len}
        end
      end)

    tail = binary_part(text, cursor, byte_size(text) - cursor)
    IO.iodata_to_binary([Enum.reverse(segments), tail])
  end

  # --- Vault access ---

  defp vault_pairs do
    case SecretVault.Config.fetch_from_current_env(:exhub) do
      {:ok, config} ->
        case SecretVault.list(config) do
          {:ok, names} ->
            pairs =
              for name <- names,
                  value = fetch_secret(config, name),
                  is_binary(value),
                  value != "" do
                {name, value}
              end

            {:ok, pairs}

          _ ->
            :error
        end

      _ ->
        :error
    end
  rescue
    _ -> :error
  end

  defp fetch_secret(config, name) do
    case SecretVault.fetch(config, name) do
      {:ok, value} -> value
      _ -> nil
    end
  end
end
