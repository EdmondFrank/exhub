defmodule Exhub.DiffFilter do
  @moduledoc """
  Purpose filter for unified diffs, powered by the Smart Decide (System One)
  decision model.

  A review diff can carry hundreds of hunks, most of them unrelated to what the
  reviewer is currently looking at. This module adds an opt-in pass that judges
  every hunk against a free-form review focus (`purpose`) and keeps only the
  hunks the model considers relevant. It is used by the Gitee dashboard's
  pull-request diff and by `POST /diff/filter`, which serves arbitrary diffs
  from a normal Magit buffer:

      diff -> parse/1              # files + hunks
           -> one `noul` per hunk  # "does this hunk serve the focus?"
           -> render/1             # a valid unified diff with the kept hunks

  Each hunk is sent as its own request, because System One evaluates one `state`
  per call. Judgments run concurrently (`Task.async_stream`) and the pass
  degrades gracefully:

    * a per-hunk failure is treated as *relevant* (fail-open, preserving recall)
      and counted in `"hunks_failed"`;
    * binary / rename / mode-only files have no hunks and are always kept;
    * if *no* hunk is judged relevant the original diff is returned with
      `"fallback" => true`;
    * a blank purpose, a non-diff body, a diff with no hunks, or a diff with
      more than `:max_hunks` hunks skips the pass (`"applied" => false`) and
      returns the original diff unchanged.

  Configuration lives under `:exhub, Exhub.DiffFilter`; in-code defaults
  apply when it is absent. The default model is `d3-flash`, the faster sibling
  of the decision model ExHub uses on its `noul` gates.
  """

  require Logger

  alias Exhub.MCP.Tools.SmartDecide

  @defaults [
    enabled: true,
    model: "d3-flash",
    threshold: 0.5,
    max_concurrency: 8,
    timeout: 30_000,
    state_char_limit: 6000,
    purpose_char_limit: 2000,
    max_hunks: 120,
    fallback: true
  ]

  @hunk_re ~r/\A@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@/
  @git_file_re ~r/\Adiff --git a\/(.+) b\/(.+)\z/

  @type stats :: %{String.t() => term()}

  @doc """
  Returns the effective configuration, merging `:exhub,
  Exhub.DiffFilter` over the in-code defaults.
  """
  @spec config() :: keyword()
  def config do
    Keyword.merge(@defaults, Application.get_env(:exhub, __MODULE__, []))
  end

  @doc "Whether the purpose filter is enabled by default."
  @spec enabled?(keyword()) :: boolean()
  def enabled?(opts \\ []) do
    Keyword.get(opts, :enabled, Keyword.get(config(), :enabled, true))
  end

  @doc """
  Filters `diff` down to the hunks Smart Decide judges relevant to `purpose`.

  Returns `{:ok, %{"diff" => filtered, "filter" => stats}}`. The stats map
  reports whether the pass ran (`"applied"`), the counts of kept / dropped /
  failed hunks, and a `"reason"` when it was skipped. A decider error never
  fails the request: the diff is returned unchanged.

  Options (all default to the corresponding config value):

    * `:decider` — `(state, questions, opts -> {:ok, result} | {:error, msg})`,
      defaults to `&Exhub.MCP.Tools.SmartDecide.decide/3`. Injectable so tests
      can avoid network calls.
    * `:model` — System One model id (default `d3-flash`).
    * `:threshold` — minimum `noul` probability to keep a hunk (`0.5`).
    * `:max_concurrency` — concurrent System One requests (`8`).
    * `:timeout` — per-request timeout in milliseconds (`30_000`).
    * `:state_char_limit` — max characters of a hunk sent as `state` (`6000`).
    * `:purpose_char_limit` — max characters of the focus in `instructions`
      (`2000`).
    * `:max_hunks` — skip filtering above this many hunks (`120`).
    * `:fallback` — return the original diff when nothing is relevant (`true`).
    * `:enabled` — override the configured master switch.
  """
  @spec filter(String.t(), String.t() | nil, keyword()) ::
          {:ok, %{String.t() => term()}} | {:error, String.t()}
  def filter(diff, purpose, opts \\ []) when is_binary(diff) do
    purpose = normalize_purpose(purpose)
    parsed = parse(diff)
    total = length(parsed_hunks(parsed))

    cond do
      not enabled?(opts) ->
        passthrough(diff, parsed, purpose, opts, "disabled")

      purpose == "" ->
        passthrough(diff, parsed, purpose, opts, "no purpose")

      parsed.files == [] ->
        passthrough(diff, parsed, purpose, opts, "not a unified diff")

      total == 0 ->
        passthrough(diff, parsed, purpose, opts, "no hunks")

      total > max_hunks(opts) ->
        passthrough(diff, parsed, purpose, opts, "too many hunks")

      true ->
        apply_filter(parsed, purpose, opts, total)
    end
  end

  @doc """
  Splits a unified diff into its preamble and file blocks.

  Each file keeps its header lines, its hunks (header + body lines) and the
  path extracted from the `diff --git` line (or from `+++` in a non-git diff).
  Exposed for tests.
  """
  @spec parse(String.t()) :: %{
          raw: String.t(),
          preamble: [String.t()],
          files: [map()]
        }
  def parse(diff) when is_binary(diff) do
    lines = String.split(diff, "\n", trim: false)
    git? = Enum.any?(lines, &String.starts_with?(&1, "diff --git "))

    {files, current, preamble} = do_parse(lines, git?, [], nil, [])

    files =
      case current do
        nil -> files
        file -> [finalize_file(file) | files]
      end

    %{raw: diff, preamble: Enum.reverse(preamble), files: Enum.reverse(files)}
  end

  @doc """
  Renders a parsed diff back to text, dropping the hunks whose `:keep` flag is
  false and the file blocks left without any kept hunk. Exposed for tests.
  """
  @spec render(%{
          raw: String.t(),
          preamble: [String.t()],
          files: [map()]
        }) :: String.t()
  def render(%{preamble: preamble, files: files}) do
    (preamble ++ Enum.flat_map(files, &render_file/1))
    |> Enum.join("\n")
  end

  # --- Filtering ---

  defp apply_filter(parsed, purpose, opts, total) do
    decider = Keyword.get(opts, :decider, &SmartDecide.decide/3)
    threshold = Keyword.get(opts, :threshold, Keyword.fetch!(@defaults, :threshold))
    hunks = parsed_hunks(parsed)

    results = judge_all(hunks, purpose, opts, decider, threshold)

    verdicts =
      Map.new(results, fn {ref, verdict, reason} ->
        {ref, {verdict, reason}}
      end)

    filtered = mark(parsed, verdicts)

    relevant =
      Enum.count(results, fn {_ref, verdict, reason} -> verdict == :keep and reason == nil end)

    failed = Enum.count(results, fn {_ref, _verdict, reason} -> reason != nil end)
    dropped = Enum.count(results, fn {_ref, verdict, _reason} -> verdict == :drop end)
    kept = relevant + failed

    cond do
      kept == 0 and fallback?(opts) ->
        Logger.debug(
          "[DiffFilter] nothing relevant for #{inspect(purpose)} — returning the full diff"
        )

        stats =
          stats(parsed, purpose, opts, %{
            "applied" => true,
            "hunks_judged" => total,
            "hunks_relevant" => 0,
            "hunks_dropped" => dropped,
            "hunks_failed" => failed,
            "hunks_kept" => total,
            "files_kept" => length(parsed.files),
            "fallback" => true
          })

        {:ok, %{"diff" => parsed.raw, "filter" => stats}}

      true ->
        stats =
          stats(filtered, purpose, opts, %{
            "applied" => true,
            "hunks_judged" => total,
            "hunks_relevant" => relevant,
            "hunks_dropped" => dropped,
            "hunks_failed" => failed,
            "hunks_kept" => kept,
            "files_kept" => files_kept(filtered),
            "fallback" => false
          })

        if failed > 0 do
          Logger.debug("[DiffFilter] #{failed} judgment(s) failed (kept as relevant)")
        end

        {:ok, %{"diff" => render(filtered), "filter" => stats}}
    end
  end

  defp passthrough(diff, parsed, purpose, opts, reason) do
    stats =
      stats(parsed, purpose, opts, %{
        "applied" => false,
        "reason" => reason,
        "hunks_kept" => length(parsed_hunks(parsed)),
        "hunks_relevant" => length(parsed_hunks(parsed)),
        "files_kept" => length(parsed.files)
      })

    {:ok, %{"diff" => diff, "filter" => stats}}
  end

  defp stats(parsed, purpose, opts, overrides) do
    total = length(parsed_hunks(parsed))

    base = %{
      "enabled" => enabled?(opts),
      "applied" => false,
      "purpose" => purpose,
      "model" => model(opts),
      "hunks_total" => total,
      "hunks_judged" => 0,
      "hunks_relevant" => total,
      "hunks_dropped" => 0,
      "hunks_failed" => 0,
      "hunks_kept" => total,
      "files_total" => length(parsed.files),
      "files_kept" => length(parsed.files),
      "fallback" => false,
      "reason" => nil
    }

    Map.merge(base, overrides)
  end

  defp files_kept(parsed) do
    Enum.count(parsed.files, fn file ->
      file.hunks == [] or Enum.any?(file.hunks, &Map.get(&1, :keep, true))
    end)
  end

  defp mark(parsed, verdicts) do
    files =
      parsed.files
      |> Enum.with_index()
      |> Enum.map(fn {file, file_index} ->
        hunks =
          file.hunks
          |> Enum.with_index()
          |> Enum.map(fn {hunk, hunk_index} ->
            Map.put(hunk, :keep, keep?(verdicts, {file_index, hunk_index}))
          end)

        %{file | hunks: hunks}
      end)

    %{parsed | files: files}
  end

  defp keep?(verdicts, ref) do
    case Map.get(verdicts, ref) do
      {:keep, _reason} -> true
      {:drop, _reason} -> false
      nil -> true
    end
  end

  defp parsed_hunks(%{files: files}) do
    files
    |> Enum.with_index()
    |> Enum.flat_map(fn {file, file_index} ->
      file.hunks
      |> Enum.with_index()
      |> Enum.map(fn {hunk, hunk_index} ->
        hunk
        |> Map.put(:ref, {file_index, hunk_index})
        |> Map.put(:path, file.path)
      end)
    end)
  end

  # --- Judging ---

  defp judge_all(hunks, purpose, opts, decider, threshold) do
    decide_opts =
      case model(opts) do
        model when is_binary(model) and model != "" -> [model: model, compact: true]
        _ -> [compact: true]
      end

    state_limit =
      Keyword.get(opts, :state_char_limit, Keyword.fetch!(@defaults, :state_char_limit))

    purpose_limit =
      Keyword.get(opts, :purpose_char_limit, Keyword.fetch!(@defaults, :purpose_char_limit))

    max_concurrency =
      Keyword.get(opts, :max_concurrency, Keyword.fetch!(@defaults, :max_concurrency))

    timeout = Keyword.get(opts, :timeout, Keyword.fetch!(@defaults, :timeout))
    instructions = instructions(purpose, purpose_limit)

    hunks
    |> Task.async_stream(
      fn hunk ->
        judge(hunk, instructions, state_limit, threshold, decider, decide_opts)
      end,
      max_concurrency: max_concurrency,
      timeout: timeout,
      on_timeout: :kill_task,
      ordered: true
    )
    |> Enum.zip(hunks)
    |> Enum.map(fn
      {{:ok, result}, _hunk} -> result
      {{:exit, reason}, hunk} -> {hunk.ref, :keep, {:timeout, reason}}
    end)
  end

  defp judge(hunk, instructions, state_limit, threshold, decider, decide_opts) do
    state = build_state(hunk, state_limit)

    questions = %{
      "relevant" => %{"type" => "noul", "instructions" => instructions}
    }

    case safe_decide(decider, state, questions, decide_opts) do
      {:ok, result} ->
        if relevant?(result, threshold), do: {hunk.ref, :keep, nil}, else: {hunk.ref, :drop, nil}

      {:error, reason} ->
        {hunk.ref, :keep, reason}
    end
  end

  defp safe_decide(decider, state, questions, decide_opts) do
    case decider.(state, questions, decide_opts) do
      {:ok, result} -> {:ok, result}
      {:error, reason} -> {:error, reason}
      other -> {:error, {:unexpected_decider_result, other}}
    end
  rescue
    error -> {:error, Exception.message(error)}
  catch
    kind, reason -> {:error, {kind, reason}}
  end

  @doc false
  def relevant?(%{"answers" => answers}, threshold) when is_map(answers) do
    case Map.get(answers, "relevant") do
      answer when is_map(answer) -> noul_probability(answer) >= threshold
      _ -> true
    end
  end

  def relevant?(_result, _threshold), do: true

  defp noul_probability(answer) when is_map(answer) do
    probabilities = Map.get(answer, "probabilities", %{})

    cond do
      is_number(Map.get(answer, "noul")) -> Map.get(answer, "noul")
      is_number(Map.get(probabilities, "true")) -> Map.get(probabilities, "true")
      is_number(Map.get(answer, "score")) -> Map.get(answer, "score")
      Map.get(answer, "choice") in ["no", "false", false] -> 0.0
      true -> 1.0
    end
  end

  defp noul_probability(_answer), do: 1.0

  defp build_state(hunk, limit) do
    path = hunk.path || "unknown"

    ("File: #{path}\nHunk: #{hunk.header}\n" <> Enum.join(hunk.body, "\n"))
    |> truncate_middle(limit)
  end

  defp instructions(purpose, limit) do
    focus = purpose |> to_string() |> String.trim() |> truncate_tail(limit)

    ~s(Decide whether the diff hunk in the state serves this review focus: "#{focus}". ) <>
      "Answer yes if the hunk implements, supports, tests, documents or is otherwise " <>
      "required by that focus — partial matches and sensible intermediate steps count. " <>
      "Answer no only if the hunk is clearly unrelated to the focus. When unsure, answer yes."
  end

  defp normalize_purpose(nil), do: ""

  defp normalize_purpose(purpose) when is_binary(purpose), do: String.trim(purpose)

  defp normalize_purpose(purpose), do: purpose |> to_string() |> String.trim()

  defp model(opts) do
    Keyword.get(opts, :model) || Keyword.get(config(), :model) ||
      Keyword.fetch!(@defaults, :model)
  end

  defp max_hunks(opts) do
    Keyword.get(opts, :max_hunks, Keyword.get(config(), :max_hunks, 120))
  end

  defp fallback?(opts) do
    Keyword.get(opts, :fallback, Keyword.get(config(), :fallback, true))
  end

  defp truncate_tail(text, limit) when is_integer(limit) and limit > 0 do
    if String.length(text) > limit,
      do: String.slice(text, 0, limit) <> "…",
      else: text
  end

  defp truncate_tail(text, _limit), do: text

  # Keep the beginning and the end of an oversized hunk: the first lines show
  # what changed and the last lines complete the hunk.
  defp truncate_middle(text, limit) when is_integer(limit) and limit > 0 do
    if String.length(text) > limit do
      head = div(limit * 3, 5)
      tail = limit - head - 1
      String.slice(text, 0, head) <> "…" <> String.slice(text, -tail, tail)
    else
      text
    end
  end

  defp truncate_middle(text, _limit), do: text

  # --- Parsing ---

  defp do_parse([], _git?, files, current, preamble), do: {files, current, preamble}

  defp do_parse([line | rest], true, files, current, preamble) do
    if String.starts_with?(line, "diff --git ") do
      files = close_file(files, current)
      do_parse(rest, true, files, new_file(line, rest), preamble)
    else
      consume(line, rest, true, files, current, preamble)
    end
  end

  defp do_parse([line | rest], false, files, current, preamble) do
    if non_git_file_start?(line, rest) and hunk_boundary?(current) do
      files = close_file(files, current)
      do_parse(rest, false, files, new_file(line, rest), preamble)
    else
      consume(line, rest, false, files, current, preamble)
    end
  end

  defp consume(line, rest, git?, files, nil, preamble) do
    do_parse(rest, git?, files, nil, [line | preamble])
  end

  defp consume(line, rest, git?, files, %{mode: :header} = current, preamble) do
    if hunk_start?(line) do
      hunk = new_hunk(line)
      do_parse(rest, git?, files, %{current | mode: :hunk, pending_hunk: hunk}, preamble)
    else
      do_parse(rest, git?, files, %{current | header: [line | current.header]}, preamble)
    end
  end

  defp consume(line, rest, git?, files, %{mode: :hunk} = current, preamble) do
    hunk = current.pending_hunk

    cond do
      String.starts_with?(line, "\\") ->
        # "\ No newline at end of file": belongs to the hunk, consumes no count.
        do_parse(
          rest,
          git?,
          files,
          %{current | pending_hunk: append_body(hunk, line, false)},
          preamble
        )

      git? and String.starts_with?(line, "diff --git ") ->
        files = close_file(files, current)
        do_parse(rest, git?, files, new_file(line, rest), preamble)

      not git? and non_git_file_start?(line, rest) and hunk_complete?(hunk) ->
        files = close_file(files, current)
        do_parse(rest, git?, files, new_file(line, rest), preamble)

      hunk_start?(line) ->
        current = close_hunk(current)
        hunk = new_hunk(line)
        do_parse(rest, git?, files, %{current | mode: :hunk, pending_hunk: hunk}, preamble)

      hunk_complete?(hunk) ->
        # An extra line after the declared counts but not a boundary; keep it.
        do_parse(
          rest,
          git?,
          files,
          %{current | pending_hunk: append_body(hunk, line, false)},
          preamble
        )

      true ->
        do_parse(
          rest,
          git?,
          files,
          %{current | pending_hunk: append_body(hunk, line, true)},
          preamble
        )
    end
  end

  defp hunk_boundary?(nil), do: true
  defp hunk_boundary?(%{mode: :header}), do: true
  defp hunk_boundary?(%{mode: :hunk} = current), do: hunk_complete?(current.pending_hunk)

  defp close_file(files, nil), do: files
  defp close_file(files, current), do: [finalize_file(current) | files]

  defp finalize_file(file) do
    file = close_hunk(file)

    %{
      file
      | header: Enum.reverse(file.header),
        hunks: Enum.reverse(file.hunks),
        pending_hunk: nil
    }
  end

  defp close_hunk(%{pending_hunk: nil} = file), do: file

  defp close_hunk(file) do
    hunk = %{file.pending_hunk | body: Enum.reverse(file.pending_hunk.body)}

    %{file | hunks: [hunk | file.hunks], pending_hunk: nil, mode: :header}
  end

  defp new_file(line, rest) do
    path =
      if String.starts_with?(line, "diff --git "),
        do: git_path(line),
        else: non_git_path(line, rest)

    %{header: [line], hunks: [], pending_hunk: nil, mode: :header, path: path}
  end

  defp new_hunk(line) do
    [_, _old_start, old_count, _new_start, new_count] = Regex.run(@hunk_re, line)

    %{
      header: line,
      body: [],
      remaining_old: count(old_count),
      remaining_new: count(new_count)
    }
  rescue
    MatchError ->
      %{header: line, body: [], remaining_old: 0, remaining_new: 0}
  end

  defp count(nil), do: 1
  defp count(""), do: 1
  defp count(text), do: String.to_integer(text)

  defp append_body(hunk, line, count?) do
    {old, new} =
      if count? do
        consume_counts(line, hunk.remaining_old, hunk.remaining_new)
      else
        {hunk.remaining_old, hunk.remaining_new}
      end

    %{hunk | body: [line | hunk.body], remaining_old: old, remaining_new: new}
  end

  defp consume_counts("-" <> _, old, new), do: {max(old - 1, 0), new}
  defp consume_counts("+" <> _, old, new), do: {old, max(new - 1, 0)}
  defp consume_counts(" " <> _, old, new), do: {max(old - 1, 0), max(new - 1, 0)}
  defp consume_counts("", old, new), do: {max(old - 1, 0), max(new - 1, 0)}
  defp consume_counts(_line, old, new), do: {old, new}

  defp hunk_complete?(%{remaining_old: 0, remaining_new: 0}), do: true
  defp hunk_complete?(_hunk), do: false

  defp hunk_start?(line), do: Regex.match?(@hunk_re, line)

  defp non_git_file_start?(line, rest) do
    String.starts_with?(line, "--- ") and match?(["+++ " <> _ | _], rest)
  end

  defp git_path(line) do
    case Regex.run(@git_file_re, line) do
      [_, _old, new] -> new
      _ -> nil
    end
  end

  defp non_git_path(line, rest) do
    minus = line |> String.trim_leading("--- ") |> strip_tab() |> strip_prefix("a/")

    plus =
      Enum.find_value(rest, fn
        "+++ " <> path -> path |> strip_tab() |> strip_prefix("b/")
        _ -> nil
      end)

    cond do
      present?(minus) -> minus
      present?(plus) -> plus
      true -> plus || minus
    end
  end

  defp strip_tab(text), do: text |> String.split("\t") |> hd()

  defp strip_prefix(text, prefix) do
    if String.starts_with?(text, prefix),
      do: String.slice(text, String.length(prefix), String.length(text) - String.length(prefix)),
      else: text
  end

  defp present?(text), do: is_binary(text) and text not in ["", "/dev/null"]

  defp render_file(%{hunks: []} = file), do: file.header

  defp render_file(%{header: header, hunks: hunks}) do
    kept = Enum.filter(hunks, &Map.get(&1, :keep, true))

    if kept == [] do
      []
    else
      header ++ Enum.flat_map(kept, fn hunk -> [hunk.header | hunk.body] end)
    end
  end
end
