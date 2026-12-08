defmodule Exhub.Redaction.Scrub do
  @moduledoc """
  Secret scrubbing at the boundaries where text is logged or returned as an
  error, rather than forwarded to a model.

  `Exhub.Redaction` replaces PII with numbered placeholders so the model can
  still reason about it. That is the wrong treatment for a log line or an HTTP
  error message: nothing downstream needs the identifier, so the value is
  replaced with `[REDACTED:abcd]` — a four-character hint that identifies *which*
  credential leaked without disclosing it.

  Coverage is the same detector set as `Exhub.Redaction` for tokens (prefix
  tokens, `key=value` assignments, `Bearer` tokens) plus header masking. PII
  (emails, phones, cards) is intentionally not scrubbed here: it is what the
  redactor handles, and scrubbing it out of error messages would hide the
  request that failed.
  """

  alias Exhub.Redaction

  @default_max_error 200
  @hint_length 4
  @redacted "[REDACTED]"

  @sensitive_headers ~w(authorization proxy-authorization x-api-key api-key x-auth-token
                        x-access-token token secret password cookie set-cookie)

  @doc """
  Replaces secret-shaped tokens in `text` with `[REDACTED:xxxx]`.

  `xxxx` is the last four characters of the value, enough to tell two
  credentials apart in a log without revealing either. Pass `hint: false` for
  surfaces that persist (memory notes, generated files): there the hint itself
  would be four characters of a live credential.
  """
  @spec scrub_secrets(term(), keyword()) :: term()
  def scrub_secrets(text, opts \\ [])

  def scrub_secrets(text, opts) when is_binary(text) do
    text
    |> scrub_key_values(opts)
    |> scrub_bearer(opts)
    |> scrub_prefix_tokens(opts)
  end

  def scrub_secrets(text, _opts), do: text

  @doc """
  Masks credential headers, leaving the rest of the map/list intact.

  Accepts a map or a list of `{name, value}` tuples (the shape `Req`/`Plug`
  use) and returns the same shape.
  """
  @spec scrub_headers(term()) :: term()
  def scrub_headers(headers) when is_map(headers) do
    Map.new(headers, fn {name, value} -> {name, scrub_header(name, value)} end)
  end

  def scrub_headers(headers) when is_list(headers) do
    Enum.map(headers, fn
      {name, value} -> {name, scrub_header(name, value)}
      other -> other
    end)
  end

  def scrub_headers(headers), do: headers

  @doc """
  Scrubs a provider error message (or any reason term) and caps its length.

  Provider errors can echo the request — including the prompt — so every error
  surfaced to a log or an API response goes through here first.
  """
  @spec scrub_error(term(), non_neg_integer()) :: String.t()
  def scrub_error(reason, max \\ @default_max_error) do
    reason
    |> to_text()
    |> scrub_secrets()
    |> truncate(max)
  end

  # --- Internals ---

  defp scrub_key_values(text, opts) do
    patterns = Redaction.secret_patterns()

    Regex.replace(patterns.key_value, text, fn full, key, sep, quote, value, closing ->
      if Redaction.secret_value?(value) do
        key <> sep <> quote <> hint(value, opts) <> closing
      else
        full
      end
    end)
  end

  defp scrub_bearer(text, opts) do
    patterns = Redaction.secret_patterns()

    Regex.replace(patterns.bearer, text, fn _full, keyword, space, token ->
      keyword <> space <> hint(token, opts)
    end)
  end

  defp scrub_prefix_tokens(text, opts) do
    patterns = Redaction.secret_patterns()

    Regex.replace(patterns.prefix, text, fn token -> hint(token, opts) end)
  end

  defp hint(value, opts) do
    if Keyword.get(opts, :hint, true) do
      case String.slice(value, -@hint_length, @hint_length) do
        suffix when is_binary(suffix) and byte_size(suffix) == @hint_length ->
          "[REDACTED:" <> suffix <> "]"

        _ ->
          @redacted
      end
    else
      @redacted
    end
  end

  defp scrub_header(name, value) do
    if downcased(name) in @sensitive_headers, do: "***REDACTED***", else: value
  end

  defp downcased(name) when is_atom(name), do: name |> Atom.to_string() |> String.downcase()
  defp downcased(name) when is_binary(name), do: String.downcase(name)
  defp downcased(name), do: name |> to_string() |> String.downcase()

  defp to_text(nil), do: ""
  defp to_text(text) when is_binary(text), do: text
  defp to_text(other), do: inspect(other, limit: 20, printable_limit: 2_000)

  defp truncate(text, max) when is_integer(max) and max > 0 do
    if String.length(text) > max, do: String.slice(text, 0, max) <> "…", else: text
  end

  defp truncate(text, _max), do: text
end
