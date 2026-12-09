defmodule Exhub.Redaction do
  @moduledoc """
  In-band PII redaction for LLM-bound text.

  Detects emails, phone numbers (international `+`-prefixed and common local
  forms), card numbers (Luhn-checked), anchored ID/passport runs, and known
  token/secret shapes, replacing each with a deterministic numbered placeholder
  — `[EMAIL_1]`, `[PHONE_2]`, `[CARD_3]`, `[ID_4]`, `[TOKEN_5]`.

  ## Why

  Every local AI client in this repo forwards its model traffic through
  `Exhub.ProxyPlug`, and the agent/`llm` tools call providers directly. Both
  paths hand the prompt to a third-party inference endpoint; anything personal
  in it — a customer's address, a support ticket, a card number — leaves the
  machine. This module scrubs it before the request is sent, so the provider
  sees placeholders instead of values.

  ## Identity

  Placeholders are interned by HMAC-SHA256 fingerprint under a random per-VM
  key held by `Exhub.Redaction.Store`. The store keeps fingerprints only, never
  plaintext, and is bounded by `:max_identity_entries`; identities beyond the
  cap collapse to `KIND_0` without growing the table. Stability is per VM boot:
  the same value gets the same placeholder for the life of the process, which
  is what a conversation needs, and the map is regenerated after a restart.

  Without the store (unit tests, a hot-reloaded VM), placeholders fall back to a
  six-hex digest of the fingerprint, e.g. `[EMAIL_9f3a2c]` — still stable within
  the boot, just less readable.

  ## Boundary

  This is a text scanner, not a DLP engine: binaries, images, EXIF, and opaque
  payloads pass through untouched, and `tool_calls` arguments are deliberately
  left alone so machine-consumed JSON round-trips exactly. Remote image URLs
  that carry credentials (userinfo or a credential-ish query parameter) are
  dropped entirely when `:drop_credentialed_image_urls` is set.
  """

  alias Exhub.Redaction.Store

  @defaults [
    enabled: true,
    email: true,
    phone: true,
    card: true,
    id: true,
    tokens: true,
    max_identity_entries: 1024,
    drop_credentialed_image_urls: true,
    # RFC 2606/6761 development domains plus GitHub: `git@github.com` is a
    # remote URL, not personal data, and redacting it breaks code review.
    email_allowlist:
      ~w(example.com example.org example.net example test invalid localhost github.com)
  ]

  # --- Patterns ---

  # Quantifiers are bounded (local part ≤ 64, DNS label ≤ 63, TLD ≤ 63) so
  # this cannot backtrack quadratically: an unbounded `[...]+` before the
  # required `@` rescans to end-of-string at every start position on a long
  # no-`@` run (a hex hash, base64 blob, or ID), which stalled every request.
  @email_re ~r/[A-Za-z0-9._%+\-]{1,64}@[A-Za-z0-9\-]{1,63}(?:\.[A-Za-z0-9\-]{1,63})*\.[A-Za-z]{2,63}/

  @phone_re ~r/(?<![\w+])(?:\+\d{1,3}[\s.\-]?(?:\(\d{1,5}\)[\s.\-]?)?\d{2,4}[\s.\-]?\d{2,4}(?:[\s.\-]?\d{2,4})?|\(\d{3}\)[\s.\-]?\d{3}[\s.\-]?\d{4}|\d{3}[\s.\-]\d{3}[\s.\-]\d{4})(?!\d)/

  @card_re ~r/(?<![\w.\-])(?:\d[ \-]?){13,19}(?![\w.\-])/

  @ssn_re ~r/(?<!\d)\d{3}-\d{2}-\d{4}(?!\d)/

  @labelled_id_re ~r/\b((?i:passport|national\s+id|social\s+security|ssn|id\s+card))\b([^\n]{0,20}?)([A-Z0-9][A-Z0-9\-]{5,19})/

  @kv_re ~r/(?i)\b(api[_-]?key|apikey|access[_-]?key|secret[_-]?key|client[_-]?secret|secret|token|auth[_-]?token|access[_-]?token|password|passwd|pwd|private[_-]?key)\b(["']?\s*[:=]\s*)(["']?)([A-Za-z0-9][A-Za-z0-9\-_.+\/=]{7,})(["']?)/

  @bearer_re ~r/(?i)\b(Bearer)(\s+)([A-Za-z0-9._\-+\/=]{16,})/

  @prefix_re ~r/\b(?:sk-[A-Za-z0-9_\-]{16,}|xox[baprs]-[A-Za-z0-9\-]{10,}|gh[pousr]_[A-Za-z0-9]{20,}|glpat-[A-Za-z0-9_\-]{20,}|AKIA[0-9A-Z]{16}|pypi-[A-Za-z0-9_\-]{16,}|npm_[A-Za-z0-9]{16,}|shpat_[a-f0-9]{16,}|eyJ[A-Za-z0-9_\-]{10,}\.[A-Za-z0-9_\-]{10,}\.[A-Za-z0-9_\-]{10,})/

  # Cheap gate: one sweep decides whether the full pass set runs at all. It must
  # cover every shape the passes detect — a missed alternative here silently
  # disables that detector.
  @any_re ~r/(?:[A-Za-z0-9._%+\-]{1,64}@[A-Za-z0-9\-]{1,63}\.[A-Za-z]{2,63}|\bBearer\s+[A-Za-z0-9._\-+\/=]{16,}|\bsk-[A-Za-z0-9_\-]{16,}|\bxox[baprs]-|gh[pousr]_[A-Za-z0-9]{20,}|glpat-|AKIA[0-9A-Z]{16}|pypi-|npm_[A-Za-z0-9]{16,}|shpat_|(?i:(?:api[_-]?key|secret|token|password|passwd|access[_-]?key|client[_-]?secret)\b)\s*["']?\s*[:=]|(?i:passport|national\s+id|social\s+security|ssn|id\s+card)\b|\b(?:\d[ \-]?){13,19}(?!\d)|(?:\+\d{1,3}[\s.\-]|\(\d{3}\)[\s.\-]?\d{3}|\b\d{3}[ \.\-]\d{3}[ \.\-]\d{4}(?!\d))|\b\d{3}-\d{2}-\d{4}\b)/

  @credential_query ~r/(?i)(?:^|&)(?:[^=&]*(?:token|secret|key|password|passwd|sig|credential|auth)[^=&]*)=/

  @placeholder_re ~r/\A\[[A-Z]+_[^\]]+\]\z/

  # --- Configuration ---

  @doc "Effective configuration, merging `:exhub, Exhub.Redaction` over defaults."
  @spec config() :: keyword()
  def config, do: Keyword.merge(@defaults, Application.get_env(:exhub, __MODULE__, []))

  @doc "Whether redaction is on at all."
  @spec enabled?() :: boolean()
  def enabled?, do: Keyword.get(config(), :enabled, true)

  @doc "Upper bound on interned identities held by the store."
  @spec max_identity_entries() :: non_neg_integer()
  def max_identity_entries, do: Keyword.get(config(), :max_identity_entries, 1024)

  defp enabled_kind?(kind), do: enabled?() and Keyword.get(config(), kind, true)

  defp drop_urls?, do: Keyword.get(config(), :drop_credentialed_image_urls, true)

  # --- Public API ---

  @doc """
  Returns `true` when `text` contains anything the redactor would replace.

  Used as a cheap pre-check: a clean body costs one sweep and is then returned
  unchanged (the same binary, so re-encoding is byte-identical).
  """
  @spec has_match?(String.t()) :: boolean()
  def has_match?(text) when is_binary(text), do: Regex.match?(@any_re, text)
  def has_match?(_text), do: false

  @doc """
  Redacts PII and secrets from `text`.

  Non-binary values pass through unchanged. Idempotent: placeholders do not
  match the detectors, so `redact(redact(text)) == redact(text)`.
  """
  @spec redact(term()) :: term()
  def redact(text) when is_binary(text) do
    if enabled?() and has_match?(text) do
      text
      |> candidates()
      |> then(&apply_matches(text, &1))
    else
      text
    end
  end

  def redact(other), do: other

  @doc """
  Redacts `text` and reports what changed, for previews and tests.

  Returns `%{redacted: binary, matches: [%{kind: atom, start: integer,
  end: integer, value: binary, key: binary, placeholder: binary}]}` with byte
  offsets into the input, ordered as they appear. `redacted` is produced from
  the same match list `redact/1` uses, so a preview cannot disagree with the
  real forwarding path.
  """
  @spec analyze(term()) :: %{redacted: term(), matches: list()}
  def analyze(text) when is_binary(text) do
    matches = if enabled?() and has_match?(text), do: candidates(text), else: []

    %{
      redacted: apply_matches(text, matches),
      matches: Enum.map(matches, &Map.put(&1, :placeholder, placeholder(&1.kind, &1.key)))
    }
  end

  def analyze(other), do: %{redacted: other, matches: []}

  @doc """
  Redacts a decoded JSON request body (string-keyed map).

  Walks `messages` (each `content`, string or content-part list), `system`, and
  `prompt`. Anything else — `model`, `tools`, `tool_calls`, `response_format` —
  is left intact so the request still means the same thing upstream.
  """
  @spec redact_body(term()) :: term()
  def redact_body(body) when is_map(body) do
    if enabled?() do
      body
      |> update_field("messages", &redact_json_messages/1)
      |> update_field("system", &redact_content/1)
      |> update_field("prompt", &redact/1)
    else
      body
    end
  end

  def redact_body(other), do: other

  @doc """
  Redacts a list of `LangChain.Message` structs (or plain `%{"content" => …}`).

  Covers the direct-provider paths (`Exhub.Llm.Client`, `Exhub.Llm.Chain`) that
  never touch the HTTP proxy.
  """
  @spec redact_messages(term()) :: term()
  def redact_messages(messages) when is_list(messages) do
    if enabled?(), do: Enum.map(messages, &redact_message/1), else: messages
  end

  def redact_messages(other), do: other

  @doc """
  Redacts message content (text or content parts).

  Content parts of type `image_url`/`file_url` are dropped when the URL carries
  credentials; text parts keep their structure and only the text changes.
  """
  @spec redact_content(term()) :: term()
  def redact_content(content) when is_binary(content), do: redact(content)

  def redact_content(parts) when is_list(parts) do
    parts
    |> Enum.map(&redact_content_part/1)
    |> Enum.reject(&(&1 == :drop))
  end

  def redact_content(other), do: other

  @doc """
  Builds the placeholder for `value` as `kind`.

  In production the store interns a stable number per VM; without it the
  placeholder carries a short digest so distinct values stay distinct.
  """
  @spec placeholder(atom(), term()) :: String.t()
  def placeholder(kind, value) do
    kind = kind |> to_string() |> String.upcase()

    case Store.intern(kind, value) do
      {:ok, id} ->
        "[#{kind}_#{id}]"

      :unavailable ->
        fp = Store.fingerprint(value)
        "[#{kind}_#{Base.encode16(binary_part(fp, 0, 3), case: :lower)}]"
    end
  end

  # --- Body / message walking ---

  defp update_field(map, key, fun) do
    case Map.fetch(map, key) do
      {:ok, value} -> Map.put(map, key, fun.(value))
      :error -> map
    end
  end

  defp redact_json_messages(messages) when is_list(messages),
    do: Enum.map(messages, &redact_json_message/1)

  defp redact_json_messages(other), do: other

  defp redact_json_message(%{} = message) do
    case Map.fetch(message, "content") do
      {:ok, content} -> Map.put(message, "content", redact_content(content))
      :error -> message
    end
  end

  defp redact_json_message(other), do: other

  defp redact_message(%LangChain.Message{} = message) do
    message
    |> Map.put(:content, redact_content(message.content))
    |> Map.put(:processed_content, redact_content(message.processed_content))
  end

  defp redact_message(%{"content" => content} = message),
    do: %{message | "content" => redact_content(content)}

  defp redact_message(other), do: other

  defp redact_content_part(%LangChain.Message.ContentPart{type: :text, content: text} = part)
       when is_binary(text),
       do: %{part | content: redact(text)}

  defp redact_content_part(%LangChain.Message.ContentPart{type: type, content: url} = part)
       when type in [:image_url, :file_url] and is_binary(url) do
    if drop_credentialed_url?(url), do: :drop, else: part
  end

  defp redact_content_part(%{"type" => "text", "text" => text} = part) when is_binary(text),
    do: %{part | "text" => redact(text)}

  defp redact_content_part(%{"type" => type, "image_url" => %{"url" => url}} = part)
       when type in ["image_url", "file_url"] do
    if drop_credentialed_url?(url), do: :drop, else: part
  end

  defp redact_content_part(part), do: part

  @doc "Whether `url` carries credentials in its userinfo or query string."
  @spec drop_credentialed_url?(term()) :: boolean()
  def drop_credentialed_url?(url) when is_binary(url) do
    drop_urls?() and credential_url?(URI.parse(url))
  end

  def drop_credentialed_url?(_url), do: false

  defp credential_url?(%URI{} = uri) do
    userinfo? = is_binary(uri.userinfo) and uri.userinfo != ""
    userinfo? or credential_query?(uri.query)
  end

  defp credential_query?(nil), do: false
  defp credential_query?(query) when is_binary(query), do: Regex.match?(@credential_query, query)
  defp credential_query?(_query), do: false

  # --- Detection ---

  # Priority breaks ties when two detectors cover the same span: a token
  # assignment (`api_key=alice@corp.com`) wins over the email inside it.
  @priority %{TOKEN: 0, EMAIL: 1, CARD: 2, PHONE: 3, ID: 4}

  defp candidates(text) do
    [
      if(enabled_kind?(:tokens), do: token_matches(text), else: []),
      if(enabled_kind?(:email), do: email_matches(text), else: []),
      if(enabled_kind?(:card), do: card_matches(text), else: []),
      if(enabled_kind?(:phone), do: phone_matches(text), else: []),
      if(enabled_kind?(:id), do: id_matches(text), else: [])
    ]
    |> List.flatten()
    |> resolve()
  end

  defp token_matches(text) do
    key_values =
      for [_full, _key, _sep, _quote, {start, len}, _closing] <- scan(@kv_re, text),
          value = binary_part(text, start, len),
          secret_value?(value) do
        new_match(:TOKEN, start, len, value, value)
      end

    bearers =
      for [_full, _keyword, _space, {start, len}] <- scan(@bearer_re, text),
          value = binary_part(text, start, len) do
        new_match(:TOKEN, start, len, value, value)
      end

    prefixed =
      for [{start, len}] <- scan(@prefix_re, text) do
        new_match(:TOKEN, start, len, binary_part(text, start, len), nil)
      end

    key_values ++ bearers ++ prefixed
  end

  defp email_matches(text) do
    for [{start, len}] <- scan(@email_re, text),
        value = binary_part(text, start, len),
        not allowlisted_email?(value) do
      new_match(:EMAIL, start, len, value, nil)
    end
  end

  defp card_matches(text) do
    for [{start, len}] <- scan(@card_re, text), into: [] do
      {start, len} = trim_span(text, start, len)
      value = binary_part(text, start, len)
      digits = digits_only(value)

      if String.length(digits) in 13..19 and luhn_valid?(digits) do
        [new_match(:CARD, start, len, value, digits)]
      else
        []
      end
    end
    |> List.flatten()
  end

  defp phone_matches(text) do
    for [{start, len}] <- scan(@phone_re, text), into: [] do
      {start, len} = trim_span(text, start, len)
      value = binary_part(text, start, len)
      digits = digits_only(value)

      if String.length(digits) in 7..15 and String.match?(value, ~r/[^\d]/) and
           not String.match?(value, ~r/\A\d{3}-\d{2}-\d{4}\z/) do
        [new_match(:PHONE, start, len, value, digits)]
      else
        []
      end
    end
    |> List.flatten()
  end

  defp id_matches(text) do
    ssns =
      for [{start, len}] <- scan(@ssn_re, text) do
        new_match(:ID, start, len, binary_part(text, start, len), nil)
      end

    labelled =
      for [_full, _label, _middle, {start, len}] <- scan(@labelled_id_re, text),
          value = binary_part(text, start, len),
          String.match?(value, ~r/\d/) do
        new_match(:ID, start, len, value, value)
      end

    ssns ++ labelled
  end

  defp scan(regex, text), do: Regex.scan(regex, text, return: :index)

  defp new_match(kind, start, len, value, key) do
    %{kind: kind, start: start, end: start + len, value: value, key: key || value}
  end

  # The card/phone patterns may consume a trailing separator; the placeholder
  # must not swallow it, or `4111 1111 1111 1111 expires` would lose the space.
  defp trim_span(_text, start, len) when len <= 0, do: {start, len}

  defp trim_span(text, start, len) do
    if binary_part(text, start + len - 1, 1) in [" ", "-"] do
      trim_span(text, start, len - 1)
    else
      {start, len}
    end
  end

  # Leftmost first, then longest, then by detector priority; anything that
  # overlaps an accepted match is dropped, so the spans stay disjoint.
  defp resolve(matches) do
    matches
    |> Enum.sort_by(fn match -> {match.start, -match.end, Map.fetch!(@priority, match.kind)} end)
    |> Enum.reduce([], fn match, kept ->
      if Enum.any?(kept, &overlaps?(&1, match)), do: kept, else: [match | kept]
    end)
    |> Enum.reverse()
  end

  defp overlaps?(a, b), do: a.start < b.end and b.start < a.end

  defp apply_matches(text, []), do: text

  defp apply_matches(text, matches) do
    {acc, last} =
      Enum.reduce(matches, {[], 0}, fn match, {acc, position} ->
        chunk = binary_part(text, position, match.start - position)
        {[placeholder(match.kind, match.key), chunk | acc], match.end}
      end)

    tail = binary_part(text, last, byte_size(text) - last)
    IO.iodata_to_binary(Enum.reverse([tail | acc]))
  end

  # --- Shared helpers (used by `Exhub.Redaction.Scrub`) ---

  @doc false
  def secret_patterns do
    %{key_value: @kv_re, bearer: @bearer_re, prefix: @prefix_re, email: @email_re}
  end

  @doc false
  def secret_value?(value) when is_binary(value) do
    String.length(value) >= 8 and
      not Regex.match?(@placeholder_re, value) and
      not String.match?(value, ~r/\A\d+\z/) and
      not String.match?(value, ~r/\A(?:true|false|null|nil)\z/)
  end

  def secret_value?(_value), do: false

  @doc false
  def digits_only(text) when is_binary(text), do: String.replace(text, ~r/\D/, "")

  @doc false
  def luhn_valid?(digits) when is_binary(digits) do
    digits
    |> String.graphemes()
    |> Enum.reverse()
    |> Enum.with_index()
    |> Enum.reduce(0, fn {char, index}, sum ->
      digit = String.to_integer(char)
      sum + if(rem(index, 2) == 1, do: double(digit), else: digit)
    end)
    |> rem(10) == 0
  end

  defp double(digit) when digit > 4, do: digit * 2 - 9
  defp double(digit), do: digit * 2

  defp allowlisted_email?(email) do
    domain = email |> String.split("@") |> List.last() |> String.downcase()
    allowlist = Keyword.get(config(), :email_allowlist, [])

    Enum.any?(allowlist, fn entry ->
      entry = String.downcase(entry)
      domain == entry or String.ends_with?(domain, "." <> entry)
    end)
  end
end
