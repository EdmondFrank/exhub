defmodule Exhub.Fim.Client do
  @moduledoc """
  FIM (fill-in-the-middle) HTTP client for ExHub.

  Replaces the Emacs-side `plz` HTTP requests in `exhub-fim.el` for FIM
  providers (Codestral, DeepSeek-style OpenAI-FIM-compatible endpoints).
  Given a context map (before/after cursor plus language/tab comment), it
  builds the standard FIM prompt/suffix pair, posts it to the provider, and
  decodes the streamed SSE response into the completion text.

  Providers carry a `style`:

    * `:completions` (default) — post `prompt`/`suffix` to a FIM endpoint.
    * `:chat` — post the cursor context as chat messages to an
      OpenAI-compatible `/chat/completions` endpoint. MoArk's chat models
      (e.g. `Qwen3.5-4B`) use this: MoArk answers `400 暂不支持该接口` on
      `/v1/completions` for every model, while its chat endpoint works.

  The response format mirrors what the original Emacs client consumed:
  `data: {…}` lines whose JSON carries `choices[0].text` (DeepSeek-style) or
  `choices[0].delta.content` (Codestral's chat-shaped chunks).

  Remote endpoints are reached through the shared ExHub egress proxy
  (`:exhub, :proxy`, the same setting the router's proxy routes use) when one is
  configured. Local endpoints (Ollama, llama.cpp, …) are always dialed direct.
  """

  alias Exhub.TLSCompat

  # Provider defaults.
  #
  # `llms_key` is the `:exhub, :llms` map entry whose `:api_key` is used when
  # no explicit API key is supplied and no `app_env_key` is configured.
  @providers %{
    "codestral" => %{
      endpoint: "https://codestral.mistral.ai/v1/fim/completions",
      model: "codestral-latest",
      llms_key: "codestral/codestral-latest",
      app_env_key: :codestral_api_key,
      api_key_env: "CODESTRAL_API_KEY"
    },
    "openai-fim-compatible" => %{
      endpoint: "https://api.deepseek.com/beta/completions",
      model: "deepseek-chat",
      # No fixed `:llms` entry for the generic OpenAI-FIM provider; the key
      # usually comes from an env var or an explicit request option.
      llms_key: nil,
      app_env_key: :deepseek_api_key,
      api_key_env: "DEEPSEEK_API_KEY"
    },
    "moark" => %{
      # MoArk has no working `/v1/completions`, so this provider completes
      # through the OpenAI-compatible chat endpoint with thinking disabled.
      endpoint: "https://api.moark.com/v1/chat/completions",
      model: "Qwen3.5-4B",
      style: :chat,
      # Shares the Gitee AI / MoArk token from SecretVault.
      llms_key: nil,
      app_env_key: :giteeai_api_key,
      api_key_env: "GITEEAI_API_KEY"
    }
  }

  @default_timeout_ms 60_000

  @doc "Provider names understood by `complete/3`."
  def providers, do: Map.keys(@providers)

  @doc "Resolved configuration for PROVIDER, merged with request OPTS."
  def provider_config(provider, opts \\ %{}) do
    defaults = Map.get(@providers, provider, %{})
    opts = if is_map(opts), do: opts, else: %{}

    %{
      endpoint: string_or(Map.get(opts, "endpoint"), defaults[:endpoint]),
      model: string_or(Map.get(opts, "model"), defaults[:model]),
      api_key: resolve_api_key(Map.get(opts, "api_key"), defaults),
      timeout_ms: positive_int(Map.get(opts, "timeout_ms"), @default_timeout_ms),
      style: style_or(Map.get(opts, "style"), defaults[:style])
    }
  end

  @doc """
  Builds the FIM prompt from CONTEXT, mirroring
  `exhub-fim--default-fim-prompt-function`: language/tab comment line followed
  by the code before the cursor.
  """
  def build_prompt(context) do
    language_and_tab = Map.get(context || %{}, "language-and-tab", "")
    before_cursor = Map.get(context || %{}, "before-cursor", "")
    "#{language_and_tab}\n#{before_cursor}"
  end

  @doc "Builds the FIM suffix from CONTEXT (code after the cursor)."
  def build_suffix(context) do
    Map.get(context || %{}, "after-cursor", "")
  end

  @doc """
  Decodes a streamed SSE body into the concatenated completion text.

  Each `data: {…}` line contributes its completion text — `choices[0].text` or
  `choices[0].delta.content` (see `completion_text/1`); `data: [DONE]`,
  comments, and malformed lines are skipped (mirrors
  `exhub-fim--stream-decode` with the Emacs `*-get-text-fn` helpers).
  """
  def parse_sse(body) when is_binary(body) do
    body
    |> String.split("\n")
    |> Enum.reduce("", &accumulate_sse_line/2)
  end

  def parse_sse(_), do: ""

  @doc """
  Requests one FIM completion for PROVIDER from CONTEXT with OPTS.

  Returns `{:ok, text}` (text may be empty when the model produced no text),
  or `{:error, reason}`.
  """
  def complete(provider, context, opts \\ %{}) when is_binary(provider) do
    config = provider_config(provider, opts)

    if blank?(config[:api_key]) do
      env_name = get_in(@providers, [provider, :api_key_env]) || ""

      {:error,
       "API key not configured for provider #{provider} (set #{env_name} or pass an :api_key option)"}
    else
      do_request(config, context, variant_from(opts))
    end
  end

  @doc """
  Builds the request body for CONFIG's provider style.

  `:completions` providers get the FIM `prompt`/`suffix` pair; `:chat`
  providers get the cursor context as two messages, with thinking disabled so
  a small model answers with code instead of reasoning or a tool call.

  VARIANT is the index of the parallel candidate request (0-based); chat
  providers raise the sampling temperature slightly for later variants so the
  candidates differ instead of repeating the same answer.
  """
  def request_body(config, context, variant \\ 0) do
    case config[:style] do
      :chat -> chat_body(config, context, variant)
      _ -> completions_body(config, context)
    end
  end

  defp completions_body(config, context) do
    %{
      "model" => config.model,
      "prompt" => build_prompt(context),
      "suffix" => build_suffix(context),
      "stream" => true
    }
  end

  @chat_system_prompt """
  You are a code completion engine. Continue the assistant message with \
  exactly the code that belongs at the cursor. Output only inserted code: no \
  explanations, no markdown fences, and never repeat code that follows the \
  cursor.
  """

  @prose_system_prompt """
  You are a text completion engine. Continue the assistant message with only \
  the next few words at the cursor. It must read as a continuation of the \
  existing sentence. Never repeat existing text, never answer the message, no \
  explanations or quotes.
  """

  @prose_user_prompt "Continue the sentence at the cursor.\n"

  @chat_max_tokens 96
  @prose_max_tokens 32

  # How much of each side of the cursor is sent. The prefill (see
  # `chat_messages/1`) is what the model continues from, so the lines right
  # before the cursor matter most; the tail of a long file is dropped.
  @chat_max_before 2_000
  @chat_max_after 800

  # Temperatures used for parallel candidate requests (variant index 0, 1, ...).
  # Prose (agent-shell prompt) continuations need a wider spread: a small
  # model otherwise returns the same short phrase for every variant.
  @code_base_temperature 0.2
  @code_temperature_step 0.2
  @code_max_temperature 0.8
  @prose_base_temperature 0.5
  @prose_temperature_step 0.25
  @prose_max_temperature 1.0

  # Chat models normally get `add_generation_prompt: true`, which closes the
  # trailing assistant message and opens a *new* turn: the model then
  # rewrites the code in front of the cursor instead of continuing it (that is
  # where the meaningless suggestions came from). Setting it to false leaves
  # the assistant message open, so generation resumes exactly at the cursor.
  defp chat_body(config, context, variant) do
    %{
      "model" => config.model,
      "messages" => chat_messages(context),
      "stream" => true,
      "temperature" => temperature_for(variant, context),
      "max_tokens" => if(prose?(context), do: @prose_max_tokens, else: @chat_max_tokens),
      "chat_template_kwargs" => %{
        "enable_thinking" => false,
        "add_generation_prompt" => false
      }
    }
  end

  # The cursor context is expressed as a prefilled assistant turn: `before-cursor`
  # is the text the model continues, while `after-cursor` travels in the user
  # message so the model knows what follows the insertion point.
  defp chat_messages(context) do
    before_cursor = context |> field("before-cursor") |> take_last(@chat_max_before)
    after_cursor = context |> field("after-cursor") |> take_first(@chat_max_after)

    # An empty prefill (a brand-new buffer) gives the model nothing to
    # continue; the language comment is the next best anchor.
    prefill =
      if String.trim(before_cursor) == "" do
        field(context, "language-and-tab")
      else
        strip_trailing_indent(before_cursor)
      end

    if prose?(context) do
      [
        %{"role" => "system", "content" => @prose_system_prompt},
        %{"role" => "user", "content" => @prose_user_prompt},
        %{"role" => "assistant", "content" => prefill}
      ]
    else
      [
        %{"role" => "system", "content" => @chat_system_prompt},
        %{"role" => "user", "content" => chat_user_prompt(context, after_cursor)},
        %{"role" => "assistant", "content" => prefill}
      ]
    end
  end

  # Emacs marks live prompt input in comint-like buffers (e.g. the
  # agent-shell/AiderDesk prompt) with `prose: true`: that text is natural
  # language, not code, and the transcript is not part of the context.
  defp prose?(context) do
    Map.get(context || %{}, "prose") in [true, "true"]
  end

  defp chat_user_prompt(context, after_cursor) do
    """
    #{field(context, "language-and-tab")}

    Code that follows the cursor (do NOT repeat it):
    #{after_cursor}

    Continue the assistant message at the cursor.
    """
  end

  # The prefill must not end in an indentation-only last line: chat models
  # re-emit the indentation itself, and appending its indentation to the one
  # already in the buffer double-indents the first line. Dropping the trailing
  # spaces leaves the cursor at the start of the line; `sanitize_completion/2`
  # then drops the indentation the model emits because the buffer already has
  # it.
  defp strip_trailing_indent(text) do
    case String.split(text, "\n") do
      [_single] ->
        text

      parts ->
        {init, [last]} = Enum.split(parts, length(parts) - 1)

        if String.length(last) > 0 and String.trim(last) == "" do
          Enum.join(init, "\n") <> "\n"
        else
          text
        end
    end
  end

  defp temperature_for(variant, context) do
    if prose?(context) do
      variant_temperature(
        variant,
        @prose_base_temperature,
        @prose_temperature_step,
        @prose_max_temperature
      )
    else
      variant_temperature(
        variant,
        @code_base_temperature,
        @code_temperature_step,
        @code_max_temperature
      )
    end
  end

  defp variant_temperature(variant, base, step, max) when is_integer(variant) and variant > 0 do
    min(max, base + step * variant)
  end

  defp variant_temperature(_variant, base, _step, _max), do: base

  defp variant_from(opts) when is_map(opts) do
    case Map.get(opts, "variant") do
      v when is_integer(v) and v >= 0 -> v
      _ -> 0
    end
  end

  defp variant_from(_), do: 0

  @doc """
  Cleans up a raw chat-style completion so it can be inserted at the cursor.

  Drops tool calls, markdown fences and prompt artefacts, removes text the
  model repeated from the prefill (so a trailing `do` is not emitted twice),
  keeps a leading newline/indentation intact, and trims trailing whitespace.
  """
  def sanitize_completion(text, context \\ %{})

  def sanitize_completion(text, context) when is_binary(text) do
    context = context || %{}
    before_cursor = field(context, "before-cursor")
    after_cursor = field(context, "after-cursor")
    prefill = before_cursor |> take_last(@chat_max_before) |> strip_trailing_indent()

    text
    |> drop_tool_call()
    |> strip_prompt_markers()
    |> strip_markdown_emphasis()
    |> reject_lines(&artefact_line?/1)
    |> strip_prefill_overlap(prefill)
    |> strip_leading_indent(before_cursor)
    |> strip_after_cursor_overlap(after_cursor)
    |> cut_at_dedent(before_cursor)
    |> pad_prose_continuation(context)
    |> trim_trailing_whitespace()
  end

  def sanitize_completion(_text, _context), do: ""

  # A prose completion that starts with a word right after a word character
  # would glue onto the last word ("please help" + "me." => "please helpme.").
  defp pad_prose_continuation(text, context) do
    before_cursor = field(context, "before-cursor")

    if prose?(context) and String.match?(before_cursor, ~r/[A-Za-z0-9]\z/) and
         String.match?(text, ~r/\A[A-Za-z0-9]/) do
      " " <> text
    else
      text
    end
  end

  # The prompt prefill dropped the indentation of an indentation-only cursor
  # line (see `strip_trailing_indent/1`), so the model emits it itself; the
  # buffer still holds the original indentation, so drop the first line's
  # leading horizontal whitespace to avoid double-indenting it.
  defp strip_leading_indent(text, before_cursor) do
    if at_indent_only?(before_cursor) do
      Regex.replace(~r/\A[ \t]+/, text, "")
    else
      text
    end
  end

  defp at_indent_only?(before_cursor) do
    case before_cursor |> String.split("\n") |> List.last() do
      nil -> false
      last -> String.length(last) > 0 and String.trim(last) == ""
    end
  end

  # Small chat models tend to continue past the cursor and repeat the lines
  # that already follow it (closing `end`s, the next statement). Cut the
  # completion at the first line that duplicates a non-trivial line of
  # `after-cursor`.
  defp strip_after_cursor_overlap(text, after_cursor) do
    after_lines =
      after_cursor
      |> String.split("\n")
      |> Enum.map(&String.trim/1)
      |> Enum.reject(&(String.length(&1) < 3))
      |> Enum.uniq()

    if after_lines == [] do
      text
    else
      lines = String.split(text, "\n")

      cut_index =
        Enum.find_index(lines, fn line ->
          trimmed = String.trim(line)

          trimmed != "" and
            (trimmed in after_lines or
               Enum.any?(after_lines, fn after_line ->
                 String.length(after_line) >= 8 and String.contains?(trimmed, after_line)
               end))
        end)

      case cut_index do
        nil -> text
        index -> lines |> Enum.take(index) |> Enum.join("\n")
      end
    end
  end

  # A completion that leaves the cursor's block (a closing `end`, `}`, or a
  # new top-level definition) has continued past the insertion point. Cut at
  # the first following line indented less than the cursor's own line.
  defp cut_at_dedent(text, before_cursor) do
    base_indent = before_cursor |> String.split("\n") |> List.last() |> leading_whitespace_count()

    if base_indent <= 0 do
      text
    else
      lines = String.split(text, "\n")

      cut_index =
        lines
        |> Enum.with_index()
        |> Enum.drop(1)
        |> Enum.find_value(fn {line, index} ->
          if String.trim(line) != "" and leading_whitespace_count(line) < base_indent do
            index
          end
        end)

      case cut_index do
        nil -> text
        index -> lines |> Enum.take(index) |> Enum.join("\n")
      end
    end
  end

  defp leading_whitespace_count(nil), do: 0

  defp leading_whitespace_count(line) do
    case Regex.run(~r/\A[ \t]*/, line) do
      [ws] -> String.length(ws)
      _ -> 0
    end
  end

  defp drop_tool_call(text) do
    if String.contains?(text, "<function name=") or String.contains?(text, "<tool_call>") do
      ""
    else
      text
    end
  end

  # Shell prompts (shell-maker/agent-shell) use `<shell-maker-…>` control
  # markers; they are not part of the text being completed.
  defp strip_prompt_markers(text) do
    String.replace(text, ~r/<shell-maker-[^>]*>/, "")
  end

  # Qwen3.5-4B sometimes wraps every token in markdown bold
  # (`[**x** **for** **x** **in** **nums**]`). Only trigger when several such
  # pairs are present so a genuine `2 ** 3` is left alone.
  defp strip_markdown_emphasis(text) do
    if length(Regex.scan(~r/\*\*[^*\s]+\*\*/, text)) >= 2 do
      text
      |> String.replace("**", "")
      |> String.replace(~r/(?<=\S) {2,}(?=\S)/, " ")
    else
      text
    end
  end

  defp reject_lines(text, fun) do
    text
    |> String.split("\n")
    |> Enum.reject(fun)
    |> Enum.join("\n")
  end

  defp artefact_line?(line) do
    trimmed = String.trim(line)

    String.starts_with?(trimmed, "```") or
      String.starts_with?(trimmed, "<function name=") or
      String.starts_with?(trimmed, "<tool_call>") or
      String.starts_with?(trimmed, "<|") or
      String.starts_with?(trimmed, "<shell-maker") or
      trimmed in ["<contextBeforeCursor>", "<contextAfterCursor>", "<cursorPosition>"] or
      (String.starts_with?(trimmed, "Before the cursor:") and
         String.ends_with?(trimmed, ":")) or
      (String.starts_with?(trimmed, "After the cursor:") and String.ends_with?(trimmed, ":"))
  end

  # A prefill continuation sometimes restarts the last token(s) before the
  # cursor. The longest suffix of the prefill that the completion re-emits as a
  # prefix is dropped, so `… do` + `do\n  …` becomes `\n  …` again.
  @overlap_max 60

  defp strip_prefill_overlap(text, prefill) do
    # The continuation often restarts the last word of the prefill on a new
    # line, so the comparison ignores the reply's leading whitespace.
    {lead, head} = text |> String.slice(0, 200) |> split_leading_whitespace()
    tail = String.slice(prefill, -200, 200)
    max = min(min(String.length(tail), String.length(head)), @overlap_max)

    found =
      if max >= 2 do
        Enum.find(max..2//-1, fn len ->
          candidate = String.slice(tail, -len, len)
          rest = String.slice(head, len..-1//1) || ""

          String.trim(candidate) != "" and String.starts_with?(head, candidate) and
            (not String.match?(rest, ~r/\A[A-Za-z0-9_]/) or
               String.match?(candidate, ~r/[ \t\n]\z/))
        end)
      end

    case found do
      nil -> text
      len -> String.slice(text, (lead + len)..-1//1) || ""
    end
  end

  defp split_leading_whitespace(text) do
    case Regex.run(~r/\A[ \t\n]+/, text) do
      [ws] -> {String.length(ws), String.slice(text, String.length(ws)..-1//1)}
      nil -> {0, text}
    end
  end

  defp trim_trailing_whitespace(text), do: String.replace(text, ~r/[ \t\n]+\z/, "")

  defp field(context, key), do: Map.get(context || %{}, key, "") || ""

  # Long files are truncated on line boundaries, so the prefill never starts
  # mid-line (which the model reads as broken code).
  defp take_last(text, max_chars) when byte_size(text) <= max_chars, do: text

  defp take_last(text, max_chars) do
    chunk = String.slice(text, -max_chars..-1//1)

    # Drop the first (possibly partial) line of the chunk.
    case String.split(chunk, "\n", parts: 2) do
      [_partial, rest] -> rest
      [only] -> only
    end
  end

  defp take_first(text, max_chars) when byte_size(text) <= max_chars, do: text
  defp take_first(text, max_chars), do: String.slice(text, 0, max_chars)

  defp do_request(config, context, variant) do
    body = Jason.encode!(request_body(config, context, variant))

    headers = [
      {"Content-Type", "application/json"},
      {"Authorization", "Bearer #{config.api_key}"}
    ]

    # `recv_timeout` bounds each socket read, matching the previous
    # `Req.post(receive_timeout:)` behaviour on a streamed body.
    options =
      [recv_timeout: config.timeout_ms]
      |> put_proxy_option(config.endpoint)
      |> Enum.concat(TLSCompat.httpoison_opts(config.endpoint))

    case HTTPoison.post(config.endpoint, body, headers, options) do
      {:ok, %HTTPoison.Response{status_code: status, body: resp_body}}
      when status in 200..299 ->
        text = parse_sse(resp_body)

        # Chat-style providers are prompted for free text, so the raw reply
        # needs the same clean-up a user would apply by hand before it can be
        # inserted at the cursor.
        text = if config[:style] == :chat, do: sanitize_completion(text, context), else: text

        {:ok, text}

      {:ok, %HTTPoison.Response{status_code: status, body: resp_body}} ->
        {:error, "HTTP #{status}: #{truncate_body(resp_body)}"}

      {:error, %HTTPoison.Error{reason: reason}} ->
        {:error, inspect(reason)}
    end
  end

  defp accumulate_sse_line("data: " <> payload, acc) do
    case String.trim(payload) do
      "" ->
        acc

      "[DONE]" ->
        acc

      json ->
        case Jason.decode(json) do
          {:ok, decoded} -> acc <> completion_text(decoded)
          _ -> acc
        end
    end
  end

  defp accumulate_sse_line(_line, acc), do: acc

  # Providers stream two chunk shapes:
  #
  #   * `choices[0].delta.content` — Codestral's `/fim/completions` answers with
  #     `chat.completion.chunk` objects (old Emacs `exhub-fim--openai-get-text-fn`)
  #   * `choices[0].text` — DeepSeek-style FIM endpoints
  #     (old Emacs `exhub-fim--openai-fim-get-text-fn`)
  defp completion_text(decoded) do
    choice = decoded |> get_in(["choices", Access.at(0)]) || %{}

    case choice["text"] || get_in(choice, ["delta", "content"]) do
      text when is_binary(text) -> text
      _ -> ""
    end
  end

  @doc """
  True when ENDPOINT is served from this machine (or is unparseable), so the
  egress proxy must be skipped.
  """
  def local_endpoint?(endpoint) when is_binary(endpoint) do
    case URI.parse(endpoint).host do
      host when is_binary(host) ->
        host in ["localhost", "127.0.0.1", "0.0.0.0", "::1"] or
          String.ends_with?(host, ".localhost")

      _ ->
        true
    end
  end

  def local_endpoint?(_endpoint), do: true

  # Honour the shared ExHub egress proxy (`:exhub, :proxy`) for remote FIM
  # endpoints. hackney's `:proxy` option takes the raw URL string — the same
  # shape the router's proxy routes pass via `ProxyPlug.proxy_for_provider/1`.
  # The option is only added when a proxy applies, so machine-local endpoints
  # always stay direct.
  defp put_proxy_option(options, endpoint) do
    proxy_url = Application.get_env(:exhub, :proxy, "")

    if is_binary(proxy_url) and proxy_url != "" and not local_endpoint?(endpoint) do
      Keyword.put(options, :proxy, proxy_url)
    else
      options
    end
  end

  defp resolve_api_key(nil, defaults) do
    llms = Application.get_env(:exhub, :llms, %{})
    llm_key = defaults[:llms_key] && llms[defaults[:llms_key]]

    Enum.find_value(
      [
        llm_key && llm_key[:api_key],
        defaults[:app_env_key] && Application.get_env(:exhub, defaults[:app_env_key]),
        defaults[:api_key_env] && System.get_env(defaults[:api_key_env])
      ],
      fn
        nil -> nil
        "" -> nil
        value -> value
      end
    )
  end

  defp resolve_api_key("", _defaults), do: nil
  defp resolve_api_key(value, _defaults) when is_binary(value), do: value
  defp resolve_api_key(_, _defaults), do: nil

  defp style_or(nil, default), do: default || :completions
  defp style_or(value, _default) when value in [:chat, :completions], do: value
  defp style_or("chat", _default), do: :chat
  defp style_or("completions", _default), do: :completions
  defp style_or(_, default), do: default || :completions

  defp string_or(nil, default), do: default
  defp string_or("", default), do: default
  defp string_or(value, _default) when is_binary(value), do: value
  defp string_or(_, default), do: default

  defp positive_int(value, _default) when is_integer(value) and value > 0, do: value
  defp positive_int(_, default), do: default

  defp blank?(nil), do: true
  defp blank?(""), do: true
  defp blank?(_), do: false

  defp truncate_body(body) when is_binary(body) and byte_size(body) > 200 do
    binary_part(body, 0, 200)
  end

  defp truncate_body(body) when is_binary(body), do: body
  defp truncate_body(_), do: ""
end
