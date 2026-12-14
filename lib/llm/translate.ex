defmodule Exhub.Llm.Translate do
  alias LangChain.Message

  alias Exhub.Llm.Chain
  alias Exhub.Llm.LlmConfigServer

  @language_names %{
    "ar" => "Arabic",
    "de" => "German",
    "en" => "English",
    "en-gb" => "English",
    "en-us" => "English",
    "es" => "Spanish",
    "fa" => "Persian",
    "fr" => "French",
    "he" => "Hebrew",
    "hi" => "Hindi",
    "id" => "Indonesian",
    "it" => "Italian",
    "ja" => "Japanese",
    "jp" => "Japanese",
    "ko" => "Korean",
    "kr" => "Korean",
    "nl" => "Dutch",
    "pl" => "Polish",
    "pt" => "Portuguese",
    "pt-br" => "Brazilian Portuguese",
    "ru" => "Russian",
    "sv" => "Swedish",
    "th" => "Thai",
    "tr" => "Turkish",
    "uk" => "Ukrainian",
    "vi" => "Vietnamese",
    "zh" => "Simplified Chinese",
    "zh-cn" => "Simplified Chinese",
    "zh-hans" => "Simplified Chinese",
    "zh-hant" => "Traditional Chinese",
    "zh-hk" => "Traditional Chinese",
    "zh-tw" => "Traditional Chinese"
  }

  @doc """
  Translates `content` into `to_lang`, returning only the translated text.

  By default the default LLM model (the one used by `Exhub.Llm.Chain`) is
  used. A dedicated translation model can be configured in two ways:

    * app env `:exhub, :translate_llm` (e.g.
      `config :exhub, translate_llm: "codestral/codestral-latest"`), or
    * per-call via `opts[:llm]`, which takes precedence over the app env.

  When no custom model is configured — or the configured name is not a valid
  LLM name — the default LLM model is used as a fallback.

  ## Options

    * `:llm` — LLM name override (see above).
    * `:context` — provenance hint (buffer name, file, domain) appended as a
      `## Context` section so terminology follows the surrounding subject
      matter.

  ## Prompts

  Shaped after Immersive Translate's "AI Expert" prompts
  (<https://github.com/immersive-translate/immersive-translate>, prompts in
  <https://github.com/immersive-translate/prompts>): the model is framed as a
  *native* translator of the target language, followed by a numbered rule list
  (output only the translation, preserve code/placeholders/markup, keep the
  structure, be idiomatic rather than word-for-word), and the source text sits
  inside an explicit delimiter because translation input is usually code or
  Markdown. See `docs/modules/translate.md`.
  """
  def execute(content, to_lang, opts \\ []) do
    llm_chain = build_llm_chain(opts)
    lang = language_name(to_lang)

    initial_messages = [
      Message.new_system!(system_prompt_for(lang)),
      Message.new_user!(user_prompt_for(content, lang, opts))
    ]

    Chain.execute(llm_chain, initial_messages)
  end

  @doc """
  Fixes grammar, spelling, and punctuation errors in `content` while keeping
  the original meaning, tone, and style (minimal-change correction).

  Uses the same model selection as `execute/3` — the optional custom
  `:exhub, :translate_llm` model, falling back to the default LLM model.
  """
  def fix_grammar(content, opts \\ []) do
    llm_chain = build_llm_chain(opts)

    initial_messages = [
      Message.new_system!(fix_grammar_system_prompt()),
      Message.new_user!(fix_grammar_prompt(content, opts))
    ]

    Chain.execute(llm_chain, initial_messages)
  end

  @doc false
  # Resolves the target-language code the frontend sends (`ZH`, `zh-CN`, `EN`,
  # …) into the language *name* used by the prompts: Immersive Translate
  # addresses the model as a native translator *of the target language*, so the
  # prompt needs "Simplified Chinese", not "ZH". Unknown values pass through
  # unchanged, so a caller may pass a full language name directly.
  def language_name(lang) do
    trimmed =
      case lang do
        nil -> ""
        value when is_binary(value) -> String.trim(value)
        _ -> ""
      end

    key = trimmed |> String.replace("_", "-") |> String.downcase()

    case Map.fetch(@language_names, key) do
      {:ok, name} -> name
      :error when trimmed == "" -> "English"
      :error -> trimmed
    end
  end

  @doc false
  # System prompt for a translation request, in Immersive Translate's "AI
  # Expert" shape: a role sentence that names the target language twice (the
  # model is a *native* translator of it), then a numbered rule list covering
  # the failure modes of Emacs text — leaked preambles, mangled identifiers
  # and placeholders, and Markdown/org markup that must survive.
  def system_prompt_for(lang) do
    """
    You are a professional #{lang} native translator who needs to fluently translate text into #{lang}.

    ## Translation Rules
    1. Output only the translated text — no preamble, no explanation, no notes, and no surrounding quotes or code fences.
    2. Preserve code, identifiers, file paths, URLs, version numbers, numbers, and format placeholders (`%s`, `{:ok, _}`, `${VAR}`) exactly as they appear.
    3. Keep Markdown, HTML, and org markup intact: translate only the human-readable text and place the markup where it reads naturally in #{lang}.
    4. Keep library, product, command, and option names in their original form, and use established #{lang} terminology where it exists.
    5. Preserve the original structure — paragraph breaks, line breaks, list items, and sentence count. Do not merge, split, omit, or add content.
    6. Write idiomatic, natural #{lang} rather than a word-for-word rendering, and keep the terminology consistent throughout.
    7. If the text is already entirely in #{lang}, return it unchanged.
    """
  end

  @doc false
  # User prompt for a translation request. The source is wrapped in `<<<`/`>>>`
  # rather than a Markdown code fence: translation input is frequently code or
  # a docstring, and ``` would be read as part of the payload. Nothing may
  # follow the closing delimiter — a 7B MT model (the HY-MT3-7B default) echoes
  # any trailing instruction into the translation.
  def user_prompt_for(content, lang, opts \\ []) do
    """
    Translate the text between the `<<<` and `>>>` delimiters into #{lang}, following the translation rules. Output only the translated text.

    #{context_section(opts)}<<<
    #{content}
    >>>
    """
  end

  @doc false
  # System prompt for the grammar fixer: the Immersive Translate shape applied
  # to editing instead of translating. The rules forbid rewriting, dropping
  # content, and switching language — the three ways a "fix grammar" model
  # typically damages a code comment.
  def fix_grammar_system_prompt do
    """
    You are a meticulous copy editor who corrects grammar, spelling, and punctuation errors in any language.

    ## Editing Rules
    1. Output only the corrected text — no preamble, no explanation, no notes, and no surrounding quotes or code fences.
    2. Fix only real errors: keep the author's meaning, tone, register, and style. Do not rewrite, paraphrase, shorten, or embellish.
    3. Make the smallest change that fixes the error.
    4. Preserve code, identifiers, file paths, URLs, numbers, and format placeholders exactly as they appear.
    5. Keep the original markup and formatting — paragraph breaks, line breaks, list items, and indentation.
    6. Respond in the original language of the input, whatever that language is. A text that is already correct must be returned exactly as it is — never translated into another language.
    7. If the text is already correct, return it unchanged.
    """
  end

  @doc false
  # Builds the user prompt for a grammar-correcting request. Mirrors the
  # "Fix Grammar & Spelling" mode of the Ai-rewrite extension: minimal
  # corrections, unchanged meaning/tone/style, corrected text only. The input
  # is delimited instead of quoted, and nothing follows the closing delimiter —
  # otherwise the model returns the input wrapped in those quotes.
  def fix_grammar_prompt(content, opts \\ []) do
    """
    Fix only the grammar, spelling, and punctuation errors in the text between the `<<<` and `>>>` delimiters. Keep the original meaning, tone, and style exactly the same. Make minimal changes - only correct actual errors without changing the author's voice or intent. Do not rewrite, paraphrase, shorten, or expand the text, and leave code, identifiers, placeholders, and formatting exactly as they are. Output only the corrected text.

    #{language_pin(content)}#{context_section(opts)}<<<
    #{content}
    >>>
    """
  end

  @doc false
  # Resolves the custom LLM name for a translation request: opts[:llm] wins
  # over the `:exhub, :translate_llm` app env. Returns nil when no custom
  # model is requested (the default LLM should be used).
  def resolve_llm_name(opts) do
    opts
    |> Keyword.get(:llm)
    |> case do
      nil -> Application.get_env(:exhub, :translate_llm)
      name -> name
    end
    |> normalize_name()
  end

  @doc false
  # Cheap script-based source-language hint, used to pin the grammar fixer to
  # the input's language: left unpinned, a small MT model answers an already
  # correct Chinese sentence in Japanese. Returns nil for ambiguous scripts
  # (Latin text), where the rule list alone decides.
  def source_language(content) when is_binary(content) do
    cond do
      Regex.match?(~r/[\p{Hiragana}\p{Katakana}]/u, content) -> "Japanese"
      Regex.match?(~r/\p{Hangul}/u, content) -> "Korean"
      Regex.match?(~r/\p{Han}/u, content) -> "Chinese"
      true -> nil
    end
  end

  def source_language(_), do: nil

  # Renders the language pin for the grammar fixer, inserted before the
  # delimiter so that nothing follows the payload.
  defp language_pin(content) do
    case source_language(content) do
      nil -> ""
      lang -> "The text is in #{lang} — keep the answer in #{lang} and do not translate it.\n\n"
    end
  end

  # Renders the optional `## Context` section of a prompt. Diluted to a single
  # line and capped, so a long buffer name cannot dominate the instructions.
  defp context_section(opts) do
    case opts |> Keyword.get(:context) |> context_hint() do
      nil -> ""
      hint -> "## Context\nThis text comes from `#{hint}`.\n\n"
    end
  end

  defp context_hint(value) when is_binary(value) do
    case value |> String.trim() |> String.replace(~r/\s+/, " ") do
      "" -> nil
      hint -> String.slice(hint, 0, 120)
    end
  end

  defp context_hint(_), do: nil

  defp build_llm_chain(opts) do
    case resolve_llm_name(opts) do
      nil ->
        Chain.create_llm_chain()

      name ->
        if llm_configured?(name) do
          Chain.create_llm_chain(name)
        else
          Chain.create_llm_chain()
        end
    end
  end

  defp llm_configured?(llm_name) do
    Process.whereis(LlmConfigServer) != nil and
      match?({:ok, _}, LlmConfigServer.get_llm_config(llm_name))
  end

  defp normalize_name(name) when is_binary(name) do
    case String.trim(name) do
      "" -> nil
      trimmed -> trimmed
    end
  end

  defp normalize_name(_), do: nil
end
