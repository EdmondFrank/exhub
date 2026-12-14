defmodule Exhub.Llm.TranslateTest do
  use ExUnit.Case, async: true

  alias Exhub.Llm.Translate

  describe "resolve_llm_name/1" do
    setup do
      on_exit(fn -> Application.delete_env(:exhub, :translate_llm) end)
      :ok
    end

    test "returns nil when no custom translate model is configured" do
      Application.delete_env(:exhub, :translate_llm)
      assert Translate.resolve_llm_name([]) == nil
    end

    test "uses the configured :exhub, :translate_llm app env" do
      Application.put_env(:exhub, :translate_llm, "codestral/codestral-latest")
      assert Translate.resolve_llm_name([]) == "codestral/codestral-latest"
    end

    test "prefers the :llm option over the app env" do
      Application.put_env(:exhub, :translate_llm, "codestral/codestral-latest")

      assert Translate.resolve_llm_name(llm: "openai/deepseek-v4-flash") ==
               "openai/deepseek-v4-flash"
    end

    test "treats blank or non-binary values as unconfigured" do
      Application.put_env(:exhub, :translate_llm, "")
      assert Translate.resolve_llm_name([]) == nil

      Application.put_env(:exhub, :translate_llm, "  ")
      assert Translate.resolve_llm_name([]) == nil

      Application.put_env(:exhub, :translate_llm, 42)
      assert Translate.resolve_llm_name([]) == nil
    end
  end

  describe "language_name/1" do
    test "maps the language codes the frontend sends to language names" do
      assert Translate.language_name("ZH") == "Simplified Chinese"
      assert Translate.language_name("zh-cn") == "Simplified Chinese"
      assert Translate.language_name("zh_Hans") == "Simplified Chinese"
      assert Translate.language_name("ZH-TW") == "Traditional Chinese"
      assert Translate.language_name("EN") == "English"
      assert Translate.language_name("JA") == "Japanese"
    end

    test "defaults blank or missing codes to English" do
      assert Translate.language_name("") == "English"
      assert Translate.language_name("   ") == "English"
      assert Translate.language_name(nil) == "English"
      assert Translate.language_name(:zh) == "English"
    end

    test "passes full language names and unknown codes through unchanged" do
      assert Translate.language_name("Brazilian Portuguese") == "Brazilian Portuguese"
      assert Translate.language_name(" Klingon ") == "Klingon"
      assert Translate.language_name("XX") == "XX"
    end
  end

  describe "system_prompt_for/1" do
    test "frames the model as a native translator of the target language" do
      prompt = Translate.system_prompt_for("Simplified Chinese")

      assert prompt =~ "You are a professional Simplified Chinese native translator"
      assert prompt =~ "fluently translate text into Simplified Chinese"
      assert prompt =~ "## Translation Rules"
      assert prompt =~ "Output only the translated text"
    end

    test "protects code, placeholders, markup, and structure" do
      prompt = Translate.system_prompt_for("English")

      assert prompt =~ "identifiers"
      assert prompt =~ "format placeholders"
      assert prompt =~ "Markdown, HTML, and org markup"
      assert prompt =~ "sentence count"
      assert prompt =~ "idiomatic"
      assert prompt =~ "return it unchanged"
    end
  end

  describe "user_prompt_for/3" do
    test "delimits the input so it cannot collide with markdown code fences" do
      prompt = Translate.user_prompt_for("let x = 1", "English")

      assert prompt =~ "into English"
      assert prompt =~ "<<<\nlet x = 1\n>>>"
      refute prompt =~ "```"
      # Nothing may follow the closing delimiter — a 7B MT model echoes it.
      assert String.trim_trailing(prompt) =~ ~r/>>>\z/
    end

    test "adds a context hint when one is given" do
      prompt = Translate.user_prompt_for("hello", "English", context: "lib/llm/chain.ex")

      assert prompt =~ "## Context"
      assert prompt =~ "`lib/llm/chain.ex`"
    end

    test "omits the context section when the hint is absent or blank" do
      refute Translate.user_prompt_for("hello", "English") =~ "## Context"
      refute Translate.user_prompt_for("hello", "English", context: "   ") =~ "## Context"
      refute Translate.user_prompt_for("hello", "English", context: nil) =~ "## Context"
    end

    test "collapses whitespace in the context hint" do
      prompt = Translate.user_prompt_for("hello", "English", context: " *scratch*  two\nlines ")

      assert prompt =~ "`*scratch* two lines`"
    end
  end

  describe "source_language/1" do
    test "detects CJK scripts" do
      assert Translate.source_language("这个函数会返回错误") == "Chinese"
      assert Translate.source_language("この関数はエラーを返します") == "Japanese"
      assert Translate.source_language("이 함수는 오류를 반환합니다") == "Korean"
    end

    test "returns nil for Latin text and non-binary input" do
      assert Translate.source_language("the cat sat on the mat") == nil
      assert Translate.source_language("") == nil
      assert Translate.source_language(nil) == nil
    end
  end

  describe "fix_grammar_system_prompt/0" do
    test "forbids rewriting, language switching, and commentary" do
      prompt = Translate.fix_grammar_system_prompt()

      assert prompt =~ "copy editor"
      assert prompt =~ "## Editing Rules"
      assert prompt =~ "Do not rewrite, paraphrase, shorten, or embellish"
      assert prompt =~ "Respond in the original language of the input"
      assert prompt =~ "return it unchanged"
    end
  end

  describe "fix_grammar_prompt/1" do
    test "asks for minimal grammar/spelling corrections keeping meaning, tone, and style" do
      prompt = Translate.fix_grammar_prompt("i wud like 2 go")

      assert prompt =~ "Fix only the grammar, spelling, and punctuation errors"
      assert prompt =~ "Keep the original meaning, tone, and style exactly the same"
      assert prompt =~ "Make minimal changes"
    end

    test "delimits the content and leaves nothing after the closing delimiter" do
      prompt = Translate.fix_grammar_prompt("He go to school yesterday.")

      assert prompt =~ "<<<\nHe go to school yesterday.\n>>>"
      refute prompt =~ "```"
      # The input is not quoted: a quoted input comes back wrapped in quotes.
      refute prompt =~ ~s["He go to school yesterday."]
      assert String.trim_trailing(prompt) =~ ~r/>>>\z/
    end

    test "does not instruct to translate or change language" do
      prompt = Translate.fix_grammar_prompt("bonjour tout le monde")

      refute prompt =~ ~r/translate/i
      refute prompt =~ "to `EN`"
    end

    test "protects code and placeholders from being rewritten" do
      prompt = Translate.fix_grammar_prompt("call `foo/2` when {:ok, value} arrives")

      assert prompt =~ "leave code, identifiers, placeholders, and formatting exactly as they are"
    end

    test "pins the answer to a CJK input's language" do
      assert Translate.fix_grammar_prompt("这个函数会返回错误") =~
               "The text is in Chinese — keep the answer in Chinese and do not translate it."

      assert Translate.fix_grammar_prompt("この関数はエラーを返します") =~ "The text is in Japanese"

      refute Translate.fix_grammar_prompt("le chat est sur la table") =~ "The text is in"
    end

    test "adds the context hint before the input" do
      prompt = Translate.fix_grammar_prompt("teh cat sat", context: "*git-commit*")

      assert prompt =~ "## Context"
      assert prompt =~ "`*git-commit*`"
    end
  end
end
