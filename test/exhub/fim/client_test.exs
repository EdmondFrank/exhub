defmodule Exhub.Fim.ClientTest do
  use ExUnit.Case, async: false

  alias Exhub.Fim.Client

  # Captures the previous :llms / :deepseek_api_key app env so parallel test
  # modules never observe mutated state.
  setup do
    previous_llms = Application.get_env(:exhub, :llms)
    previous_deepseek = Application.get_env(:exhub, :deepseek_api_key)

    on_exit(fn ->
      restore_app_env(:llms, previous_llms)
      restore_app_env(:deepseek_api_key, previous_deepseek)
      System.delete_env("DEEPSEEK_API_KEY")
    end)

    :ok
  end

  defp restore_app_env(key, nil), do: Application.delete_env(:exhub, key)
  defp restore_app_env(key, value), do: Application.put_env(:exhub, key, value)

  describe "build_prompt/1" do
    test "concatenates language-and-tab and before-cursor" do
      context = %{"language-and-tab" => "# language: elixir", "before-cursor" => "def foo do"}
      assert Client.build_prompt(context) == "# language: elixir\ndef foo do"
    end

    test "defaults missing keys to empty strings" do
      assert Client.build_prompt(%{}) == "\n"
      assert Client.build_prompt(nil) == "\n"
    end
  end

  describe "build_suffix/1" do
    test "returns after-cursor" do
      assert Client.build_suffix(%{"after-cursor" => "end"}) == "end"
    end

    test "defaults missing key to empty string" do
      assert Client.build_suffix(%{}) == ""
    end
  end

  describe "parse_sse/1" do
    test "extracts choices[0].text from data lines" do
      body = """
      data: {"choices":[{"text":"def "}]}

      data: {"choices":[{"text":"foo"}]}

      data: [DONE]
      """

      assert Client.parse_sse(body) == "def foo"
    end

    test "skips comment/blank lines and malformed JSON" do
      body = "some comment\ndata: {not json}\ndata: {\"choices\":[{\"text\":\"ok\"}]}\n"
      assert Client.parse_sse(body) == "ok"
    end

    test "handles empty and non-binary input" do
      assert Client.parse_sse("") == ""
      assert Client.parse_sse(nil) == ""
      assert Client.parse_sse(%{}) == ""
    end

    test "substring choices text may contain escaped quotes" do
      body = ~s(data: {"choices":[{"text":"say \\"hi\\""}]}\n)
      assert Client.parse_sse(body) == ~s(say "hi")
    end

    test "ignores reasoning-only chat chunks (thinking disabled on MoArk)" do
      body = """
      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"role":"assistant","content":""}}]}

      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"reasoning":"pondering"}}]}

      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"content":"    return a + b"}}]}

      data: [DONE]
      """

      assert Client.parse_sse(body) == "    return a + b"
    end

    test "extracts choices[0].delta.content from Codestral chat chunks" do
      # Codestral's /fim/completions streams chat.completion.chunk objects, so
      # reading only choices[0].text silently produced "" (no suggestions).
      body = """
      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"role":"assistant","content":""}}]}

      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"content":"\\n   "}}]}

      data: {"object":"chat.completion.chunk","choices":[{"index":0,"delta":{"content":"if n < 2"}}]}

      data: [DONE]
      """

      assert Client.parse_sse(body) == "\n   if n < 2"
    end
  end

  describe "provider_config/2" do
    test "codestral defaults" do
      config = Client.provider_config("codestral")
      assert config.endpoint == "https://codestral.mistral.ai/v1/fim/completions"
      assert config.model == "codestral-latest"
      assert config.timeout_ms == 60_000
      assert is_binary(config.api_key) or is_nil(config.api_key)
    end

    test "openai-fim-compatible defaults" do
      config = Client.provider_config("openai-fim-compatible")
      assert config.endpoint == "https://api.deepseek.com/beta/completions"
      assert config.model == "deepseek-chat"
    end

    test "moark defaults use the OpenAI-compatible chat endpoint" do
      config = Client.provider_config("moark")
      assert config.endpoint == "https://api.moark.com/v1/chat/completions"
      assert config.model == "Qwen3.5-4B"
      assert config.style == :chat
      assert config.timeout_ms == 60_000
    end

    test "prompt/suffix providers default to the completions style" do
      assert Client.provider_config("codestral").style == :completions
      assert Client.provider_config("openai-fim-compatible").style == :completions
    end

    test "opts can switch a provider to the chat style" do
      config = Client.provider_config("codestral", %{"style" => "chat"})
      assert config.style == :chat
    end

    test "resolves the shared Gitee AI key for moark" do
      previous = Application.get_env(:exhub, :giteeai_api_key)
      Application.put_env(:exhub, :giteeai_api_key, "gitee-key")
      on_exit(fn -> restore_app_env(:giteeai_api_key, previous) end)

      assert Client.provider_config("moark").api_key == "gitee-key"
    end

    test "opts override defaults" do
      config =
        Client.provider_config("codestral", %{
          "model" => "m",
          "endpoint" => "http://localhost:1234/v1",
          "api_key" => "explicit",
          "timeout_ms" => 5_000
        })

      assert config.model == "m"
      assert config.endpoint == "http://localhost:1234/v1"
      assert config.api_key == "explicit"
      assert config.timeout_ms == 5_000
    end

    test "ignores invalid timeout_ms and n" do
      config = Client.provider_config("codestral", %{"timeout_ms" => -1, "n" => 0})
      assert config.timeout_ms == 60_000
    end

    test "unknown provider yields empty config without crashing" do
      config = Client.provider_config("bogus")
      assert is_nil(config.endpoint)
      assert is_nil(config.model)
      assert is_nil(config.api_key)
      assert config.timeout_ms == 60_000
    end

    test "resolves llms entry api key for codestral" do
      Application.put_env(:exhub, :llms, %{
        "codestral/codestral-latest" => %{api_key: "llms-key"}
      })

      assert Client.provider_config("codestral").api_key == "llms-key"
    end

    test "falls back to OS env when app env unset" do
      Application.delete_env(:exhub, :llms)
      Application.delete_env(:exhub, :deepseek_api_key)
      System.put_env("DEEPSEEK_API_KEY", "env-key")
      assert Client.provider_config("openai-fim-compatible").api_key == "env-key"
    end

    test "explicit api_key wins over llms" do
      Application.put_env(:exhub, :llms, %{
        "codestral/codestral-latest" => %{api_key: "llms-key"}
      })

      assert Client.provider_config("codestral", %{"api_key" => "explicit"}).api_key == "explicit"
    end
  end

  describe "request_body/2" do
    test "chat providers continue a prefilled assistant turn" do
      context = %{
        "language-and-tab" => "# language: python",
        "before-cursor" => "def add(a, b):\n    ",
        "after-cursor" => "\n    return a + b"
      }

      body = Client.request_body(Client.provider_config("moark"), context)

      assert body["model"] == "Qwen3.5-4B"
      assert body["stream"] == true
      assert body["max_tokens"] == 96

      # `add_generation_prompt: false` is what makes the model continue the
      # assistant prefill instead of rewriting it as a new turn.
      assert body["chat_template_kwargs"] == %{
               "enable_thinking" => false,
               "add_generation_prompt" => false
             }

      assert [system, user, assistant] = body["messages"]
      assert system["role"] == "system"
      assert system["content"] =~ "code completion"

      assert user["role"] == "user"
      assert user["content"] =~ "# language: python"
      assert user["content"] =~ "return a + b"
      refute user["content"] =~ "<contextBeforeCursor>"

      assert assistant["role"] == "assistant"
      # The indentation-only last line is dropped from the prefill, so the
      # model emits it once instead of double-indenting the cursor line.
      assert assistant["content"] == "def add(a, b):\n"
      refute Map.has_key?(body, "suffix")
    end

    test "chat prompt tells the model not to repeat code after the cursor" do
      context = %{
        "language-and-tab" => "# language: python",
        "before-cursor" => "def f(a):\n    ",
        "after-cursor" => "\n    return a\n"
      }

      body = Client.request_body(Client.provider_config("moark"), context)
      [system, user, _assistant] = body["messages"]
      assert system["content"] =~ "Continue the assistant message"
      assert user["content"] =~ "do NOT repeat"
      refute user["content"] =~ "The file continues after the cursor with"
    end

    test "prose contexts use the text continuation prompt" do
      context = %{
        "before-cursor" => "please help",
        "after-cursor" => "",
        "language-and-tab" => "",
        "prose" => true
      }

      body = Client.request_body(Client.provider_config("moark"), context)
      assert body["max_tokens"] == 32
      [system, user, assistant] = body["messages"]
      assert system["content"] =~ "text completion"
      assert user["content"] =~ "Continue the sentence"
      assert assistant["content"] == "please help"
      refute user["content"] =~ "Code that follows"
    end

    test "chat variants raise the sampling temperature" do
      config = Client.provider_config("moark")
      context = %{"before-cursor" => "def f do\n  "}

      t0 = Client.request_body(config, context, 0)["temperature"]
      t1 = Client.request_body(config, context, 1)["temperature"]
      t2 = Client.request_body(config, context, 2)["temperature"]

      assert_in_delta t0, 0.2, 0.001
      assert t1 > t0
      assert t2 > t1
      assert Client.request_body(config, context, 10)["temperature"] <= 0.8
    end

    test "prose variants use a wider temperature range" do
      config = Client.provider_config("moark")
      context = %{"before-cursor" => "please help", "after-cursor" => "", "prose" => true}

      t0 = Client.request_body(config, context, 0)["temperature"]
      t1 = Client.request_body(config, context, 1)["temperature"]
      t2 = Client.request_body(config, context, 2)["temperature"]

      assert_in_delta t0, 0.5, 0.001
      assert t1 > t0
      assert t2 > t1
      assert Client.request_body(config, context, 10)["temperature"] <= 1.0
    end

    test "chat prefill falls back to the language comment on an empty buffer" do
      context = %{
        "language-and-tab" => "# language: elixir",
        "before-cursor" => "",
        "after-cursor" => ""
      }

      body = Client.request_body(Client.provider_config("moark"), context)
      assert [_system, _user, assistant] = body["messages"]
      assert assistant["content"] == "# language: elixir"
    end

    test "chat prefill keeps the recent lines of a long file" do
      before_cursor = String.duplicate("this line is filler\n", 200) <> "    last_line"
      context = %{"before-cursor" => before_cursor, "after-cursor" => ""}

      body = Client.request_body(Client.provider_config("moark"), context)
      assert [_system, _user, assistant] = body["messages"]

      assert String.ends_with?(assistant["content"], "    last_line")
      # Truncation happens on a line boundary, never mid-line.
      assert String.starts_with?(assistant["content"], "this line is filler\n")
      assert byte_size(assistant["content"]) <= 2_000
    end

    test "completion providers keep the prompt/suffix body" do
      context = %{"before-cursor" => "x", "after-cursor" => "y"}

      body = Client.request_body(Client.provider_config("codestral"), context)

      assert body["prompt"] == "\nx"
      assert body["suffix"] == "y"
      assert body["stream"] == true
      refute Map.has_key?(body, "messages")
    end
  end

  describe "sanitize_completion/2" do
    test "drops model indentation on an indentation-only cursor line" do
      context = %{
        "before-cursor" => "defmodule Demo do\n  def add(a, b) do\n    ",
        "after-cursor" => "\n  end\nend\n"
      }

      assert Client.sanitize_completion("    a + b\n  end\nend", context) == "a + b"
    end

    test "cuts the completion where it leaves the cursor block" do
      context = %{
        "before-cursor" => "def fibonacci(n):\n    \"\"\"Doc.\"\"\"\n    ",
        "after-cursor" => "\n\nfib(5)\n"
      }

      raw =
        "    if n <= 1:\n        return n\n    return fibonacci(n - 1) + fibonacci(n - 2)\n\n\ndef main():\n    print(fib(5))"

      assert Client.sanitize_completion(raw, context) ==
               "if n <= 1:\n        return n\n    return fibonacci(n - 1) + fibonacci(n - 2)"
    end

    test "cuts a line that repeats the next after-cursor line" do
      context = %{"before-cursor" => "    foo()\n    ", "after-cursor" => "bar()\n"}

      assert Client.sanitize_completion("    bar()\n    baz()", context) == ""
      assert Client.sanitize_completion("    qux()\n    bar()", context) == "qux()"
    end

    test "removes a repeated prose prompt" do
      context = %{
        "before-cursor" => "Let's refactor the ",
        "after-cursor" => "",
        "prose" => true
      }

      assert Client.sanitize_completion(
               "Let's refactor the code to make it more efficient.",
               context
             ) == "code to make it more efficient."

      context = %{"before-cursor" => "please help", "after-cursor" => "", "prose" => true}
      assert Client.sanitize_completion("please help me.", context) == " me."
      assert Client.sanitize_completion("me.", context) == " me."
    end

    test "drops shell-maker prompt markers" do
      assert Client.sanitize_completion("hello<shell-maker-end-of-prompt>", %{}) == "hello"
    end

    test "keeps a leading newline and indentation" do
      # Accepting this must start a new, indented line instead of gluing the
      # text onto the current one.
      assert Client.sanitize_completion("\n        before_cursor,  \n", %{}) ==
               "\n        before_cursor,"
    end

    test "removes the text repeated from the prefill" do
      context = %{"before-cursor" => "  def init(_opts) do"}
      assert Client.sanitize_completion("do\n  {:ok, %{}}", context) == "\n  {:ok, %{}}"
    end

    test "removes a repeat of the last word even when indented or on a new line" do
      context = %{"before-cursor" => "def handle_info(msg, state) do"}

      assert Client.sanitize_completion("  do\n  {:noreply, state}", context) ==
               "\n  {:noreply, state}"

      assert Client.sanitize_completion("\n  do\n  {:noreply, state}", context) ==
               "\n  {:noreply, state}"
    end

    test "keeps words that merely start with the repeated text" do
      context = %{"before-cursor" => "  defp f do"}

      assert Client.sanitize_completion("  doing_work()", context) == "  doing_work()"
    end

    test "drops markdown fences and prompt artefacts" do
      text = "```elixir\n<contextAfterCursor>\n  :ok\n```"

      assert Client.sanitize_completion(text, %{}) == "  :ok"
      assert Client.sanitize_completion("<contextAfterCursor>", %{}) == ""
    end

    test "strips markdown bold emphasis wrapped around every token" do
      assert Client.sanitize_completion(
               "[**x** **for** **x** **in** **nums** **if** **x** **>** **0**]",
               %{}
             ) == "[x for x in nums if x > 0]"

      # A genuine exponent operator is not emphasis.
      assert Client.sanitize_completion("2 ** 3", %{}) == "2 ** 3"
    end

    test "drops tool calls" do
      assert Client.sanitize_completion(~s(<function name="code_editor">), %{}) == ""
    end

    test "handles empty and non-binary input" do
      assert Client.sanitize_completion("", %{}) == ""
      assert Client.sanitize_completion(nil, %{}) == ""
      assert Client.sanitize_completion(%{}, %{}) == ""
    end
  end

  describe "egress proxy" do
    test "local_endpoint?/1 skips the proxy for machine-local endpoints" do
      assert Client.local_endpoint?("http://localhost:11434/api/generate")
      assert Client.local_endpoint?("http://127.0.0.1:8080/v1/completions")
      refute Client.local_endpoint?("https://codestral.mistral.ai/v1/fim/completions")
    end

    test "complete/3 sends remote requests through the configured proxy" do
      previous = Application.get_env(:exhub, :proxy)
      # Unroutable proxy: proves the :proxy option reaches hackney instead of
      # dialing codestral direct (a direct dial fails differently on this
      # network, so any non-econnrefused error means the option was dropped).
      Application.put_env(:exhub, :proxy, "http://127.0.0.1:1")
      on_exit(fn -> restore_app_env(:proxy, previous) end)

      # `mix test --no-start` never boots :httpoison, which owns the hackney pool.
      {:ok, _} = Application.ensure_all_started(:httpoison)

      assert {:error, reason} =
               Client.complete("codestral", %{"before-cursor" => "x"}, %{"api_key" => "k"})

      assert reason =~ "econnrefused"
    end
  end

  describe "complete/3" do
    test "returns error without making a request when the API key is missing" do
      Application.delete_env(:exhub, :llms)
      System.delete_env("CODESTRAL_API_KEY")

      assert {:error, message} = Client.complete("codestral", %{"before-cursor" => "x"})
      assert message =~ "API key not configured"
    end
  end
end
