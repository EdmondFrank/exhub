defmodule Exhub.Router.ResponsesTest do
  use ExUnit.Case, async: false

  alias Exhub.Router.Config

  setup do
    original = System.get_env("EXHUB_ROUTER_CONFIG")

    on_exit(fn ->
      Exhub.Router.Settings.reload()

      case original do
        nil -> System.delete_env("EXHUB_ROUTER_CONFIG")
        value -> System.put_env("EXHUB_ROUTER_CONFIG", value)
      end
    end)

    System.put_env(
      "EXHUB_ROUTER_CONFIG",
      Path.join(
        System.tmp_dir!(),
        "exhub_missing_router_#{System.unique_integer([:positive])}.json"
      )
    )

    Exhub.Router.Settings.reload()
    :ok
  end

  defp with_provider_order(order) do
    path =
      Path.join(
        System.tmp_dir!(),
        "exhub_router_responses_#{System.unique_integer([:positive])}.json"
      )

    File.write!(path, Jason.encode!(%{"provider_order" => order}))
    System.put_env("EXHUB_ROUTER_CONFIG", path)
    Exhub.Router.Settings.reload()
    on_exit(fn -> File.rm(path) end)
  end

  describe "gpt_model?/1" do
    test "recognises GPT-family model ids" do
      for model <- ~w(
        gpt-5
        gpt-5-codex
        gpt-5.1-codex-max
        gpt-5.4
        gpt-4o
        gpt-4.1-mini
        gpt-3.5-turbo
        gpt-oss-120b
        GPT-5-Codex
        openai/gpt-5
        chatgpt-4o-latest
      ) do
        assert Config.gpt_model?(model), "expected #{inspect(model)} to be gpt-related"
      end
    end

    test "recognises the OpenAI o-series" do
      for model <- ~w(o1 o1-mini o3 o3-mini o4-mini) do
        assert Config.gpt_model?(model)
      end
    end

    test "rejects other models" do
      for model <- [nil, "", "deepseek-v4-pro", "kimi-k2.6", "qwen3.6-flash", "claude-sonnet-4.5"] do
        refute Config.gpt_model?(model)
      end
    end
  end

  describe "get_responses_target/1" do
    test "routes all GPT-related models to Moark" do
      for model <- ~w(gpt-5-codex gpt-4o gpt-oss-120b o3-mini openai/gpt-5) do
        assert Config.get_responses_target(model) == "https://api.moark.com/v1"
      end
    end

    test "falls back to the regular model target for other models" do
      assert Config.get_responses_target("deepseek-v4-pro") == "https://api.moark.com/v1"
      assert Config.get_responses_target(nil) == "https://api.moark.com/v1"
    end
  end

  test "router matches POST /v1/responses" do
    conn = Plug.Test.conn(:post, "/v1/responses", "{}")
    matched = Exhub.Router.match(conn, [])

    assert {"/v1/responses", _fun} = matched.private[:plug_route]
  end

  test "router matches GET /v1/models and its subpaths" do
    conn = Plug.Test.conn(:get, "/v1/models")
    matched = Exhub.Router.match(conn, [])
    assert {"/v1/models", _fun} = matched.private[:plug_route]

    sub = Plug.Test.conn(:get, "/v1/models/capabilities")
    sub_matched = Exhub.Router.match(sub, [])
    assert {"/v1/models" <> _rest, _fun} = sub_matched.private[:plug_route]
  end

  describe "provider_order in router.json for /v1/responses" do
    test "defaults to Moark without proxy when unconfigured" do
      assert Config.responses_provider_for_model("gpt-5-codex") == :giteeai
      assert Config.get_responses_target("gpt-5-codex") == "https://api.moark.com/v1"
      refute Config.use_proxy_for_responses?("gpt-5-codex")
    end

    test "routes GPT models to GPTLoad with proxy when gptload comes first" do
      with_provider_order(["gptload", "giteeai"])

      assert Config.responses_provider_for_model("gpt-5") == :gptload
      assert Config.get_responses_target("gpt-5") == "https://gptload.adekang.cc/v1"
      assert Config.get_responses_target("o3-mini") == "https://gptload.adekang.cc/v1"
      assert Config.use_proxy_for_responses?("gpt-5")
      refute Config.use_proxy_for_responses?("deepseek-v4-pro")
    end

    test "Moark stays first when giteeai precedes gptload" do
      with_provider_order(["giteeai", "gptload"])

      assert Config.get_responses_target("gpt-5") == "https://api.moark.com/v1"
      refute Config.use_proxy_for_responses?("gpt-5")
    end

    test "get_responses_api_key uses gptload key with openai fallback" do
      with_provider_order(["gptload", "giteeai"])
      previous = Application.get_env(:exhub, :gptload_api_key)
      on_exit(fn -> Application.put_env(:exhub, :gptload_api_key, previous) end)

      Application.put_env(:exhub, :gptload_api_key, "your token")
      assert Config.get_responses_api_key("gpt-5") == Application.get_env(:exhub, :openai_api_key)

      Application.put_env(:exhub, :gptload_api_key, "gptload-secret")
      assert Config.get_responses_api_key("gpt-5") == "gptload-secret"
    end
  end

  describe "models_provider/1 for GET /v1/models" do
    test "defaults to Moark unless gptload precedes giteeai in provider_order" do
      assert Config.models_provider() == :giteeai
      with_provider_order(["gptload", "giteeai"])
      assert Config.models_provider() == :gptload
    end

    test "explicit provider argument overrides provider_order" do
      with_provider_order(["gptload", "giteeai"])
      assert Config.models_provider("giteeai") == :giteeai
      assert Config.models_provider("moark") == :giteeai
      assert Config.models_provider("gptload") == :gptload
      assert Config.models_provider("unknown") == :gptload
    end
  end
end
