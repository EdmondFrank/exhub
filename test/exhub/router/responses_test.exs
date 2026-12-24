defmodule Exhub.Router.ResponsesTest do
  use ExUnit.Case, async: true

  alias Exhub.Router.Config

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
end
