defmodule Exhub.LLMModelsTest do
  use ExUnit.Case, async: true

  alias Exhub.LLMModels

  describe "default_llm_name/0" do
    test "defaults to the hy4-flash model" do
      assert LLMModels.default_llm_name() == "openai/hy4-flash"
    end

    test "the default's base model is a known GiteeAI model" do
      base =
        LLMModels.default_llm_name()
        |> String.split("/", parts: 2)
        |> List.last()
        |> Exhub.Router.ModelVariant.normalize()

      assert base == "hy4-flash"
      assert base in LLMModels.giteeai_models()
      assert LLMModels.known_model?(base)
    end
  end

  describe "giteeai_models/0" do
    test "lists GLM-5.3-Flash verbatim so the token pool applies" do
      assert "GLM-5.3-Flash" in LLMModels.giteeai_models()
      assert LLMModels.model_provider("GLM-5.3-Flash") == :giteeai
      assert LLMModels.known_model?("GLM-5.3-Flash")
    end

    test "lists MiniMax-M3.1-Flash verbatim so the token pool applies" do
      assert "MiniMax-M3.1-Flash" in LLMModels.giteeai_models()
      assert LLMModels.model_provider("MiniMax-M3.1-Flash") == :giteeai
      assert LLMModels.known_model?("MiniMax-M3.1-Flash")
    end

    test "lists HY-MT3-7B verbatim — the exhub-translate default" do
      assert "HY-MT3-7B" in LLMModels.giteeai_models()
      assert LLMModels.model_provider("HY-MT3-7B") == :giteeai
      assert LLMModels.known_model?("HY-MT3-7B")
      refute "HY-MT3-7B" in LLMModels.minimax_models()
    end
  end

  describe "minimax_models/0" do
    test "lists the M3 family under the direct MiniMax provider" do
      assert "minimax-m3.1-flash" in LLMModels.minimax_models()
      assert "minimax-m3" in LLMModels.minimax_models()
      assert LLMModels.model_provider("minimax-m3.1-flash") == :minimaxi
      assert LLMModels.model_provider("minimax-m3") == :minimaxi
    end

    test "lists MiniMax M4 under the direct MiniMax provider" do
      assert "minimax-m4" in LLMModels.minimax_models()
      assert LLMModels.model_provider("minimax-m4") == :minimaxi
      assert LLMModels.get_model_target("minimax-m4") == "https://api.minimax.cn/v1"
      assert LLMModels.known_model?("minimax-m4")
    end

    test "points the provider at the MiniMax open platform" do
      assert LLMModels.provider_url(:minimaxi) == "https://api.minimax.cn/v1"
      assert LLMModels.get_model_target("minimax-m3") == "https://api.minimax.cn/v1"
    end

    test "keeps capitalised ids on the Gitee AI route" do
      assert LLMModels.model_provider("MiniMax-M3.1-Flash") == :giteeai
    end
  end

  describe "build_llms_config/1" do
    test "exposes qwen3.8-flash under the GiteeAI endpoint" do
      config = LLMModels.build_llms_config(%{giteeai_api_key: "test"})

      assert %{api_base: "https://api.moark.com/v1", model: "openai/qwen3.8-flash"} =
               config["openai/qwen3.8-flash"]
    end
  end
end
