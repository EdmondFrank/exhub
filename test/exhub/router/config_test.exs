defmodule Exhub.Router.ConfigTest do
  use ExUnit.Case, async: false

  alias Exhub.Router.Config
  alias Exhub.Router.Settings

  @deepseek_config ~s({"headers":[{"models":["deepseek-*"],"providers":["openai"],"headers":{"X-package-id":"8848"}}]})

  setup do
    original = System.get_env("EXHUB_ROUTER_CONFIG")

    path =
      Path.join(
        System.tmp_dir!(),
        "exhub_router_cfg_#{System.unique_integer([:positive])}.json"
      )

    File.write!(path, @deepseek_config)
    System.put_env("EXHUB_ROUTER_CONFIG", path)

    on_exit(fn ->
      Settings.reload()
      File.rm(path)

      case original do
        nil -> System.delete_env("EXHUB_ROUTER_CONFIG")
        value -> System.put_env("EXHUB_ROUTER_CONFIG", value)
      end
    end)

    %{config_path: path}
  end

  test "adds the package id header for DeepSeek OpenAI models" do
    headers = Config.get_auth_headers("deepseek-v3", :openai)

    assert {"X-package-id", "8848"} in headers
  end

  test "does not add the DeepSeek package id header for other models" do
    headers = Config.get_auth_headers("kimi-k2.5", :openai)

    refute {"X-package-id", "8848"} in headers
  end

  test "does not add the DeepSeek package id header for other providers" do
    headers = Config.get_auth_headers("deepseek-v3", :anthropic)

    refute {"X-package-id", "8848"} in headers
  end

  test "adds a per-request X-Client-Request-Id header for RunInfra models" do
    h1 = Config.get_auth_headers("qwen3-8-27b", :openai)
    h2 = Config.get_auth_headers("qwen3-8-27b", :openai)

    [{name, id1}] = for {n, v} <- h1, n == "X-Client-Request-Id", do: {n, v}
    [{name, id2}] = for {n, v} <- h2, n == "X-Client-Request-Id", do: {n, v}

    assert name == "X-Client-Request-Id"
    assert id1 != id2
    assert {:ok, _} = UUID.info(id1)
  end

  test "does not add X-Client-Request-Id for non-RunInfra models" do
    headers = Config.get_auth_headers("deepseek-v3", :openai)

    refute Enum.any?(headers, fn {n, _} -> n == "X-Client-Request-Id" end)
  end

  test "configured values replace duplicate non-sensitive base header names", %{config_path: path} do
    File.write!(
      path,
      ~s({"headers":[{"models":["deepseek-v3"],"headers":{"X-Failover-Enabled":"false"}}]})
    )

    Settings.reload()

    headers = Config.get_auth_headers("deepseek-v3", :openai)
    assert {"X-Failover-Enabled", "false"} in headers
    refute {"X-Failover-Enabled", "true"} in headers
  end

  test "configured credential headers cannot override Exhub authorization" do
    path =
      Path.join(
        System.tmp_dir!(),
        "exhub_router_cfg_#{System.unique_integer([:positive])}.json"
      )

    File.write!(
      path,
      ~s({"headers":[{"headers":{"authorization":"attacker","X-Api-Key":"attacker","X-package-id":"8848"}}]})
    )

    System.put_env("EXHUB_ROUTER_CONFIG", path)
    Settings.reload()

    headers = Config.get_auth_headers("deepseek-v3", :openai)

    refute {"authorization", "attacker"} in headers
    refute {"X-Api-Key", "attacker"} in headers
    assert {"X-package-id", "8848"} in headers

    # The real authorization header from Exhub is still present.
    assert Enum.any?(headers, fn
             {"authorization", value} -> String.starts_with?(value, "Bearer ")
             _ -> false
           end)
  end

  test "reload after editing the file makes the next lookup use the new value" do
    path =
      Path.join(
        System.tmp_dir!(),
        "exhub_router_cfg_#{System.unique_integer([:positive])}.json"
      )

    File.write!(path, ~s({"headers":[{"headers":{"X-version":"1"}}]}))
    System.put_env("EXHUB_ROUTER_CONFIG", path)
    Settings.reload()

    assert {"X-version", "1"} in Config.get_auth_headers("deepseek-v3", :openai)

    File.write!(path, ~s({"headers":[{"headers":{"X-version":"2"}}]}))
    Settings.reload()

    headers = Config.get_auth_headers("deepseek-v3", :openai)
    assert {"X-version", "2"} in headers
    refute {"X-version", "1"} in headers
  end

  test "malformed router settings fall back to base auth headers safely" do
    path =
      Path.join(
        System.tmp_dir!(),
        "exhub_router_cfg_#{System.unique_integer([:positive])}.json"
      )

    File.write!(path, "not json {{{")
    System.put_env("EXHUB_ROUTER_CONFIG", path)
    Settings.reload()

    headers = Config.get_auth_headers("deepseek-v3", :openai)
    refute {"X-package-id", "8848"} in headers

    assert Enum.any?(headers, fn
             {"authorization", value} -> String.starts_with?(value, "Bearer ")
             _ -> false
           end)
  end

  describe "orcarouter models" do
    setup do
      original = Application.get_env(:exhub, :orcarouter_api_key)
      Application.put_env(:exhub, :orcarouter_api_key, "orcarouter-test-key")

      on_exit(fn ->
        if original == nil,
          do: Application.delete_env(:exhub, :orcarouter_api_key),
          else: Application.put_env(:exhub, :orcarouter_api_key, original)
      end)

      :ok
    end

    @orcarouter_models [
      "tencent/hy3-free",
      "deepseek/deepseek-v4-flash-free",
      "qwen/qwen3.8-27b-free"
    ]

    test "routes to the orcarouter endpoint" do
      for model <- @orcarouter_models do
        assert Config.get_model_target(model) == "https://api.orcarouter.ai/v1"
      end
    end

    test "resolves the orcarouter api key" do
      for model <- @orcarouter_models do
        assert Config.get_model_api_key(model) == "orcarouter-test-key"
      end
    end

    test "uses the configured proxy for orcarouter models" do
      for model <- @orcarouter_models do
        assert Config.use_proxy_for_model?(model)
      end
    end

    test "sends plain Bearer authorization for orcarouter models" do
      for model <- @orcarouter_models do
        headers = Config.get_auth_headers(model, :openai)

        assert {"authorization", "Bearer orcarouter-test-key"} in headers
        refute Enum.any?(headers, fn {n, _} -> n == "X-Client-Request-Id" end)
        refute Enum.any?(headers, fn {n, _} -> n == "X-Failover-Enabled" end)
      end
    end
  end

  describe "bai models" do
    setup do
      original = Application.get_env(:exhub, :bai_api_key)
      Application.put_env(:exhub, :bai_api_key, "bai-test-key")

      on_exit(fn ->
        if original == nil,
          do: Application.delete_env(:exhub, :bai_api_key),
          else: Application.put_env(:exhub, :bai_api_key, original)
      end)

      :ok
    end

    @bai_models ["deepseek-v4-flash"]

    test "routes to the bai endpoint" do
      for model <- @bai_models do
        assert Config.get_model_target(model) == "https://api.b.ai/v1"
      end
    end

    test "resolves the bai api key" do
      for model <- @bai_models do
        assert Config.get_model_api_key(model) == "bai-test-key"
      end
    end

    test "uses the configured proxy for bai models" do
      for model <- @bai_models do
        assert Config.use_proxy_for_model?(model)
      end
    end

    test "sends plain Bearer authorization for bai models" do
      for model <- @bai_models do
        headers = Config.get_auth_headers(model, :openai)

        assert {"authorization", "Bearer bai-test-key"} in headers
        refute Enum.any?(headers, fn {n, _} -> n == "X-Client-Request-Id" end)
        refute Enum.any?(headers, fn {n, _} -> n == "X-Failover-Enabled" end)
      end
    end
  end

  describe "amd models" do
    setup do
      original = Application.get_env(:exhub, :amd_api_key)
      Application.put_env(:exhub, :amd_api_key, "amd-test-key")

      on_exit(fn ->
        if original == nil,
          do: Application.delete_env(:exhub, :amd_api_key),
          else: Application.put_env(:exhub, :amd_api_key, original)
      end)

      :ok
    end

    @amd_models [
      "DeepSeek-V4-Flash-Vision-Exp",
      "DeepSeek-V4-Flash",
      "Qwen3.8-Flash-Next",
      "MiniCPM5-1B"
    ]

    test "routes to the amd endpoint" do
      for model <- @amd_models do
        assert Config.get_model_target(model) == "https://developer.amd.com.cn/radeon/api/v1"
      end
    end

    test "resolves the amd api key" do
      for model <- @amd_models do
        assert Config.get_model_api_key(model) == "amd-test-key"
      end
    end

    test "does not use the configured proxy for amd models" do
      for model <- @amd_models do
        refute Config.use_proxy_for_model?(model)
      end
    end

    test "sends plain Bearer authorization for amd models" do
      for model <- @amd_models do
        headers = Config.get_auth_headers(model, :openai)

        assert {"authorization", "Bearer amd-test-key"} in headers
        refute Enum.any?(headers, fn {n, _} -> n == "X-Client-Request-Id" end)
        refute Enum.any?(headers, fn {n, _} -> n == "X-Failover-Enabled" end)
      end
    end
  end

  describe "get_pooled_auth_headers/3" do
    setup do
      original = %{
        giteeai_api_key: Application.get_env(:exhub, :giteeai_api_key),
        giteeai_token_api_key: Application.get_env(:exhub, :giteeai_token_api_key),
        giteeai_request_api_key: Application.get_env(:exhub, :giteeai_request_api_key),
        giteeai_pool_weights: Application.get_env(:exhub, :giteeai_pool_weights)
      }

      Application.put_env(:exhub, :giteeai_api_key, "default-key")
      Application.delete_env(:exhub, :giteeai_token_api_key)
      Application.delete_env(:exhub, :giteeai_request_api_key)
      Application.delete_env(:exhub, :giteeai_pool_weights)

      on_exit(fn ->
        Enum.each(original, fn {key, value} ->
          if value == nil,
            do: Application.delete_env(:exhub, key),
            else: Application.put_env(:exhub, key, value)
        end)
      end)

      :ok
    end

    test "uses the default key and keeps failover header when the pool is disabled" do
      headers =
        Config.get_pooled_auth_headers("deepseek-v3", :openai, %{
          "messages" => [%{"content" => "Hello"}]
        })

      assert {"authorization", "Bearer default-key"} in headers
      assert {"X-Failover-Enabled", "true"} in headers
    end

    test "selects the token-based pool key for small contexts" do
      Application.put_env(:exhub, :giteeai_token_api_key, "token-key")
      Application.put_env(:exhub, :giteeai_request_api_key, "request-key")

      headers =
        Config.get_pooled_auth_headers("deepseek-v3", :openai, %{
          "messages" => [%{"content" => "short"}]
        })

      assert {"authorization", "Bearer token-key"} in headers
    end

    test "selects the request-based pool key at or above the threshold" do
      Application.put_env(:exhub, :giteeai_token_api_key, "token-key")
      Application.put_env(:exhub, :giteeai_request_api_key, "request-key")

      headers =
        Config.get_pooled_auth_headers("qwen3.5-27b", :openai, %{
          "messages" => [%{"content" => String.duplicate("x", 400_001)}]
        })

      assert {"authorization", "Bearer request-key"} in headers
    end

    test "uses the pooled key with an x-api-key header for anthropic requests" do
      Application.put_env(:exhub, :giteeai_token_api_key, "token-key")

      headers =
        Config.get_pooled_auth_headers("deepseek-v3", :anthropic, %{
          "messages" => [%{"content" => "short"}]
        })

      assert {"x-api-key", "token-key"} in headers
      assert {"X-Failover-Enabled", "true"} in headers
    end

    test "falls back to the default key for anthropic requests when the pool is disabled" do
      headers = Config.get_pooled_auth_headers("deepseek-v3", :anthropic, %{})

      assert {"x-api-key", "default-key"} in headers
      assert {"X-Failover-Enabled", "true"} in headers
    end
  end

  describe "model-name variant suffixes" do
    test "provider routing uses the base model" do
      assert Config.provider_for_model("qwen3.6-flash--no-think") ==
               Config.provider_for_model("qwen3.6-flash")

      assert Config.provider_for_model("qwen3.6-flash--no-think") == :giteeai
    end

    test "the target URL uses the base model" do
      assert Config.get_model_target("qwen3.6-flash--no-think") ==
               Config.get_model_target("qwen3.6-flash")
    end

    test "a non-Qwen name with an unrecognised suffix is not normalised" do
      assert Config.provider_for_model("deepseek-v3--no-think") == :default
    end
  end

  describe "minimax models" do
    setup do
      original = Application.get_env(:exhub, :minimax_api_key)
      Application.put_env(:exhub, :minimax_api_key, "minimax-test-key")

      on_exit(fn ->
        if original == nil,
          do: Application.delete_env(:exhub, :minimax_api_key),
          else: Application.put_env(:exhub, :minimax_api_key, original)
      end)

      :ok
    end

    test "routes the M4 and M3 families to the MiniMax CN endpoint" do
      for model <- ["minimax-m4", "minimax-m3.1-flash", "minimax-m3"] do
        assert Config.provider_for_model(model) == :minimaxi
        assert Config.get_model_target(model) == "https://api.minimax.cn/v1"
      end
    end

    test "resolves the MiniMax api key" do
      assert Config.get_model_api_key("minimax-m3.1-flash") == "minimax-test-key"
    end

    test "sends plain Bearer authorization for MiniMax models" do
      headers = Config.get_auth_headers("minimax-m3.1-flash", :openai)

      assert {"authorization", "Bearer minimax-test-key"} in headers
      refute Enum.any?(headers, fn {name, _} -> name == "X-Failover-Enabled" end)
    end

    test "targets the MiniMax Anthropic-compatible endpoint" do
      assert Config.get_anthropic_target("minimax-m3.1-flash") ==
               "https://api.minimax.cn/anthropic/v1"

      assert Config.get_anthropic_target("minimax-m2.1") ==
               "https://api.minimax.cn/anthropic/v1"
    end
  end

  describe "resolve_model_alias/1" do
    test "resolves Gitee AI upstream aliases" do
      assert Config.resolve_model_alias("deepseek-v4-flash") == "deepseek-v4-flash-0731"
      assert Config.resolve_model_alias("deepseek-v4-pro") == "deepseek-v4-pro-0813"
      assert Config.resolve_model_alias("deepseek-v4.1-flash") == "deepseek-v4.1-flash-1017"
    end

    test "resolves MiniMax upstream model ids" do
      assert Config.resolve_model_alias("minimax-m4") == "MiniMax-M4"
      assert Config.resolve_model_alias("minimax-m3.1-flash") == "MiniMax-M3.1-Flash"
      assert Config.resolve_model_alias("minimax-m3") == "MiniMax-M3"
    end

    test "returns the model unchanged when no alias exists" do
      assert Config.resolve_model_alias("deepseek-v3") == "deepseek-v3"
    end
  end

  describe "strip_package_headers/2" do
    test "drops x-package headers for embeddings paths" do
      headers = [{"Authorization", "Bearer t"}, {"X-Package", "8848"}, {"X-Package-Id", "1"}]

      assert Config.strip_package_headers(headers, "/openai/v1/embeddings") ==
               [{"Authorization", "Bearer t"}]
    end

    test "matches the package header name case-insensitively" do
      headers = [{"x-package", "8848"}]

      assert Config.strip_package_headers(headers, "/openai/v1/embeddings") == []
    end

    test "leaves non-embeddings requests untouched" do
      headers = [{"Authorization", "Bearer t"}, {"X-Package", "8848"}]

      assert Config.strip_package_headers(headers, "/openai/v1/chat/completions") == headers
    end

    test "tolerates a nil path" do
      headers = [{"X-Package", "8848"}]

      assert Config.strip_package_headers(headers, nil) == headers
    end
  end
end
