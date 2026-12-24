defmodule Exhub.Router.Config do
  @moduledoc """
  Centralized configuration for model routing and API mappings.

  This module provides compile-time and runtime configuration for:
  - Model to provider URL mappings
  - Model to API key mappings
  - Provider-specific settings (proxy usage, headers, etc.)

  Model lists and provider definitions are sourced from `Exhub.LLMModels`
  to ensure a single source of truth.

  ## Architecture

  `Exhub.Router.Config` delegates to `Exhub.LLMModels` for all model-related
  data. It adds provider-specific logic (API key resolution, proxy settings,
  auth headers) on top of the raw model definitions.

  ## Runtime Router Settings

  Custom outbound headers (e.g. model/provider-specific package headers) can
  be configured at runtime in a JSON file without recompiling `config.exs` or
  restarting Exhub. The file is selected by `EXHUB_ROUTER_CONFIG` or defaults
  to `~/.config/exhub/router.json`. See `Exhub.Router.Settings` for the file
  format and `reload_router_settings/0` for explicit cache invalidation.
  `priv/router.json.example` shows the DeepSeek package-header configuration.

  When runtime custom headers apply to a forwarded request, only their header
  names are logged (at `info` level) so proxy forwarding remains observable
  without leaking header values.

  ## Deprecated Models

  Several previously supported models have been removed. See `Exhub.LLMModels`
  module documentation for the full list and migration paths.
  """

  require Logger

  alias Exhub.LLMModels

  @typedoc "Model identifier string"
  @type model :: String.t()

  @typedoc "Provider URL string"
  @type provider_url :: String.t()

  @typedoc "API key string"
  @type api_key :: String.t()

  @typedoc "Proxy configuration"
  @type proxy_config :: String.t() | false

  # Default upstream URL when no specific mapping exists
  @default_upstream LLMModels.default_upstream()

  # Provider base URLs (sourced from LLMModels)
  @provider_urls LLMModels.providers()

  # Anthropic-compatible base for the MiniMax open platform.
  @minimax_anthropic_target "https://api.minimax.cn/anthropic/v1"

  # Model lists (sourced from LLMModels)
  @giteeai_models LLMModels.giteeai_models()
  @minimax_models LLMModels.minimax_models()
  @mimo_models LLMModels.mimo_models()
  @openrouter_models LLMModels.openrouter_models()
  @gptload_target LLMModels.provider_url(:gptload)
  @kiro_models LLMModels.kiro_models()
  @nvidia_models LLMModels.nvidia_models()
  @runinfra_models LLMModels.runinfra_models()
  @orcarouter_models LLMModels.orcarouter_models()
  @bai_models LLMModels.bai_models()
  @amd_models LLMModels.amd_models()

  # Models that require reasoning_content to be present in assistant tool-call
  # messages when thinking is enabled (Moonshot AI / Xiaomi MiMo requirement).
  @kimi_reasoning_models LLMModels.kimi_reasoning_models()

  # Gitee AI model name aliases — maps a canonical model name to the
  # actual upstream API model name when they differ.
  @giteeai_model_aliases %{
    "deepseek-v4-flash" => "deepseek-v4-flash-0731",
    "deepseek-v4-pro" => "deepseek-v4-pro-0813",
    "deepseek-v4.1-flash" => "deepseek-v4.1-flash-1214"
  }

  # MiniMax upstream model ids are capitalised while ExHub's canonical names
  # are lowercase, so the proxy rewrites them before forwarding. See
  # `resolve_model_alias/1`.
  @minimax_model_aliases %{
    "minimax-m4" => "MiniMax-M4",
    "minimax-m3.1-flash" => "MiniMax-M3.1-Flash",
    "minimax-m3" => "MiniMax-M3",
    "minimax-m2.7" => "MiniMax-M2.7"
  }

  # Default provider routing order (highest priority first). This order can be
  # overridden at runtime via the router settings JSON (see
  # `Exhub.Router.Settings.provider_order/0`). Providers not listed in the
  # JSON fall back to this list.
  @default_provider_order [
    :bai,
    :amd,
    :giteeai,
    :kimi,
    :minimaxi,
    :mimo,
    :openrouter,
    :kiro,
    :nvidia,
    :runinfra,
    :orcarouter
  ]

  @doc """
  Returns the target URL for a given model.

  ## Examples

      iex> Exhub.Router.Config.get_model_target("deepseek-v3")
      "https://api.moark.com/v1"

      iex> Exhub.Router.Config.get_model_target("unknown-model")
      "https://api.moark.com/v1"
  """
  @spec get_model_target(model() | nil) :: provider_url()
  def get_model_target(nil), do: @default_upstream

  def get_model_target(model) when is_binary(model) do
    case provider_for_model(model) do
      :gptload -> @gptload_target
      :bai -> @provider_urls.bai
      :amd -> @provider_urls.amd
      :giteeai -> @provider_urls.giteeai
      :kimi -> @provider_urls.kimi
      :minimaxi -> @provider_urls.minimaxi
      :mimo -> @provider_urls.mimo
      :openrouter -> @provider_urls.openrouter
      :kiro -> @provider_urls.kiro
      :nvidia -> @provider_urls.nvidia
      :runinfra -> @provider_urls.runinfra
      :orcarouter -> @provider_urls.orcarouter
      _ -> @default_upstream
    end
  end

  @doc """
  Returns whether `model` is an OpenAI GPT-family model identifier.

  Recognises the GPT prefix (`gpt-5`, `gpt-5-codex`, `gpt-4o`, `gpt-oss-120b`),
  `chatgpt-*`, and the OpenAI o-series (`o1`, `o3`, `o4`, with or without a
  `-<suffix>`). A `Exhub.Router.ModelVariant` suffix and an optional provider
  prefix (`openai/gpt-5`) are normalised away first; matching is
  case-insensitive.

  ## Examples

      iex> Exhub.Router.Config.gpt_model?("gpt-5-codex")
      true

      iex> Exhub.Router.Config.gpt_model?("openai/gpt-4o")
      true

      iex> Exhub.Router.Config.gpt_model?("deepseek-v4-pro")
      false
  """
  @spec gpt_model?(model() | nil) :: boolean()
  def gpt_model?(model) when is_binary(model) do
    bare =
      model
      |> String.split("/")
      |> List.last()
      |> Exhub.Router.ModelVariant.normalize()
      |> String.trim()
      |> String.downcase()

    String.starts_with?(bare, "gpt") or
      String.starts_with?(bare, "chatgpt") or
      Regex.match?(~r/^o[134](-|$)/, bare)
  end

  def gpt_model?(_model), do: false

  @doc """
  Returns the target URL for the OpenAI Responses API (`/v1/responses`).

  GPT-related models (see `gpt_model?/1`) choose between Moark (`:giteeai`)
  and the GPTLoad upstream (`:gptload`) using `provider_order` from the
  runtime router settings (`router.json`), defaulting to Moark first when
  unconfigured. Any other model keeps the regular model-to-provider mapping
  from `get_model_target/1` (which also defaults to Moark).

  ## Examples

      iex> Exhub.Router.Config.get_responses_target("gpt-5-codex")
      "https://api.moark.com/v1"

      iex> Exhub.Router.Config.get_responses_target("deepseek-v4-pro")
      "https://api.moark.com/v1"
  """
  @spec get_responses_target(model() | nil) :: provider_url()
  def get_responses_target(nil), do: @default_upstream

  def get_responses_target(model) when is_binary(model) do
    cond do
      not gpt_model?(model) -> get_model_target(model)
      responses_provider_for_model(model) == :gptload -> @gptload_target
      true -> @default_upstream
    end
  end

  @doc """
  Returns the provider atom serving `model` on `/v1/responses` (`:giteeai`
  for Moark or `:gptload`), honoring `provider_order` in `router.json`.
  """
  @spec responses_provider_for_model(model() | nil) :: atom()
  def responses_provider_for_model(model) when is_binary(model) do
    if gpt_model?(model) do
      configured =
        case Exhub.Router.Settings.provider_order() do
          [] -> []
          order -> Enum.filter(order, &(&1 in [:giteeai, :gptload]))
        end

      configured
      |> Enum.concat([:giteeai, :gptload])
      |> Enum.uniq()
      |> List.first()
    else
      provider_for_model(model || "")
    end
  end

  def responses_provider_for_model(_model), do: :giteeai

  @doc """
  Returns the API key for a `/v1/responses` request to `model`.
  """
  @spec get_responses_api_key(model() | nil) :: api_key()
  def get_responses_api_key(model) do
    if responses_provider_for_model(model) == :gptload do
      get_gptload_api_key()
    else
      get_model_api_key(model)
    end
  end

  @doc """
  Returns the provider serving `GET /v1/models` (`:giteeai` or `:gptload`).
  An explicit `requested` provider ("gptload", "giteeai" or "moark") wins;
  otherwise `provider_order` in `router.json` decides, defaulting to Moark.
  """
  @spec models_provider(String.t() | nil) :: :giteeai | :gptload
  def models_provider(requested \\ nil)
  def models_provider("gptload"), do: :gptload
  def models_provider("giteeai"), do: :giteeai
  def models_provider("moark"), do: :giteeai

  def models_provider(_requested) do
    configured =
      case Exhub.Router.Settings.provider_order() do
        [] -> []
        order -> Enum.filter(order, &(&1 in [:giteeai, :gptload]))
      end

    (configured ++ [:giteeai, :gptload])
    |> Enum.uniq()
    |> List.first()
  end

  @doc """
  Returns whether `/v1/responses` requests for `model` must use the HTTP proxy.
  The GPTLoad upstream always goes through the configured proxy.
  """
  @spec use_proxy_for_responses?(model() | nil) :: boolean()
  def use_proxy_for_responses?(model) do
    responses_provider_for_model(model) == :gptload or
      (is_binary(model) and use_proxy_for_model?(model))
  end

  @doc """
  Returns the API key for a given model.

  ## Examples

      iex> Exhub.Router.Config.get_model_api_key("deepseek-v3")
      # Returns :exhub giteeai_api_key config value

      iex> Exhub.Router.Config.get_model_api_key("unknown-model")
      # Returns :exhub giteeai_api_key config value
  """
  @spec get_model_api_key(model() | nil) :: api_key()
  def get_model_api_key(nil) do
    Application.get_env(:exhub, :giteeai_api_key, "")
  end

  def get_model_api_key(model) when is_binary(model) do
    case provider_for_model(model) do
      :gptload -> get_gptload_api_key()
      :bai -> Application.get_env(:exhub, :bai_api_key, "")
      :amd -> Application.get_env(:exhub, :amd_api_key, "")
      :giteeai -> Application.get_env(:exhub, :giteeai_api_key, "")
      :kimi -> Application.get_env(:exhub, :kimi_api_key, "")
      :minimaxi -> Application.get_env(:exhub, :minimax_api_key, "")
      :mimo -> Application.get_env(:exhub, :mimo_api_key, "")
      :openrouter -> Application.get_env(:exhub, :openrouter_api_key, "")
      :kiro -> Application.get_env(:exhub, :kiro_api_key, "")
      :nvidia -> Application.get_env(:exhub, :nvidia_api_key, "")
      :runinfra -> Application.get_env(:exhub, :runinfra_api_key, "")
      :orcarouter -> Application.get_env(:exhub, :orcarouter_api_key, "")
      _ -> Application.get_env(:exhub, :giteeai_api_key, "")
    end
  end

  @doc """
  Returns whether proxy should be used for a given model.
  Used primarily for Anthropic API routing.

  ## Examples

      iex> Exhub.Router.Config.use_proxy_for_model?("minimax-m2.1")
      false
  """
  @spec use_proxy_for_model?(model()) :: boolean()
  def use_proxy_for_model?(model) when is_binary(model) do
    model = Exhub.Router.ModelVariant.normalize(model)

    provider_for_model(model) in [:openrouter, :nvidia, :runinfra, :orcarouter, :bai] or
      model in ["minimax-m2.1", "minimax-m2-preview"]
  end

  @doc """
  Returns the authorization header for a given model and provider type, merged
  with any custom outbound headers configured in the runtime router settings
  file (see `Exhub.Router.Settings`). Authentication headers are always
  generated by Exhub and cannot be overridden by JSON settings.

  ## Examples

      iex> Exhub.Router.Config.get_auth_headers("deepseek-v3", :openai)
      [{"authorization", "Bearer <giteeai_api_key>"}]

      iex> Exhub.Router.Config.get_auth_headers("minimax-m2.1", :anthropic)
      [{"x-api-key", "<minimax_api_key>"}]
  """
  @spec get_auth_headers(model(), :openai | :anthropic) :: [{String.t(), String.t()}]
  def get_auth_headers(model, :openai) do
    build_openai_headers(model, get_model_api_key(model))
  end

  def get_auth_headers(model, :anthropic) do
    build_anthropic_headers(model, get_model_api_key(model))
  end

  # Builds the Anthropic-style auth headers for an already-resolved token,
  # adding the Gitee AI failover header and merging runtime custom headers.
  defp build_anthropic_headers(model, token) do
    base_headers = [{"x-api-key", token}]

    headers =
      if provider_for_model(model) == :giteeai do
        [{"X-Failover-Enabled", "true"} | base_headers]
      else
        base_headers
      end

    custom_headers = Exhub.Router.Settings.headers(model, :anthropic)
    log_custom_headers(custom_headers, model, :anthropic)
    merge_custom_headers(headers, custom_headers)
  end

  @doc """
  Returns the authorization headers for a Gitee AI/moark upstream request
  using the token pool.

  Resolves the access token via `Exhub.Router.TokenPool` — which picks the
  token-based or request-based pool key from the estimated context token count
  in `body_params` — when a pool is configured for the model. Falls back to
  `get_model_api_key/1` otherwise, preserving existing behavior.

  `provider` selects the header shape: `:openai` produces a `Bearer`
  `authorization` header; `:anthropic` produces an `x-api-key` header. In both
  cases the Gitee AI failover header is added for Gitee AI models.

  ## Examples

      iex> Exhub.Router.Config.get_pooled_auth_headers("deepseek-v3", :openai, %{
      ...>   "messages" => [%{"content" => "Hello"}]
      ...> })
      [{"authorization", "Bearer <pooled_key>"}, {"X-Failover-Enabled", "true"}]
  """
  @spec get_pooled_auth_headers(model(), :openai | :anthropic, map()) :: [
          {String.t(), String.t()}
        ]
  def get_pooled_auth_headers(model, provider, body_params)
      when provider in [:openai, :anthropic] do
    token =
      Exhub.Router.TokenPool.resolve_token(model, body_params, fallback: get_model_api_key(model))

    case provider do
      :openai -> build_openai_headers(model, token)
      :anthropic -> build_anthropic_headers(model, token)
    end
  end

  @doc """
  Returns the API key for the GPTLoad upstream, falling back to
  `:openai_api_key` when `:gptload_api_key` is unset.
  """
  @spec get_gptload_api_key() :: api_key()
  def get_gptload_api_key do
    key = Application.get_env(:exhub, :gptload_api_key)

    if is_binary(key) and key != "" and key != "your token",
      do: key,
      else: Application.get_env(:exhub, :openai_api_key, "")
  end

  defp build_openai_headers(model, token) do
    base_headers = [{"authorization", "Bearer #{token}"}]

    provider = provider_for_model(model)

    headers =
      cond do
        provider == :bai ->
          base_headers

        provider == :runinfra ->
          # RunInfra requires a per-request client request id.
          [{"X-Client-Request-Id", UUID.uuid4()} | base_headers]

        provider == :giteeai ->
          [{"X-Failover-Enabled", "true"} | base_headers]

        true ->
          base_headers
      end

    custom_headers = Exhub.Router.Settings.headers(model, :openai)
    merge_custom_headers(headers, custom_headers)
  end

  # Logs the presence of runtime-configured custom headers so proxy forwarding
  # is observable. Only header names are emitted; values are never logged.
  defp log_custom_headers([], _model, _provider), do: :ok

  defp log_custom_headers(custom_headers, model, provider) do
    names = Enum.map(custom_headers, fn {name, _} -> name end)

    Logger.info(
      "[Router] Applying #{length(custom_headers)} custom header(s) for #{provider} model " <>
        "#{inspect(model)} on proxy forwarding: #{Enum.join(names, ", ")}"
    )
  end

  # Removes package-style runtime headers (e.g. `X-Package`, `X-Package-Id`)
  # from a forwarded request when it targets the embeddings endpoint.
  #
  # The Gitee AI / MoArk `/v1/embeddings` route bills through a plain token
  # resource and rejects package identifiers with a "resource package does not
  # support this model / v1/embeddings interface" error, so package headers
  # configured through `Exhub.Router.Settings` must not be attached to
  # embeddings calls. Chat completions keep them unchanged.
  @doc """
  Drops package-style headers from `headers` when `request_path` targets an
  embeddings endpoint; otherwise returns `headers` unchanged.

  A package header is any header whose (case-insensitive) name starts with
  `x-package` (covering both `X-Package` and `X-Package-Id`).

  ## Examples

      iex> Exhub.Router.Config.strip_package_headers(
      ...>   [{"Authorization", "Bearer x"}, {"X-Package", "8848"}],
      ...>   "/openai/v1/embeddings"
      ...> )
      [{"Authorization", "Bearer x"}]

      iex> Exhub.Router.Config.strip_package_headers(
      ...>   [{"X-Package", "8848"}],
      ...>   "/openai/v1/chat/completions"
      ...> )
      [{"X-Package", "8848"}]
  """
  @spec strip_package_headers([{String.t(), String.t()}], String.t() | nil) ::
          [{String.t(), String.t()}]
  def strip_package_headers(headers, request_path) when is_list(headers) do
    if embedding_path?(request_path) do
      Enum.reject(headers, fn {name, _} ->
        String.starts_with?(String.downcase(name), "x-package")
      end)
    else
      headers
    end
  end

  defp embedding_path?(path) when is_binary(path), do: String.ends_with?(path, "/embeddings")
  defp embedding_path?(_path), do: false

  # Merges runtime custom headers over the base authentication headers.
  # Configured values take precedence for the same case-insensitive header
  # name. Credential headers supplied through the JSON settings are filtered
  # out by `Exhub.Router.Settings`, so authorization always stays under
  # Exhub's control.
  defp merge_custom_headers(base_headers, custom_headers) do
    custom_map =
      Enum.reduce(custom_headers, %{}, fn {name, value}, acc ->
        Map.put_new(acc, String.downcase(name), {name, value})
      end)

    replaced =
      Enum.map(base_headers, fn {name, value} ->
        case custom_map[String.downcase(name)] do
          nil -> {name, value}
          {custom_name, custom_value} -> {custom_name, custom_value}
        end
      end)

    base_names = MapSet.new(base_headers, fn {name, _} -> String.downcase(name) end)

    additions =
      Enum.reject(custom_headers, fn {name, _} ->
        MapSet.member?(base_names, String.downcase(name))
      end)

    replaced ++ additions
  end

  @doc """
  Explicitly reloads the runtime router settings from disk.

  JSON settings are normally re-read automatically when the file changes, but
  this forces an immediate cache invalidation for operational tooling and
  tests.
  """
  @spec reload_router_settings() :: :ok
  def reload_router_settings, do: Exhub.Router.Settings.reload()

  @doc """
  Returns the provider atom that should serve `model`, taking the runtime
  router settings `provider_order` into account. Falls back to the
  hardcoded default order when no runtime order is configured.
  """
  @spec provider_for_model(model()) :: atom()
  def provider_for_model(model) when is_binary(model) do
    # Strip a model-name variant suffix (`Exhub.Router.ModelVariant`) so provider
    # membership is decided on the base model, e.g. `qwen3.6-flash--no-think`.
    model = Exhub.Router.ModelVariant.normalize(model)

    order =
      case Exhub.Router.Settings.provider_order() do
        [] -> @default_provider_order
        configured -> configured
      end

    Enum.find(order, :default, fn provider ->
      provider_matches?(provider, model)
    end)
  end

  defp provider_matches?(:gptload, model), do: gpt_model?(model) and model not in @giteeai_models
  defp provider_matches?(:bai, model), do: model in @bai_models

  defp provider_matches?(:amd, model), do: model in @amd_models

  defp provider_matches?(:giteeai, model),
    do: model in @giteeai_models and model not in @minimax_models

  defp provider_matches?(:kimi, model), do: model == "kimi-for-coding"
  defp provider_matches?(:minimaxi, model), do: model in @minimax_models
  defp provider_matches?(:mimo, model), do: model in @mimo_models
  defp provider_matches?(:openrouter, model), do: model in @openrouter_models

  defp provider_matches?(:kiro, model), do: model in @kiro_models
  defp provider_matches?(:nvidia, model), do: model in @nvidia_models
  defp provider_matches?(:runinfra, model), do: model in @runinfra_models
  defp provider_matches?(:orcarouter, model), do: model in @orcarouter_models
  defp provider_matches?(_unknown, _model), do: false

  @doc """
  Returns the target URL for Anthropic API requests.

  ## Examples

      iex> Exhub.Router.Config.get_anthropic_target("minimax-m3.1-flash")
      "https://api.minimax.cn/anthropic/v1"
  """
  @spec get_anthropic_target(model() | nil) :: provider_url()
  def get_anthropic_target(nil), do: @default_upstream

  def get_anthropic_target(model) when is_binary(model) do
    case model do
      # All MiniMax models — including the legacy lowercase ids still served
      # by Gitee AI on the OpenAI-compatible route — share the MiniMax
      # Anthropic-compatible endpoint.
      m when m in @minimax_models or m in ["minimax-m2.1", "minimax-m2-preview"] ->
        @minimax_anthropic_target

      _ ->
        @default_upstream
    end
  end

  @doc """
  Returns the target URL for BailianCloud (Aliyun MaaS) API requests.
  """
  @spec get_bailiancloud_target() :: provider_url()
  def get_bailiancloud_target do
    Application.get_env(
      :exhub,
      :bailiancloud_endpoint,
      "https://token-plan.cn-beijing.maas.aliyuncs.com/compatible-mode/v1"
    )
  end

  @doc """
  Returns the default upstream URL.
  """
  @spec default_upstream() :: provider_url()
  def default_upstream, do: @default_upstream

  @doc """
  Returns all configured provider base URLs.
  """
  @spec provider_urls() :: %{atom() => provider_url()}
  def provider_urls, do: @provider_urls

  @doc """
  Resolves a model name to its upstream API alias, if one exists.

  For Gitee AI models whose upstream endpoint uses a different model
  identifier than the canonical name used internally.

  ## Examples

      iex> Exhub.Router.Config.resolve_model_alias("deepseek-v4-flash")
      "deepseek-v4-flash-0731"

      iex> Exhub.Router.Config.resolve_model_alias("deepseek-v4.1-flash")
      "deepseek-v4.1-flash-1214"

      iex> Exhub.Router.Config.resolve_model_alias("deepseek-v3")
      "deepseek-v3"

      iex> Exhub.Router.Config.resolve_model_alias("minimax-m4")
      "MiniMax-M4"

      iex> Exhub.Router.Config.resolve_model_alias("minimax-m3.1-flash")
      "MiniMax-M3.1-Flash"
  """
  @spec resolve_model_alias(model()) :: model()
  def resolve_model_alias(model) when is_binary(model) do
    Map.get(@giteeai_model_aliases, model) ||
      Map.get(@minimax_model_aliases, model) ||
      model
  end

  @doc """
  Returns the proxy configuration from application environment.
  """
  @spec get_proxy() :: String.t()
  def get_proxy do
    Application.get_env(:exhub, :proxy, "")
  end

  @doc """
  Returns the default timeout for connections.
  """
  @spec get_timeout() :: pos_integer()
  def get_timeout do
    Application.get_env(:exhub, :default_timeout, 1_800_000)
  end

  @doc """
  Transforms request body for model-specific requirements.
  For kimi-k2.5/kimi-k2.6/mimo-v2.5-pro/mimo-v2.5, injects a placeholder `reasoning_content`
  into assistant messages that have tool_calls but are missing the field.
  This prevents the Moonshot API error:
  "thinking is enabled but reasoning_content is missing in assistant tool call message"

  ## Examples

      iex> Exhub.Router.Config.transform_request_body(%{"messages" => [%{"role" => "assistant", "tool_calls" => [%{}]}]}, "kimi-k2.5")
      %{"messages" => [%{"role" => "assistant", "tool_calls" => [%{}], "reasoning_content" => "."}]}

      iex> Exhub.Router.Config.transform_request_body(%{"messages" => [%{"role" => "assistant", "tool_calls" => [%{}]}]}, "kimi-k2.6")
      %{"messages" => [%{"role" => "assistant", "tool_calls" => [%{}], "reasoning_content" => "."}]}

      iex> Exhub.Router.Config.transform_request_body(%{"model" => "test"}, "deepseek-v3")
      %{"model" => "test"}
  """
  @spec transform_request_body(map(), model()) :: map()
  def transform_request_body(body, model) when is_map(body) and is_binary(model) do
    if model in @kimi_reasoning_models do
      transform_kimi_reasoning_body(body)
    else
      body
    end
  end

  @doc """
  Reload all API keys from SecretVault at runtime.

  Re-reads secrets from the configured SecretVault and updates the
  application environment. This allows key rotation without restarting
  the Exhub application.

  ## Returns
  - `:ok` on success
  - `{:error, reason}` if SecretVault is not available

  ## Examples

      iex> Exhub.Router.Config.reload_from_scr()
      :ok
  """
  @spec reload_from_scr() :: :ok | {:error, term()}
  def reload_from_scr do
    case SecretVault.Config.fetch_from_current_env(:exhub) do
      {:ok, vault_config} ->
        update_from_vault(vault_config)

        # Refresh the persistent_term copy of every secret (as done at boot by
        # `Exhub.Application.load_secrets/0`), so secrets added after boot —
        # e.g. `cotp_pass` for the blink-search OTP backend — become available
        # without restarting the VM.
        case SecretVault.Storage.to_persistent_term(vault_config) do
          :ok ->
            :ok

          {:error, reason} ->
            Logger.warning(
              "[Router.Config] SecretVault persistent_term refresh failed: #{inspect(reason)}"
            )
        end

        Exhub.Redaction.Vault.refresh()
        Logger.info("[Router.Config] Reloaded API keys from SecretVault")
        :ok

      {:error, reason} ->
        Logger.error("[Router.Config] Failed to access SecretVault: #{inspect(reason)}")
        {:error, reason}
    end
  end

  defp update_from_vault(vault_config) do
    fetch_secret = fn name ->
      case SecretVault.fetch(vault_config, name) do
        {:ok, value} -> String.trim(value)
        _ -> ""
      end
    end

    # Update all API keys in application environment
    Application.put_env(:exhub, :giteeai_api_key, fetch_secret.("gitee_api_key"))
    Application.put_env(:exhub, :giteeai_token_api_key, fetch_secret.("giteeai_token_api_key"))

    Application.put_env(
      :exhub,
      :giteeai_request_api_key,
      fetch_secret.("giteeai_request_api_key")
    )

    Application.put_env(:exhub, :openai_api_key, fetch_secret.("openai_api_key"))
    Application.put_env(:exhub, :gptload_api_key, fetch_secret.("gptload_api_key"))

    Application.put_env(:exhub, :bailiancloud_api_key, fetch_secret.("bailiancloud_api_key"))
    Application.put_env(:exhub, :minimax_api_key, fetch_secret.("minimax_api_key"))
    Application.put_env(:exhub, :mimo_api_key, fetch_secret.("mimo_api_key"))
    Application.put_env(:exhub, :kiro_api_key, fetch_secret.("kiro_api_key"))
    Application.put_env(:exhub, :anthropic_api_key, fetch_secret.("anthropic_api_key"))
    Application.put_env(:exhub, :openrouter_api_key, fetch_secret.("openrouter_api_key"))
    Application.put_env(:exhub, :nvidia_api_key, fetch_secret.("nvidia_api_key"))
    Application.put_env(:exhub, :runinfra_api_key, fetch_secret.("runinfra_api_key"))
    Application.put_env(:exhub, :orcarouter_api_key, fetch_secret.("orcarouter_api_key"))
    Application.put_env(:exhub, :bai_api_key, fetch_secret.("bai_api_key"))
    Application.put_env(:exhub, :amd_api_key, fetch_secret.("amd_api_key"))
  end

  defp transform_kimi_reasoning_body(body) do
    messages = Map.get(body, "messages")

    if is_list(messages) do
      transformed_messages =
        Enum.map(messages, fn msg ->
          if is_map(msg) and
               Map.get(msg, "role") == "assistant" and
               is_list(Map.get(msg, "tool_calls")) and
               length(Map.get(msg, "tool_calls")) > 0 and
               is_nil(Map.get(msg, "reasoning_content")) do
            tool_calls = Map.get(msg, "tool_calls")
            cached = Exhub.Router.ReasoningCache.get_for_tool_calls(tool_calls)
            Map.put(msg, "reasoning_content", cached || ".")
          else
            msg
          end
        end)

      Map.put(body, "messages", transformed_messages)
    else
      body
    end
  end
end
