defmodule Exhub.Router do
  @moduledoc """
  HTTP Router for Exhub API.

  Handles routing for:
  - LLM provider proxy endpoints (OpenAI, Anthropic, Groq, Google, Cohere, Samba)
  - Anthropic-compatible API (/v1/messages)
  - Token counting endpoint
  - MCP habit configuration endpoint
  - Token usage dashboard

  ## Routes

  ### Proxy Endpoints
  - `POST /groq/v1/*path` - Proxies to Groq API
  - `POST /google/v1/*path` - Proxies to Google Generative Language API
  - `POST /cohere/v1/*path` - Proxies to Cohere API
  - `POST /samba/v1/*path` - Proxies to SambaNova API
  - `GET|POST /openai/v1/*path` - Proxies to OpenAI-compatible endpoints with model routing
  - `POST /v1/responses` - OpenAI Responses API proxy to Moark (Codex; GPT-related models)
  - `GET /v1/models` - OpenAI-compatible model list proxy to Moark (`/v1/models`, `/v1/models/*path`)
  - `POST /openai/v1/audio/transcriptions` - OpenAI-compatible transcription (MoArk HTTP + WebSocket-only ASR models, e.g. `TeleASR-MultiDialect`)
  - `POST /anthropic/v1/*path` - Proxies to Anthropic API with model routing
  - `GET|POST /bailiancloud/v1/*path` - Proxies to BailianCloud (Aliyun MaaS) API with Bearer token auth

  ### API Endpoints
  - `GET /llms` - Curated LLM model catalog (default model + model names)
  - `GET /gitee/dashboard` - Gitee Enterprise dashboard payload (concurrent fetch)
  - `GET /gitee/detail` - One Gitee pull request / issue plus its timeline
  - `GET /gitee/diff` - The unified diff of one Gitee pull request, optionally
    filtered to the hunks relevant to a review `purpose`
  - `POST /diff/filter` - Filter an arbitrary unified diff to the hunks relevant
    to a review `purpose` (used by normal Magit diff buffers)
  - `GET /gitee/program` - One Gitee program plus its repositories
  - `POST /v1/messages` - Anthropic-compatible messages endpoint
  - `POST /v1/messages/count_tokens` - Token counting endpoint

  ### Dashboard
  - `GET /dashboard` - HTML dashboard for token usage
  - `GET /dashboard/token_usage` - API for token usage records
  - `GET /dashboard/stats` - API for aggregated statistics
  - `GET /dashboard/data` - API for dashboard data

  ### MCP
  - `POST /mcp` - MCP habit server endpoint
  - `POST /think/mcp` - MCP think/plan server endpoint
  - `POST /time/mcp` - MCP time server endpoint
  - `POST /web-tools/mcp` - MCP web tools server endpoint
  - `POST /archery/mcp` - MCP Archery SQL audit platform endpoint
  - `POST /browser-use/mcp` - MCP browser automation server endpoint
  - `POST /browser-agent/mcp` - MCP Jev-style browser agent (kuri-agent + Smart Decide)
  - `POST /image-gen/mcp` - MCP image generation server endpoint
  - `POST /video-gen/mcp` - MCP video generation server endpoint (MiniMax-H3 via Gitee AI / moark.com)
  - `POST /todo/mcp` - MCP multi-tenant todo list server endpoint
  - `POST /desktop/mcp` - MCP desktop commander server endpoint (filesystem, process, search)
  - `POST /doc-extract/mcp` - MCP document extraction server endpoint (PDF, DOCX, images via Gitee AI)
  - `POST /look/mcp` - MCP image understanding server endpoint (vision models via Gitee AI)
  - `POST /listen/mcp` - MCP audio transcription server endpoint (speech-to-text via Gitee AI / moark.com)
  - `POST /smart-decide/mcp` - MCP System One structured decision server endpoint (Bespoke Nimble / Jev via Gitee AI)
  - `POST /agent/mcp` - MCP agent control server endpoint (ACP bridge for coding agents)
  - `POST /brain/mcp` - MCP brain server endpoint (Obsidian vault as second brain)
  - `POST /lsp/mcp` - MCP language-server endpoint (diagnostics, navigation)
  - `POST /memory/mcp` - MCP memory server endpoint (Beacon-style memory layer on the vault)
  - `POST /emacs/mcp` - MCP Emacs buffer operations server endpoint
  - `POST /toonflow/mcp` - MCP Toonflow server endpoint (AI short-drama pipeline)
  """

  use Plug.Router
  use PlugSocket

  require Logger

  alias Exhub.ProxyPlug
  alias Exhub.Router.Config, as: RouterConfig
  alias Exhub.Router.DashboardView
  alias Exhub.Router.Helpers
  alias Exhub.Router.ToonflowView
  alias Exhub.Converters.Anthropic, as: AnthropicConverter
  alias Exhub.Llm.LlmConfigServer
  alias Exhub.LLMModels
  alias Exhub.Metrics.PerformanceTracker
  alias Exhub.Metrics.PerformanceStats
  alias UUID

  plug(Plug.Parsers,
    parsers: [:urlencoded, {:json, json_decoder: Jason}],
    pass: ["*/*"]
  )

  socket("/exhub", Exhub.SocketHandler,
    websocket: [timeout: RouterConfig.get_timeout(), recv_timeout: RouterConfig.get_timeout()],
    longpoll: false
  )

  # Toonflow canvas live-progress websocket (Phase 5)
  socket("/toonflow/ws", Exhub.Toonflow.SocketHandler,
    websocket: [timeout: 1_800_000, recv_timeout: 1_800_000],
    longpoll: false
  )

  plug(:match)
  plug(:dispatch)

  # ============================================================================
  # System Routes
  # ============================================================================

  post "/system/reload" do
    summary = Exhub.HotReload.reload_and_summarize()

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(%{status: "ok", message: summary}))
  end

  # ============================================================================
  # LLM Model Catalog
  # ============================================================================

  get "/llms" do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(
      200,
      Jason.encode!(%{
        default: LLMModels.default_llm_name(),
        models: LLMModels.all_models()
      })
    )
  end

  # ============================================================================
  # Unified Diff Purpose Filter (exhub-diff-filter.el)
  # ============================================================================

  post "/diff/filter" do
    body = conn.body_params
    diff = body["diff"]
    purpose = body["purpose"]
    model = body["model"]

    cond do
      not is_binary(diff) or String.trim(diff) == "" ->
        json_response(conn, 400, %{error: "`diff` must be a non-empty string"})

      not is_binary(purpose) or String.trim(purpose) == "" ->
        json_response(conn, 400, %{error: "`purpose` must be a non-empty string"})

      true ->
        opts =
          if is_binary(model) and String.trim(model) != "",
            do: [model: String.trim(model)],
            else: []

        case Exhub.DiffFilter.filter(diff, purpose, opts) do
          {:ok, payload} -> json_response(conn, 200, payload)
          other -> json_response(conn, 400, %{error: inspect(other)})
        end
    end
  end

  # ============================================================================
  # Gitee Enterprise Dashboard (exhub-gitee-dashboard.el)
  # ============================================================================

  get "/gitee/dashboard" do
    opts = [
      enterprise_id: Helpers.parse_int(conn.params["enterprise_id"], 1),
      top: Helpers.parse_int(conn.params["top"], 10),
      limit: Helpers.parse_int(conn.params["limit"], 10),
      program_limit: Helpers.parse_int(conn.params["program_limit"], 15),
      project_limit: Helpers.parse_int(conn.params["project_limit"], 15)
    ]

    case Exhub.Gitee.Dashboard.dashboard(opts) do
      {:ok, payload} -> gitee_json(conn, 200, payload)
      {:error, reason} -> gitee_error(conn, reason)
    end
  end

  get "/gitee/detail" do
    kind = conn.params["kind"]
    ref = conn.params["ref"]

    if kind in ["pull", "issue"] and is_binary(ref) and ref != "" do
      opts = [
        enterprise_id: Helpers.parse_int(conn.params["enterprise_id"], 1),
        notes: Helpers.parse_int(conn.params["notes"], 20),
        children: Helpers.parse_int(conn.params["children"], 20)
      ]

      case Exhub.Gitee.Dashboard.detail(kind, ref, conn.params["subject"], opts) do
        {:ok, payload} -> gitee_json(conn, 200, payload)
        {:error, reason} -> gitee_error(conn, reason)
      end
    else
      gitee_json(conn, 400, %{error: "kind must be pull or issue, and ref must be non-empty"})
    end
  end

  get "/gitee/diff" do
    ref = conn.params["ref"]
    subject = conn.params["subject"]

    # Both are interpolated into the Gitee URL path, so only digits.
    if is_binary(ref) and ref =~ ~r/\A\d+\z/ and is_binary(subject) and subject =~ ~r/\A\d+\z/ do
      opts = [
        enterprise_id: Helpers.parse_int(conn.params["enterprise_id"], 1),
        purpose: conn.params["purpose"]
      ]

      case Exhub.Gitee.Dashboard.diff(ref, subject, opts) do
        {:ok, payload} -> gitee_json(conn, 200, payload)
        {:error, reason} -> gitee_error(conn, reason)
      end
    else
      gitee_json(conn, 400, %{error: "ref and subject must be numeric ids"})
    end
  end

  get "/gitee/program" do
    program_id = conn.params["program_id"]

    # The id is interpolated into the Gitee URL path, so only digits.
    if is_binary(program_id) and program_id =~ ~r/\A\d+\z/ do
      opts = [
        enterprise_id: Helpers.parse_int(conn.params["enterprise_id"], 1),
        limit: Helpers.parse_int(conn.params["limit"], 15),
        issue_limit: Helpers.parse_int(conn.params["issue_limit"], 15)
      ]

      case Exhub.Gitee.Dashboard.program(program_id, opts) do
        {:ok, payload} -> gitee_json(conn, 200, payload)
        {:error, reason} -> gitee_error(conn, reason)
      end
    else
      gitee_json(conn, 400, %{error: "program_id must be a numeric id"})
    end
  end

  # ============================================================================
  # Provider Proxy Routes
  # ============================================================================

  # Simple proxy routes - all follow the same pattern
  @proxy_routes [
    {"/groq/v1", "https://api.groq.com/openai/v1"},
    {"/google/v1", "https://generativelanguage.googleapis.com/"},
    {"/cohere/v1", "https://api.cohere.ai/compatibility/v1"},
    {"/samba/v1", "https://api.sambanova.ai/v1"}
  ]

  for {route_path, upstream} <- @proxy_routes do
    provider = route_path |> String.trim_leading("/") |> String.split("/") |> List.first()

    post "#{route_path}/*path" do
      Logger.info("[Proxy] Forwarding request to #{unquote(upstream)}/#{Enum.join(path, "/")}")
      start = System.monotonic_time(:millisecond)

      conn =
        ProxyPlug.forward_upstream(conn, unquote(upstream),
          client_options: [proxy: ProxyPlug.proxy_for_provider(unquote(provider))]
        )

      duration = System.monotonic_time(:millisecond) - start
      Logger.info("[Proxy] Forwarded in #{duration}ms")

      PerformanceTracker.record_llm_proxy(unquote(provider), duration,
        provider: unquote(provider)
      )

      conn
    end
  end

  # ============================================================================
  # OpenAI Proxy Routes (with model-based routing)
  # ============================================================================

  get "/openai/v1/*path" do
    token = Application.get_env(:exhub, :giteeai_api_key, "")

    options = [
      custom_headers: [{"X-Failover-Enabled", "true"}, {"Authorization", "Bearer #{token}"}],
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout()
      ]
    ]

    Logger.info("[OpenAI Proxy] Forwarding request - models")
    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, RouterConfig.default_upstream(), options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[OpenAI Proxy] Forwarded in #{duration}ms")
    PerformanceTracker.record_llm_proxy("openai", duration, provider: "openai")
    conn
  end

  # OpenAI-compatible audio transcription. Dedicated handler (declared before
  # the catch-all `post "/openai/v1/*path"`) because MoArk's real-time ASR
  # models are WebSocket-only and cannot be reached through a plain HTTP proxy.
  # See `Exhub.RealtimeASR.Handler`.
  post "/openai/v1/audio/transcriptions" do
    Exhub.RealtimeASR.Handler.call(conn)
  end

  post "/openai/v1/*path" do
    model = Helpers.extract_model(conn)
    target_url = RouterConfig.get_model_target(model)
    use_proxy = RouterConfig.use_proxy_for_model?(model)
    proxy = if use_proxy, do: RouterConfig.get_proxy(), else: ""

    # Only use Gitee AI token pooling when the model target is Gitee AI.
    # Different upstream providers may expose the same model name, but they
    # should not consume Gitee AI billing tokens.
    custom_headers =
      if String.contains?(target_url, "gitee") or String.contains?(target_url, "moark") do
        RouterConfig.get_pooled_auth_headers(model, :openai, conn.body_params)
      else
        token = RouterConfig.get_model_api_key(model)
        [{"Authorization", "Bearer #{token}"}]
      end
      |> RouterConfig.strip_package_headers(conn.request_path)

    options = [
      custom_headers: custom_headers,
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout(),
        proxy: proxy
      ]
    ]

    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, target_url, options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[OpenAI Proxy] #{inspect(model)} \u2192 #{target_url}: #{duration}ms")
    PerformanceTracker.record_llm_proxy(model || "openai", duration, provider: "openai")
    conn
  end

  # ============================================================================
  # OpenAI Responses API Proxy Route (Codex → Moark)
  # ============================================================================
  #
  # Codex speaks the OpenAI Responses API (`wire_api = "responses"`, base URL
  # `.../v1`, i.e. `POST /v1/responses`). GPT-related models are forwarded to
  # Moark and GPTLoad by `provider_order` in `router.json`; GPTLoad always uses
  # the configured HTTP proxy. The client body is passed through without
  # the legacy temperature backfill.
  post "/v1/responses" do
    model = Helpers.extract_model(conn)
    target_url = RouterConfig.get_responses_target(model)
    use_proxy = RouterConfig.use_proxy_for_responses?(model)
    proxy = if use_proxy, do: RouterConfig.get_proxy(), else: ""

    custom_headers =
      if String.contains?(target_url, "gitee") or String.contains?(target_url, "moark") do
        RouterConfig.get_pooled_auth_headers(model, :openai, conn.body_params)
      else
        token = RouterConfig.get_responses_api_key(model)
        [{"Authorization", "Bearer #{token}"}]
      end

    options = [
      custom_headers: custom_headers,
      path_info: ["responses"],
      default_temperature: false,
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout(),
        proxy: proxy
      ]
    ]

    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, target_url, options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[Responses Proxy] #{inspect(model)} → #{target_url}/responses: #{duration}ms")
    PerformanceTracker.record_llm_proxy(model || "openai", duration, provider: "openai")
    conn
  end

  # ============================================================================
  # OpenAI-compatible Model List Proxy Route (Codex / model discovery → Moark)
  # ============================================================================
  #
  # ChatGPT desktop / Codex `model_catalog_url` (`GET /v1/models`) and the
  # `/v1/models/capabilities` subpath are forwarded to Moark so the client can
  # discover the models available to the configured token.
  get "/v1/models" do
    forward_v1_models(conn, ["models"])
  end

  get "/v1/models/*path" do
    forward_v1_models(conn, ["models" | conn.path_params["path"] || []])
  end

  # ============================================================================
  # BailianCloud Proxy Routes
  # ============================================================================

  get "/bailiancloud/v1/*path" do
    token = Application.get_env(:exhub, :bailiancloud_api_key, "")

    options = [
      custom_headers: [{"Authorization", "Bearer #{token}"}],
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout()
      ]
    ]

    Logger.info("[BailianCloud Proxy] Forwarding request - #{inspect(path)}")
    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, RouterConfig.get_bailiancloud_target(), options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[BailianCloud Proxy] Forwarded in #{duration}ms")
    PerformanceTracker.record_llm_proxy("bailiancloud", duration, provider: "bailiancloud")
    conn
  end

  post "/bailiancloud/v1/*path" do
    token = Application.get_env(:exhub, :bailiancloud_api_key, "")

    options = [
      custom_headers: [{"Authorization", "Bearer #{token}"}],
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout()
      ]
    ]

    Logger.info("[BailianCloud Proxy] Forwarding request - #{inspect(path)}")
    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, RouterConfig.get_bailiancloud_target(), options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[BailianCloud Proxy] Forwarded in #{duration}ms")
    PerformanceTracker.record_llm_proxy("bailiancloud", duration, provider: "bailiancloud")
    conn
  end

  # ============================================================================
  # Anthropic Proxy Route (with model-based routing)
  # ============================================================================

  post "/anthropic/v1/*path" do
    model = Helpers.extract_model(conn)
    target_url = RouterConfig.get_anthropic_target(model)
    use_proxy = RouterConfig.use_proxy_for_model?(model)
    proxy = if use_proxy, do: RouterConfig.get_proxy(), else: ""

    # Only use Gitee AI token pooling when the target upstream is Gitee AI /
    # moark; other Anthropic-compatible upstreams (e.g. MiniMax) keep their own
    # key so they never consume Gitee AI billing tokens.
    custom_headers =
      if String.contains?(target_url, "gitee") or String.contains?(target_url, "moark") do
        RouterConfig.get_pooled_auth_headers(model, :anthropic, conn.body_params)
      else
        token = RouterConfig.get_model_api_key(model)
        [{"x-api-key", token}]
      end

    options = [
      custom_headers: custom_headers,
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout(),
        proxy: proxy
      ]
    ]

    Logger.info(
      "[Anthropic Proxy] Forwarding request - model: #{inspect(model)}, target: #{target_url}, proxy: #{proxy}, use_proxy: #{use_proxy}"
    )

    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, target_url, options)
    duration = System.monotonic_time(:millisecond) - start
    Logger.info("[Anthropic Proxy] Forwarded in #{duration}ms")
    PerformanceTracker.record_llm_proxy(model || "anthropic", duration, provider: "anthropic")
    conn
  end

  # ============================================================================
  # Anthropic-compatible API Endpoint
  # ============================================================================

  post "/v1/messages" do
    # This route calls the provider directly (no `ProxyPlug` hop), so the
    # redaction that happens in `ProxyPlug.encode_body_with_model_transforms/2`
    # has to be applied here as well.
    body = Exhub.Redaction.redact_body(conn.body_params)

    model = Map.get(body, "model", "")
    messages = Map.get(body, "messages", []) || []
    system = Map.get(body, "system")
    stream = Map.get(body, "stream", true)
    tools = Map.get(body, "tools", []) || []
    max_tokens = Map.get(body, "max_tokens")

    Logger.info("Starting streaming response for model: #{model}")

    # Convert to LangChain format
    langchain_request =
      AnthropicConverter.to_langchain(%{
        "model" => model,
        "messages" => messages,
        "system" => system,
        "stream" => stream,
        "tools" => tools,
        "max_tokens" => max_tokens || 4096
      })

    langchain_messages = Map.get(langchain_request, :messages, []) || []
    langchain_tools = Map.get(langchain_request, :tools, []) || []
    langchain_system = Map.get(langchain_request, :system)

    all_messages =
      if langchain_system do
        [langchain_system | langchain_messages]
      else
        langchain_messages
      end

    # Get LLM chain configuration
    {:ok, config} = LlmConfigServer.get_default_llm_config()
    llm_name = config[:model]
    api_key = RouterConfig.get_model_api_key(model)

    chain_options = %{stream: stream}

    chain_options =
      if api_key != "", do: Map.put(chain_options, :api_key, api_key), else: chain_options

    case Exhub.Llm.Chain.create_llm_chain(llm_name, chain_options) do
      llm_chain when is_map(llm_chain) ->
        if stream do
          handle_streaming_request(
            conn,
            llm_chain,
            all_messages,
            langchain_tools,
            model,
            llm_name
          )
        else
          handle_non_streaming_request(
            conn,
            llm_chain,
            all_messages,
            langchain_tools,
            model,
            llm_name
          )
        end
    end
  end

  # ============================================================================
  # Token Count Endpoint
  # ============================================================================

  post "/v1/messages/count_tokens" do
    body = conn.body_params
    messages = Map.get(body, "messages", [])
    tools = Map.get(body, "tools", [])

    total_tokens = estimate_tokens_detailed(messages, tools)

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(%{input_tokens: total_tokens}))
  end

  # ============================================================================
  # MCP Hub Management API
  # ============================================================================

  get "/mcp-hub/servers" do
    Exhub.Controllers.MCPHubController.list_servers(conn)
  end

  post "/mcp-hub/servers" do
    Exhub.Controllers.MCPHubController.add_server(conn)
  end

  get "/mcp-hub/servers/:name" do
    Exhub.Controllers.MCPHubController.get_server(conn, conn.params["name"])
  end

  put "/mcp-hub/servers/:name" do
    Exhub.Controllers.MCPHubController.update_server(conn, conn.params["name"])
  end

  delete "/mcp-hub/servers/:name" do
    Exhub.Controllers.MCPHubController.remove_server(conn, conn.params["name"])
  end

  post "/mcp-hub/servers/:name/toggle" do
    Exhub.Controllers.MCPHubController.toggle_server(conn, conn.params["name"])
  end

  get "/mcp-hub/tools" do
    Exhub.Controllers.MCPHubController.list_tools(conn)
  end

  get "/mcp-hub/tools/search" do
    Exhub.Controllers.MCPHubController.search_tools(conn)
  end

  # ============================================================================
  # MCP Endpoint
  # ============================================================================

  forward("/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.HabitServer, request_timeout: 600_000]
  )

  forward("/web-tools/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.WebToolsServer, request_timeout: 600_000]
  )

  forward("/think/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ThinkServer, request_timeout: 600_000]
  )

  forward("/time/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.TimeServer, request_timeout: 600_000]
  )

  forward("/archery/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ArcheryServer, request_timeout: 600_000]
  )

  forward("/browser-use/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.BrowserUseServer, request_timeout: 600_000]
  )

  forward("/browser-agent/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.BrowserAgentServer, request_timeout: 600_000]
  )

  forward("/image-gen/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ImageGenServer, request_timeout: 600_000]
  )

  forward("/video-gen/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.VideoGenServer, request_timeout: 600_000]
  )

  forward("/todo/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.TodoServer, request_timeout: 600_000]
  )

  forward("/desktop/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.DesktopServer, request_timeout: 600_000]
  )

  forward("/doc-extract/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.DocExtractServer, request_timeout: 600_000]
  )

  forward("/look/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.LookServer, request_timeout: 600_000]
  )

  forward("/webterm/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.WebTermServer, request_timeout: 600_000]
  )

  forward("/clickhouse/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ClickHouseServer, request_timeout: 600_000]
  )

  forward("/listen/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ListenServer, request_timeout: 600_000]
  )

  forward("/speak/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.SpeakServer, request_timeout: 600_000]
  )

  forward("/smart-decide/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.SmartDecideServer, request_timeout: 600_000]
  )

  forward("/agent/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.AgentServer, request_timeout: 300_000]
  )

  # Agent bus — identity, direct messages, rooms. Deliberately scoped: a
  # subagent handed this endpoint cannot control other ACP processes.
  forward("/agent-bus/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.AgentBusServer, request_timeout: 300_000]
  )

  forward("/brain/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.BrainServer, request_timeout: 600_000]
  )

  forward("/memory/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.MemoryServer, request_timeout: 600_000]
  )

  # Language-server intelligence: sessions shared with Emacs' lsp-bridge,
  # addressed by file path rather than by a workspace.
  forward("/lsp/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.LspServer, request_timeout: 600_000]
  )

  forward("/exhub/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ExhubServer, request_timeout: 600_000]
  )

  forward("/emacs/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.EmacsServer, request_timeout: 600_000]
  )

  forward("/toonflow/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.ToonflowServer, request_timeout: 600_000]
  )

  # ============================================================================
  # Toonflow UI — canvas web view + live progress (see docs/modules/toonflow.md)
  # ============================================================================

  get "/toonflow" do
    projects =
      case Exhub.Toonflow.Snapshot.project_list() do
        {:ok, projects} -> projects
        _ -> []
      end

    conn
    |> put_resp_content_type("text/html")
    |> send_resp(200, ToonflowView.render_index(projects))
  end

  get "/toonflow/projects/:name" do
    name = conn.params["name"]

    if Exhub.Toonflow.Workspace.valid_name?(name) do
      conn
      |> put_resp_content_type("text/html")
      |> send_resp(200, ToonflowView.render_project(name))
    else
      conn
      |> put_resp_content_type("application/json")
      |> send_resp(404, Jason.encode!(%{error: "invalid project name"}))
    end
  end

  get "/toonflow/api/projects" do
    case Exhub.Toonflow.Snapshot.project_list() do
      {:ok, projects} -> toonflow_json(conn, 200, %{projects: projects})
      {:error, reason} -> toonflow_json(conn, 500, %{error: toonflow_reason(reason)})
    end
  end

  post "/toonflow/api/projects" do
    if toonflow_writable?(conn) do
      name = conn.body_params["name"]
      description = conn.body_params["description"] || ""

      case Exhub.Toonflow.Store.create_project(name, description: description) do
        {:ok, project} -> toonflow_json(conn, 200, %{project: project})
        {:error, reason} -> toonflow_json(conn, 400, %{error: toonflow_reason(reason)})
      end
    else
      toonflow_forbidden(conn)
    end
  end

  get "/toonflow/api/projects/:name" do
    case Exhub.Toonflow.Snapshot.build(name) do
      {:ok, snapshot} -> toonflow_json(conn, 200, snapshot)
      {:error, reason} -> toonflow_json(conn, 404, %{error: toonflow_reason(reason)})
    end
  end

  post "/toonflow/api/projects/:name/run" do
    if toonflow_writable?(conn) do
      params = conn.body_params
      opts = toonflow_run_opts(params)

      result =
        if params["resume"] == true,
          do: Exhub.Toonflow.Pipeline.resume(name, opts),
          else: Exhub.Toonflow.Pipeline.run(name, opts)

      case result do
        {:ok, report} -> toonflow_json(conn, 200, Map.put(report, "success", true))
        {:error, report} -> toonflow_json(conn, 200, Map.put(report, "success", false))
      end
    else
      toonflow_forbidden(conn)
    end
  end

  # The canvas inspector edits a shot's properties, then re-renders the media the
  # edit invalidated. Both are loopback-only, like the other mutating endpoints.
  post "/toonflow/api/projects/:name/shots/:shot_id" do
    if toonflow_writable?(conn) do
      name = conn.params["name"]
      shot_id = conn.params["shot_id"]

      case Exhub.Toonflow.Storyboard.update_shot(name, shot_id, conn.body_params) do
        {:ok, shot} ->
          view =
            case Exhub.Toonflow.Snapshot.shot_view(name, shot["id"]) do
              {:ok, view} -> view
              _ -> shot
            end

          toonflow_json(conn, 200, %{shot: view})

        {:error, :shot_not_found} ->
          toonflow_json(conn, 404, %{error: "shot not found"})

        {:error, reason} ->
          toonflow_json(conn, 400, %{error: toonflow_reason(reason)})
      end
    else
      toonflow_forbidden(conn)
    end
  end

  # The inspector's one-click AI help. It writes nothing: the rewritten text
  # goes back to the editor, and the user saves when satisfied. Loopback-only
  # like the other mutating endpoints because it spends model tokens.
  post "/toonflow/api/projects/:name/shots/:shot_id/assist" do
    if toonflow_writable?(conn) do
      name = conn.params["name"]
      shot_id = conn.params["shot_id"]
      params = conn.body_params

      opts = [
        field: params["field"],
        action: params["action"],
        text: params["text"],
        instruction: params["instruction"]
      ]

      case Exhub.Toonflow.ShotAssist.assist(name, shot_id, opts) do
        {:ok, result} ->
          toonflow_json(conn, 200, Map.put(result, "success", true))

        {:error, :shot_not_found} ->
          toonflow_json(conn, 404, %{error: "shot not found"})

        {:error, :not_found} ->
          toonflow_json(conn, 404, %{error: "project not found"})

        {:error, {:invalid_field, field}} ->
          toonflow_json(conn, 400, %{error: "unsupported field: #{field}"})

        {:error, {:invalid_action, action}} ->
          toonflow_json(conn, 400, %{error: "unsupported action: #{action}"})

        {:error, :missing_field} ->
          toonflow_json(conn, 400, %{error: "field is required"})

        {:error, :missing_text} ->
          toonflow_json(conn, 400, %{error: "text is required"})

        {:error, {:llm_failed, _reason} = reason} ->
          toonflow_json(conn, 502, %{error: toonflow_reason(reason)})

        {:error, reason} ->
          toonflow_json(conn, 400, %{error: toonflow_reason(reason)})
      end
    else
      toonflow_forbidden(conn)
    end
  end

  post "/toonflow/api/projects/:name/shots/:shot_id/render" do
    if toonflow_writable?(conn) do
      name = conn.params["name"]
      shot_id = conn.params["shot_id"]

      kinds =
        Exhub.Toonflow.Renderer.normalize_kinds(
          conn.body_params["kinds"] || conn.body_params["kind"]
        )

      case Exhub.Toonflow.Renderer.start(name, shot_id, kinds) do
        {:ok, _pid} ->
          toonflow_json(conn, 202, %{started: kinds})

        {:error, :shot_not_found} ->
          toonflow_json(conn, 404, %{error: "shot not found"})

        {:error, :no_kinds} ->
          toonflow_json(conn, 400, %{
            error: "kinds must name any of: " <> Enum.join(Exhub.Toonflow.Renderer.kinds(), ", ")
          })

        {:error, reason} ->
          toonflow_json(conn, 400, %{error: toonflow_reason(reason)})
      end
    else
      toonflow_forbidden(conn)
    end
  end

  get "/toonflow/media/:name/*path" do
    name = conn.params["name"]

    with true <- Exhub.Toonflow.Workspace.valid_name?(name),
         {:ok, file} <-
           Exhub.Toonflow.Snapshot.resolve_media(name, toonflow_join_path(conn.params["path"])) do
      conn
      |> put_resp_header("cache-control", "private, max-age=60")
      |> send_file(200, file)
    else
      _ -> conn |> send_resp(404, "not found")
    end
  end

  # ============================================================================
  # Agent Hub UI Pages
  # ============================================================================

  get "/agent-hub" do
    conn
    |> put_resp_content_type("text/html")
    |> send_resp(200, Exhub.Router.AgentHubView.render())
  end

  # One conversation == one persistent agent thread.
  get "/agent-hub/c/:id" do
    case Exhub.Sagents.Hub.get_conversation(conn.params["id"]) do
      {:ok, conversation} ->
        messages =
          case Exhub.Sagents.Hub.list_messages(conversation.id) do
            {:ok, messages} -> messages
            {:error, _reason} -> []
          end

        conn
        |> put_resp_content_type("text/html")
        |> send_resp(200, Exhub.Router.AgentHubChatView.render(conversation, messages))

      {:error, _reason} ->
        conn
        |> put_resp_content_type("text/html")
        |> send_resp(
          404,
          "<h1>Conversation not found</h1><p><a href=\"/agent-hub\">Back to Agent Hub</a></p>"
        )
    end
  end

  # Legacy single-conversation URL — land on the agent's newest conversation.
  get "/agent-hub/agents/:name/chat" do
    case Exhub.Sagents.Hub.latest_conversation(conn.params["name"]) do
      {:ok, conversation} ->
        conn
        |> put_resp_header("location", "/agent-hub/c/#{conversation.id}")
        |> send_resp(302, "")

      {:error, _reason} ->
        send_resp(conn, 404, "unknown agent")
    end
  end

  # ============================================================================
  # Agent Hub conversation API
  # ============================================================================

  get "/agent-hub/conversations" do
    opts =
      case conn.params["agent"] do
        nil -> []
        agent -> [agent_name: agent]
      end

    case Exhub.Sagents.Hub.list_conversations(opts) do
      {:ok, conversations} -> agent_hub_json(conn, 200, %{conversations: conversations})
      {:error, reason} -> agent_hub_json(conn, 503, %{error: agent_hub_reason(reason)})
    end
  end

  post "/agent-hub/conversations" do
    agent_name = conn.body_params["agent_name"]
    title = conn.body_params["title"]
    title = if is_binary(title) and title != "", do: title, else: nil

    if is_binary(agent_name) and agent_name != "" do
      case Exhub.Sagents.Hub.create_conversation(agent_name, title: title) do
        {:ok, conversation} ->
          agent_hub_json(conn, 201, %{conversation: conversation})

        {:error, :unknown_agent} ->
          agent_hub_json(conn, 400, %{error: "unknown agent profile"})

        {:error, reason} ->
          agent_hub_json(conn, 500, %{error: agent_hub_reason(reason)})
      end
    else
      agent_hub_json(conn, 400, %{error: "agent_name is required"})
    end
  end

  patch "/agent-hub/conversations/:id" do
    case conn.body_params["title"] do
      title when is_binary(title) ->
        case Exhub.Sagents.Hub.rename_conversation(conn.params["id"], title) do
          {:ok, conversation} -> agent_hub_json(conn, 200, %{conversation: conversation})
          {:error, reason} -> agent_hub_json(conn, 404, %{error: agent_hub_reason(reason)})
        end

      _other ->
        agent_hub_json(conn, 400, %{error: "title is required"})
    end
  end

  delete "/agent-hub/conversations/:id" do
    case Exhub.Sagents.Hub.delete_conversation(conn.params["id"]) do
      :ok -> agent_hub_json(conn, 200, %{status: "deleted"})
      {:error, reason} -> agent_hub_json(conn, 500, %{error: agent_hub_reason(reason)})
    end
  end

  get "/agent-hub/c/:id/messages" do
    case Exhub.Sagents.Hub.list_messages(conn.params["id"]) do
      {:ok, messages} -> agent_hub_json(conn, 200, %{messages: messages})
      {:error, reason} -> agent_hub_json(conn, 503, %{error: agent_hub_reason(reason)})
    end
  end

  get "/agent-hub/c/:id/status" do
    agent_hub_json(conn, 200, Exhub.Sagents.Hub.get_status(conn.params["id"]))
  end

  get "/agent-hub/c/:id/interrupt" do
    case Exhub.Sagents.Hub.pending_interrupt(conn.params["id"]) do
      {:ok, interrupt} -> agent_hub_json(conn, 200, %{interrupt: interrupt})
      :none -> agent_hub_json(conn, 200, %{interrupt: nil})
    end
  end

  post "/agent-hub/c/:id/chat" do
    message = conn.body_params["message"]

    if is_nil(message) or message == "" do
      agent_hub_json(conn, 400, %{error: "message is required"})
    else
      agent_hub_stream(conn, conn.params["id"], message)
    end
  end

  # Long-lived SSE feed for the browser (EventSource). Unlike the POST /chat
  # stream, this one stays open across turns so a second tab, an approval
  # resume, or a turn started elsewhere all render live.
  get "/agent-hub/c/:id/events" do
    case Exhub.Sagents.Hub.get_conversation(conn.params["id"]) do
      {:ok, conversation} ->
        agent_hub_events(conn, conversation.id)

      {:error, :not_found} ->
        agent_hub_json(conn, 404, %{error: "conversation not found"})

      {:error, reason} ->
        agent_hub_json(conn, 503, %{error: agent_hub_reason(reason)})
    end
  end

  # Fire-and-forget alternative to POST /chat: progress arrives on /events.
  post "/agent-hub/c/:id/messages" do
    message = conn.body_params["message"]

    if is_nil(message) or message == "" do
      agent_hub_json(conn, 400, %{error: "message is required"})
    else
      case Exhub.Sagents.Hub.send_message(conn.params["id"], message) do
        :ok ->
          agent_hub_json(conn, 202, %{status: "queued"})

        {:error, :not_found} ->
          agent_hub_json(conn, 404, %{error: "conversation not found"})

        {:error, reason} ->
          agent_hub_json(conn, 409, %{error: agent_hub_reason(reason)})
      end
    end
  end

  post "/agent-hub/c/:id/decision" do
    case agent_hub_decisions(conn.body_params) do
      {:ok, decisions} ->
        case Exhub.Sagents.Hub.resume(conn.params["id"], decisions) do
          :ok -> agent_hub_json(conn, 200, %{status: "resumed"})
          {:error, reason} -> agent_hub_json(conn, 400, %{error: agent_hub_reason(reason)})
        end

      {:error, reason} ->
        agent_hub_json(conn, 400, %{error: agent_hub_reason(reason)})
    end
  end

  post "/agent-hub/c/:id/reset" do
    case Exhub.Sagents.Hub.reset_conversation(conn.params["id"]) do
      :ok -> agent_hub_json(conn, 200, %{status: "reset"})
      {:error, reason} -> agent_hub_json(conn, 500, %{error: agent_hub_reason(reason)})
    end
  end

  post "/agent-hub/c/:id/stop" do
    Exhub.Sagents.Hub.stop_conversation(conn.params["id"])
    agent_hub_json(conn, 200, %{status: "stopped"})
  end

  post "/agent-hub/c/:id/start" do
    case Exhub.Sagents.Hub.start_conversation(conn.params["id"]) do
      {:ok, _pid} -> agent_hub_json(conn, 200, %{status: "started"})
      {:error, reason} -> agent_hub_json(conn, 500, %{error: agent_hub_reason(reason)})
    end
  end

  # LLM server — LangChain chat (models, chat, chat_json)
  forward("/llm/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.LlmServer, request_timeout: 600_000]
  )

  # Lua code-mode server — run Lua snippets across all visible MCP tools
  forward("/lua/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.LuaServer, request_timeout: 600_000]
  )

  # MCP Hub - unified endpoint for all upstream MCP servers
  forward("/mcp-hub",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.MCP.Hub.Server, request_timeout: 600_000]
  )

  # Agent Hub MCP server
  forward("/agent-hub/mcp",
    to: Exhub.MCP.LazyPlug,
    init_opts: [server: Exhub.Sagents.AgentHubServer, request_timeout: 300_000]
  )

  # ============================================================================
  # Agent Hub REST API
  # ============================================================================

  get "/agent-hub/agents" do
    agents = Exhub.Sagents.Hub.list_agents()

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(%{agents: agents}))
  end

  post "/agent-hub/agents/:name/chat" do
    message = conn.body_params["message"]

    if is_nil(message) or message == "" do
      conn
      |> put_resp_content_type("application/json")
      |> send_resp(400, Jason.encode!(%{error: "message is required"}))
    else
      conn =
        conn
        |> put_resp_header("content-type", "text/event-stream")
        |> put_resp_header("cache-control", "no-cache")
        |> put_resp_header("connection", "keep-alive")
        |> send_chunked(200)

      case Exhub.Sagents.Hub.chat_stream(name, message) do
        {:ok, stream} ->
          Enum.reduce_while(stream, conn, fn event, conn ->
            case Jason.encode(event) do
              {:ok, json} ->
                case Plug.Conn.chunk(conn, "data: #{json}\n\n") do
                  {:ok, conn} -> {:cont, conn}
                  {:error, :closed} -> {:halt, conn}
                end

              _ ->
                {:cont, conn}
            end
          end)
          |> then(fn conn ->
            {:ok, conn} = Plug.Conn.chunk(conn, "data: [DONE]\n\n")
            conn
          end)

        {:error, reason} ->
          {:ok, conn} =
            Plug.Conn.chunk(
              conn,
              "data: #{Jason.encode!(%{type: "error", error: inspect(reason)})}\n\n"
            )

          conn
      end
    end
  end

  get "/agent-hub/agents/:name/status" do
    status = Exhub.Sagents.Hub.get_status(name)

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(status))
  end

  post "/agent-hub/agents/:name/reset" do
    Exhub.Sagents.Hub.reset(name)

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(%{status: "reset", name: name}))
  end

  post "/agent-hub/agents/:name/start" do
    case Exhub.Sagents.Hub.start_agent(name) do
      {:ok, _pid} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(%{status: "started", name: name}))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{error: inspect(reason), name: name}))
    end
  end

  post "/agent-hub/agents/:name/stop" do
    Exhub.Sagents.Hub.stop_agent(name)

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(%{status: "stopped", name: name}))
  end

  # ============================================================================
  # Dashboard Routes
  # ============================================================================

  get "/dashboard" do
    conn
    |> put_resp_content_type("text/html")
    |> send_resp(200, DashboardView.render())
  end

  get "/dashboard/token_usage" do
    filters =
      %{
        start_date: conn.params["start_date"],
        end_date: conn.params["end_date"],
        model: conn.params["model"],
        provider: conn.params["provider"],
        limit: Helpers.parse_int(conn.params["limit"], 100),
        offset: Helpers.parse_int(conn.params["offset"], 0)
      }
      |> Enum.reject(fn {_k, v} -> is_nil(v) end)
      |> Map.new()

    case Exhub.TokenUsage.TokenUsageStore.get_usage(filters) do
      {:ok, records} ->
        response = %{
          success: true,
          data: records,
          pagination: %{
            limit: filters[:limit] || 100,
            offset: filters[:offset] || 0,
            total: length(records)
          }
        }

        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(response))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/dashboard/stats" do
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]
    group_by = conn.params["group_by"] || "model"

    filters =
      %{}
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)

    group_by_atom =
      case group_by do
        "provider" -> :provider
        "day" -> :day
        _ -> :model
      end

    with {:ok, grouped_stats} <-
           Exhub.TokenUsage.TokenUsageStore.get_stats(group_by_atom, filters),
         {:ok, summary} <- Exhub.TokenUsage.TokenUsageStore.get_summary(filters) do
      response = %{
        success: true,
        data: %{
          summary: summary,
          grouped: grouped_stats,
          group_by: group_by
        }
      }

      conn
      |> put_resp_content_type("application/json")
      |> send_resp(200, Jason.encode!(response))
    else
      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/dashboard/data" do
    days = Helpers.parse_int(conn.params["days"], nil)
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]
    model = conn.params["model"]

    filters =
      %{}
      |> Helpers.maybe_put(:days, days)
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)
      |> Helpers.maybe_put(:model, model)

    case Exhub.TokenUsage.TokenUsageStats.get_dashboard_data(filters) do
      {:ok, data} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(%{success: true, data: data}))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  # ============================================================================
  # Performance Metrics API
  # ============================================================================

  get "/api/v1/metrics/recent" do
    metric_type = parse_metric_type(conn.params["type"])
    limit = Helpers.parse_int(conn.params["limit"], 100)
    model = conn.params["model"]

    filters =
      %{}
      |> Helpers.maybe_put(:entity, model)

    case PerformanceStats.recent_metrics(metric_type, limit, filters) do
      {:ok, records} ->
        response = %{success: true, data: records, count: length(records)}

        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(response))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/api/v1/metrics/stats" do
    group_by = conn.params["group_by"] || "model"
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]
    model = conn.params["model"]

    filters =
      %{}
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)
      |> Helpers.maybe_put(:entity, model)

    group_by_atom =
      case group_by do
        "tool" -> :tool
        "provider" -> :provider
        "day" -> :day
        "type" -> :type
        _ -> :model
      end

    case Exhub.Metrics.PerformanceStore.get_stats(group_by_atom, filters) do
      {:ok, stats} ->
        response = %{success: true, data: stats, group_by: group_by}

        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(response))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/api/v1/metrics/summary" do
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]
    model = conn.params["model"]

    filters =
      %{}
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)
      |> Helpers.maybe_put(:entity, model)

    case PerformanceStats.get_summary(filters) do
      {:ok, summary} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(%{success: true, data: summary}))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/api/v1/metrics/percentiles" do
    metric_type = parse_metric_type(conn.params["type"])
    entity = conn.params["entity"] || conn.params["model"]
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]

    filters =
      %{}
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)

    case PerformanceStats.get_percentiles(metric_type, entity, filters) do
      {:ok, percentiles} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(%{success: true, data: percentiles}))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  get "/api/v1/metrics/dashboard" do
    days = Helpers.parse_int(conn.params["days"], nil)
    start_date = conn.params["start_date"]
    end_date = conn.params["end_date"]
    model = conn.params["model"]

    filters =
      %{}
      |> Helpers.maybe_put(:days, days)
      |> Helpers.maybe_put(:start_date, start_date)
      |> Helpers.maybe_put(:end_date, end_date)
      |> Helpers.maybe_put(:entity, model)

    case PerformanceStats.get_dashboard_data(filters) do
      {:ok, data} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode!(%{success: true, data: data}))

      {:error, reason} ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(500, Jason.encode!(%{success: false, error: inspect(reason)}))
    end
  end

  defp parse_metric_type(nil), do: :all
  defp parse_metric_type("llm_proxy"), do: :llm_proxy
  defp parse_metric_type("mcp_tool_call"), do: :mcp_tool_call
  defp parse_metric_type("hercules_run"), do: :hercules_run
  defp parse_metric_type(_), do: :all

  # ============================================================================
  # Virtual Route Proxy - expose individual upstream MCP servers
  # ============================================================================

  match "/:group/mcp" do
    route = conn.params["group"]

    case Exhub.MCP.Hub.ClientManager.get_exposed_route(route) do
      {:ok, _config} ->
        Exhub.MCP.Hub.ProxyPlug.call(conn, group: route)

      :not_found ->
        conn
        |> put_resp_content_type("application/json")
        |> send_resp(404, Jason.encode!(%{error: "Virtual route not found"}))
    end
  end

  # ============================================================================
  # Catch-all Route
  # ============================================================================

  match _ do
    send_resp(
      conn,
      200,
      "<html><head></head><body>Connect to WS endpoint at \"/exhub\"</body></html>"
    )
  end

  # ============================================================================
  # Private Functions - Toonflow UI helpers
  # ============================================================================

  # Proxies the OpenAI-compatible model discovery endpoints to Moark or
  # GPTLoad, chosen by `provider_order` in `router.json` or `?provider=`.
  defp forward_v1_models(conn, path_info) do
    conn = Plug.Conn.fetch_query_params(conn)
    provider = RouterConfig.models_provider(conn.query_params["provider"])

    {target_url, custom_headers, proxy} =
      case provider do
        :gptload ->
          token = RouterConfig.get_gptload_api_key()

          {RouterConfig.provider_urls()[:gptload], [{"Authorization", "Bearer #{token}"}],
           RouterConfig.get_proxy()}

        _ ->
          token = RouterConfig.get_model_api_key(nil)

          {RouterConfig.default_upstream(),
           [{"Authorization", "Bearer #{token}"}, {"X-Failover-Enabled", "true"}], ""}
      end

    options = [
      custom_headers: custom_headers,
      path_info: path_info,
      client_options: [
        timeout: RouterConfig.get_timeout(),
        recv_timeout: RouterConfig.get_timeout(),
        proxy: proxy
      ]
    ]

    start = System.monotonic_time(:millisecond)
    conn = ProxyPlug.forward_upstream(conn, target_url, options)
    duration = System.monotonic_time(:millisecond) - start
    upstream_path = Enum.join(path_info, "/")

    Logger.info(
      "[Models Proxy] GET /#{upstream_path} (#{provider}) → #{target_url}/#{upstream_path}: #{duration}ms"
    )

    PerformanceTracker.record_llm_proxy("models", duration, provider: "openai")
    conn
  end

  defp json_response(conn, status, payload) do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(status, Jason.encode!(payload))
  end

  defp gitee_json(conn, status, payload) do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(status, Jason.encode!(payload))
  end

  defp gitee_error(conn, reason) do
    status = if reason == :missing_token, do: 503, else: 502
    gitee_json(conn, status, %{error: Exhub.Gitee.Dashboard.error_message(reason)})
  end

  defp toonflow_json(conn, status, payload) do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(status, Jason.encode!(payload))
  end

  defp toonflow_reason({:llm_failed, reason}) when is_binary(reason), do: reason
  defp toonflow_reason(reason) when is_binary(reason), do: reason
  defp toonflow_reason(reason), do: inspect(reason)

  defp toonflow_join_path(path) when is_list(path), do: Enum.join(path, "/")
  defp toonflow_join_path(path) when is_binary(path), do: path
  defp toonflow_join_path(_), do: ""

  defp toonflow_run_opts(params) do
    stages =
      case params["stages"] do
        list when is_list(list) and list != [] -> list
        _ -> nil
      end

    [
      stages: stages,
      path: params["path"],
      text: params["text"],
      title: params["title"],
      from: params["from"],
      continue_on_error: params["continue_on_error"] == true,
      mix_audio: params["mix_audio"] == true,
      subtitles: params["subtitles"]
    ]
    |> Enum.reject(fn {_key, value} -> is_nil(value) end)
  end

  # Mutating Toonflow endpoints are loopback-only by default (`ui.require_local`).
  # `Access` also accepts the host's own interface addresses and any networks a
  # deployment explicitly trusts under `ui.allowed_networks`.
  defp toonflow_forbidden(conn) do
    ip = Exhub.Toonflow.Access.format(conn.remote_ip)

    toonflow_json(conn, 403, %{
      error:
        "forbidden (mutating endpoints are loopback-only): #{ip} is not trusted — " <>
          "add it (or its CIDR) to toonflow.ui.allowed_networks",
      remote_ip: ip
    })
  end

  defp toonflow_writable?(conn) do
    writable? = Exhub.Toonflow.Access.writable?(conn.remote_ip)

    unless writable? do
      Logger.warning(
        "[Toonflow] denied #{conn.method} #{conn.request_path} from #{inspect(conn.remote_ip)}" <>
          " (ui: #{inspect(Exhub.Toonflow.Config.get("ui"))})"
      )
    end

    writable?
  end

  # ============================================================================
  # Private Functions - Request Handlers
  # ============================================================================

  defp handle_streaming_request(conn, llm_chain, messages, tools, model, llm_name) do
    response_id = "msg_#{UUID.uuid4()}"

    Logger.info(
      "Starting streaming response for model: #{model}, llm: #{llm_name}, response_id: #{response_id}"
    )

    # Setup SSE headers
    conn =
      conn
      |> put_resp_header("content-type", "text/event-stream")
      |> put_resp_header("cache-control", "no-cache")
      |> put_resp_header("connection", "keep-alive")
      |> send_chunked(200)

    # Send initial events
    conn = send_message_start(conn, response_id, model, messages)
    conn = send_content_block_start(conn)
    conn = send_ping(conn)

    # Setup callbacks and run chain
    parent = self()

    callbacks = %{
      on_llm_new_delta: fn _chain, deltas ->
        Enum.each(deltas, &send_delta_to_parent(&1, response_id, parent))
      end,
      on_message_processed: fn _chain, message ->
        Logger.info("LLM chain execution completed for #{response_id}")
        send(parent, {:message_complete, response_id, message})
      end,
      on_llm_error: fn _chain, error ->
        Logger.error("on_llm_error: LLM error - #{inspect(error)}")
        send(parent, {:error, response_id, error})
      end
    }

    task =
      Task.async(fn ->
        Exhub.Llm.Chain.run(llm_chain, messages, tools, %{}, callbacks)
      end)

    tracking_ctx = %{
      model: model || llm_name || "unknown",
      provider: "exhub",
      input_tokens: Helpers.estimate_input_tokens(messages, nil, tools)
    }

    stream_response_loop(conn, task, response_id, tracking_ctx, "")
  end

  defp handle_non_streaming_request(conn, llm_chain, messages, tools, model, llm_name) do
    Logger.info("Starting non-streaming response for model: #{model}, llm: #{llm_name}")

    case Exhub.Llm.Chain.execute(llm_chain, messages, tools, %{}) do
      response when is_binary(response) ->
        send_non_streaming_response(conn, response, model, llm_name, messages, tools)

      error ->
        send_error_response(conn, error)
    end
  end

  # ============================================================================
  # Private Functions - Response Building
  # ============================================================================

  defp send_message_start(conn, response_id, model, messages) do
    input_tokens = Helpers.estimate_input_tokens(messages, nil, [])

    message_start = %{
      "type" => "message_start",
      "message" => %{
        "id" => response_id,
        "type" => "message",
        "role" => "assistant",
        "model" => model || "",
        "content" => [],
        "stop_reason" => nil,
        "stop_sequence" => nil,
        "usage" => %{
          "input_tokens" => input_tokens,
          "cache_creation_input_tokens" => 0,
          "cache_read_input_tokens" => 0,
          "output_tokens" => 0
        }
      }
    }

    Helpers.send_sse_event(conn, "message_start", message_start)
  end

  defp send_content_block_start(conn) do
    Helpers.send_sse_event(conn, "content_block_start", %{
      "type" => "content_block_start",
      "index" => 0,
      "content_block" => %{"type" => "text", "text" => ""}
    })
  end

  defp send_ping(conn) do
    Helpers.send_sse_event(conn, "ping", %{"type" => "ping"})
  end

  defp send_non_streaming_response(conn, response, model, llm_name, messages, tools) do
    response_id = "msg_#{UUID.uuid4()}"
    safe_response = if is_binary(response), do: response, else: ""

    content =
      if safe_response != "" do
        [%{"type" => "text", "text" => safe_response}]
      else
        [%{"type" => "text", "text" => ""}]
      end

    input_tokens = Helpers.estimate_input_tokens(messages, nil, tools)
    output_tokens = Helpers.estimate_output_tokens(safe_response)

    Helpers.track_usage(
      model || llm_name || "unknown",
      "exhub",
      input_tokens,
      output_tokens,
      response_id
    )

    anthropic_response = %{
      "id" => response_id,
      "type" => "message",
      "role" => "assistant",
      "model" => model || "",
      "content" => content,
      "stop_reason" => "end_turn",
      "stop_sequence" => nil,
      "usage" => %{
        "input_tokens" => input_tokens,
        "output_tokens" => output_tokens,
        "cache_creation_input_tokens" => 0,
        "cache_read_input_tokens" => 0
      }
    }

    Logger.debug(
      "Non-streaming response - id: #{response_id}, input_tokens: #{input_tokens}, output_tokens: #{output_tokens}"
    )

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(anthropic_response))
  end

  defp send_error_response(conn, error) do
    Logger.error("LLM execution failed: #{inspect(error)}")

    error_message = Helpers.get_error_message(error)

    conn
    |> put_resp_content_type("application/json")
    |> send_resp(
      500,
      Jason.encode!(%{
        "type" => "error",
        "error" => %{
          "type" => "invalid_request_error",
          "message" => error_message
        }
      })
    )
  end

  # ============================================================================
  # Private Functions - Streaming
  # ============================================================================

  defp send_delta_to_parent(delta, response_id, parent) do
    if match?(%LangChain.MessageDelta{}, delta) do
      delta_text = extract_delta_text(delta)

      if is_binary(delta_text) and delta_text != "" do
        send(parent, {
          :stream_chunk,
          response_id,
          %{
            "type" => "content_block_delta",
            "index" => 0,
            "delta" => %{"type" => "text_delta", "text" => delta_text}
          }
        })

        Logger.info("[#{response_id}] #{delta_text}")
      end
    end
  end

  defp extract_delta_text(delta) do
    delta_content_raw = Map.get(delta, :content)

    cond do
      is_nil(delta_content_raw) ->
        nil

      is_binary(delta_content_raw) ->
        delta_content_raw

      is_list(delta_content_raw) ->
        Enum.map_join(delta_content_raw, "", fn part ->
          if is_binary(part), do: part, else: Map.get(part, :content, "") || ""
        end)

      true ->
        to_string(delta_content_raw)
    end
  end

  defp stream_response_loop(conn, task, response_id, tracking_ctx, acc_text) do
    receive do
      {:stream_chunk, ^response_id, event} ->
        {conn, new_acc_text} = handle_stream_chunk(conn, event, acc_text)
        stream_response_loop(conn, task, response_id, tracking_ctx, new_acc_text)

      {:message_complete, ^response_id, _message} ->
        conn = finalize_stream(conn, response_id, tracking_ctx, acc_text)
        Task.await(task)
        conn

      {:error, ^response_id, error} ->
        conn = handle_stream_error(conn, response_id, error)
        Task.await(task)
        conn

      {:DOWN, _ref, :process, _pid, :normal} ->
        conn

      {:DOWN, _ref, :process, _pid, reason} ->
        Logger.error(
          "stream_response_loop: Task DOWN (crashed) for #{response_id} - reason: #{inspect(reason)}"
        )

        conn
        |> send_error_sse("Stream processing failed: #{inspect(reason)}")
        |> send_final_chunk()
    end
  end

  defp handle_stream_chunk(conn, event, acc_text) do
    delta_data = Map.get(event, "delta", {})
    delta_type = Map.get(delta_data, "type", "text_delta")
    text = Map.get(delta_data, "text", "")

    new_acc_text = if delta_type == "text_delta", do: acc_text <> text, else: acc_text

    conn =
      if delta_type == "text_delta" and text not in [nil, ""] do
        Helpers.send_sse_event(conn, "content_block_delta", %{
          "type" => "content_block_delta",
          "index" => 0,
          "delta" => %{"type" => "text_delta", "text" => text}
        })
      else
        conn
      end

    {conn, new_acc_text}
  end

  defp finalize_stream(conn, response_id, tracking_ctx, acc_text) do
    if map_size(tracking_ctx) > 0 do
      output_tokens = Helpers.estimate_output_tokens(acc_text)

      Helpers.track_usage(
        tracking_ctx[:model] || "unknown",
        tracking_ctx[:provider] || "exhub",
        tracking_ctx[:input_tokens] || 0,
        output_tokens,
        response_id
      )
    end

    conn
    |> Helpers.send_sse_event("content_block_stop", %{
      "type" => "content_block_stop",
      "index" => 0
    })
    |> Helpers.send_sse_event("message_delta", %{
      "type" => "message_delta",
      "delta" => %{
        "stop_reason" => "end_turn",
        "stop_sequence" => nil
      },
      "usage" => %{
        "output_tokens" => Helpers.estimate_output_tokens(acc_text)
      }
    })
    |> Helpers.send_sse_event("message_stop", %{"type" => "message_stop"})
    |> send_final_chunk()
  end

  defp handle_stream_error(conn, response_id, error) do
    Logger.error("stream_response_loop: Received error for #{response_id} - #{inspect(error)}")

    conn
    |> send_error_sse(inspect(error))
    |> Helpers.send_sse_event("message_stop", %{"type" => "message_stop"})
    |> send_final_chunk()
  end

  defp send_error_sse(conn, message) do
    Helpers.send_sse_event(conn, "error", %{
      "type" => "error",
      "error" => %{
        "type" => "internal_server_error",
        "message" => message
      }
    })
  end

  defp send_final_chunk(conn) do
    {:ok, conn} = Plug.Conn.chunk(conn, "data: [DONE]\n\n")
    conn
  end

  # ============================================================================
  # Private Functions - Token Estimation
  # ============================================================================

  defp estimate_tokens_detailed(messages, tools) do
    Enum.reduce(messages, 0, fn msg, acc ->
      content = Map.get(msg, "content")
      acc + estimate_content_tokens(content)
    end) + estimate_tool_tokens(tools)
  end

  defp estimate_content_tokens(nil), do: 0

  defp estimate_content_tokens(str) when is_binary(str) do
    div(String.length(str), 4)
  end

  defp estimate_content_tokens(list) when is_list(list) do
    Enum.reduce(list, 0, fn item, acc ->
      acc + estimate_item_tokens(item)
    end)
  end

  defp estimate_content_tokens(other), do: div(String.length(inspect(other)), 4)

  defp estimate_item_tokens(%{"type" => "text", "text" => text}) do
    div(String.length(text), 4)
  end

  defp estimate_item_tokens(%{"type" => "tool_use", "name" => name, "input" => input}) do
    div(String.length(name), 4) + div(String.length(inspect(input)), 4)
  end

  defp estimate_item_tokens(%{
         "type" => "tool_result",
         "tool_use_id" => tool_id,
         "content" => content
       }) do
    div(String.length(tool_id), 4) + div(String.length(inspect(content)), 4)
  end

  defp estimate_item_tokens(other) do
    div(String.length(inspect(other)), 4)
  end

  defp estimate_tool_tokens(tools) when is_list(tools) do
    Enum.reduce(tools, 0, fn tool, acc ->
      acc + div(String.length(Map.get(tool, "name", "")), 4) +
        div(String.length(inspect(Map.get(tool, "input_schema", ""))), 4)
    end)
  end

  defp estimate_tool_tokens(_), do: 0

  # --- Agent Hub helpers ---

  defp agent_hub_json(conn, status, payload) do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(status, Jason.encode!(payload))
  end

  defp agent_hub_events(conn, conversation_id) do
    # Validate before the headers go out: once chunked, the status is fixed.
    case Exhub.Sagents.Hub.event_stream(conversation_id) do
      {:ok, stream} ->
        conn =
          conn
          |> put_resp_header("content-type", "text/event-stream; charset=utf-8")
          |> put_resp_header("cache-control", "no-cache, no-transform")
          # Keep reverse proxies from buffering the stream.
          |> put_resp_header("x-accel-buffering", "no")
          |> put_resp_header("connection", "keep-alive")
          |> send_chunked(200)

        case Plug.Conn.chunk(conn, "retry: 3000\n\n") do
          {:ok, conn} -> agent_hub_pump(stream, conn)
          {:error, _reason} -> conn
        end

      {:error, reason} ->
        agent_hub_json(conn, 503, %{error: agent_hub_reason(reason)})
    end
  end

  defp agent_hub_pump(stream, conn) do
    Enum.reduce_while(stream, conn, fn
      :heartbeat, conn ->
        case Plug.Conn.chunk(conn, ": ping\n\n") do
          {:ok, conn} -> {:cont, conn}
          {:error, _reason} -> {:halt, conn}
        end

      %{event: event, data: data}, conn ->
        case Jason.encode(data) do
          {:ok, json} ->
            case Plug.Conn.chunk(conn, "event: #{event}\ndata: #{json}\n\n") do
              {:ok, conn} -> {:cont, conn}
              {:error, _reason} -> {:halt, conn}
            end

          {:error, _reason} ->
            {:cont, conn}
        end

      _ignored, conn ->
        {:cont, conn}
    end)
  end

  defp agent_hub_stream(conn, conversation_id, message) do
    conn =
      conn
      |> put_resp_header("content-type", "text/event-stream")
      |> put_resp_header("cache-control", "no-cache")
      |> put_resp_header("connection", "keep-alive")
      |> send_chunked(200)

    case Exhub.Sagents.Hub.chat_stream(conversation_id, message) do
      {:ok, stream} ->
        conn =
          Enum.reduce_while(stream, conn, fn event, conn ->
            case Jason.encode(event) do
              {:ok, json} ->
                case Plug.Conn.chunk(conn, "data: #{json}\n\n") do
                  {:ok, conn} -> {:cont, conn}
                  {:error, _reason} -> {:halt, conn}
                end

              {:error, _reason} ->
                {:cont, conn}
            end
          end)

        case Plug.Conn.chunk(conn, "data: [DONE]\n\n") do
          {:ok, conn} -> conn
          {:error, _reason} -> conn
        end

      {:error, reason} ->
        payload = Jason.encode!(%{type: "error", error: agent_hub_reason(reason)})
        _ = Plug.Conn.chunk(conn, "data: #{payload}\n\n")
        conn
    end
  end

  defp agent_hub_decisions(%{"decisions" => decisions}) when is_list(decisions) do
    case Enum.map(decisions, &agent_hub_decision/1) do
      list when list != [] ->
        if Enum.all?(list, &is_map/1),
          do: {:ok, list},
          else: {:error, "unsupported decision type"}

      [] ->
        {:error, "decisions must not be empty"}
    end
  end

  defp agent_hub_decisions(_body), do: {:error, "decisions are required"}

  defp agent_hub_decision(%{"type" => "approve"}), do: %{type: :approve}
  defp agent_hub_decision(%{"type" => "reject"}), do: %{type: :reject}

  defp agent_hub_decision(%{"type" => "edit"} = decision) do
    %{type: :edit, arguments: Map.get(decision, "arguments") || %{}}
  end

  defp agent_hub_decision(%{"type" => "answer"} = decision) do
    %{
      type: :answer,
      selected: Map.get(decision, "selected") || [],
      text: Map.get(decision, "text")
    }
  end

  defp agent_hub_decision(_other), do: :unsupported

  defp agent_hub_reason(reason) when is_binary(reason), do: reason
  defp agent_hub_reason(reason), do: inspect(reason)
end
