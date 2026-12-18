defmodule Exhub.Application do
  # See https://hexdocs.pm/elixir/Application.html
  # for more information on OTP Applications
  @moduledoc false

  use Application

  @impl true
  def start(_type, _args) do
    load_secrets()
    Exhub.HTTP.Pools.setup()

    # See https://hexdocs.pm/elixir/Supervisor.html
    # for other strategies and supported options
    opts = [strategy: :one_for_one, name: Exhub.Supervisor]
    Supervisor.start_link(children(), opts)
  end

  # A guest application embedding ExHub (e.g. the AiderDesk Lite port) must not
  # bind :9069, start the brain/kuri/emacs MCP servers or touch the developer's
  # Toonflow state. `EXHUB_EMBEDDED=1` — or `config :exhub, :embedded, true`,
  # which a host app can set without any environment plumbing — shrinks the tree
  # to the libraries such a host actually links against.
  defp embedded? do
    Application.get_env(:exhub, :embedded, System.get_env("EXHUB_EMBEDDED") in ["1", "true"])
  end

  defp children, do: if(embedded?(), do: embedded_children(), else: full_children())

  # Deliberately minimal: nothing here touches the network or the user's
  # `~/.config/exhub` state. A guest that needs MCP clients links `anubis_mcp`
  # directly (the AiderDesk Lite port spawns its own `Anubis.Client`s from
  # `Exhub.MCP.Hub.ServerConfig`, so `ClientManager` must stay unstarted — it
  # would own `mcp_servers.json`), the LLM proxy joins in P3, and
  # `TokenUsageStore` never does — a host app keeps its own usage database, and
  # a second writer on `token_usage.ndjson` would corrupt the desktop app's.
  defp embedded_children do
    [
      {Registry, keys: :unique, name: Exhub.Registry},
      {Finch, name: Anubis.Finch, pools: %{default: [size: 100]}},
      {Exhub.Llm.LlmConfigServer, name: Exhub.Llm.LlmConfigServer}
    ]
  end

  defp full_children do
    [
      {Registry, keys: :unique, name: Exhub.Registry},
      # Toonflow progress fan-out — duplicate keys so many browser sockets may
      # subscribe to the same project. See Exhub.Toonflow.Progress.
      {Registry, keys: :duplicate, name: Exhub.Toonflow.Progress.Registry},
      # Finch HTTP pool used by the Anubis MCP client transports. anubis_mcp
      # 1.14+ no longer ships an OTP application module (its own app was
      # removed upstream), so the host application must start the named Finch
      # instance it hard-codes (`Anubis.Finch`) — otherwise every upstream
      # HTTP request fails with "unknown registry: Anubis.Finch".
      #
      # Size matters: this pool carries every upstream MCP request, and the hub
      # fans `tools/list` out to ~40 servers at once on each connector init.
      # At the old `size: 15` the surplus queued, connector init blew the
      # client's deadline, and AiderDesk retried — the register/close flap
      # visible in the transport log.
      {Finch, name: Anubis.Finch, pools: %{default: [size: 100]}},
      # Sagents — agent orchestration framework (must start after Registry)
      Sagents.Supervisor,
      # Agent Hub storage — SQLite conversations, transcripts, agent state
      {Exhub.Sagents.Store, name: Exhub.Sagents.Store},
      # Agent Hub — manages sagents agent lifecycle
      {Exhub.Sagents.Hub, name: Exhub.Sagents.Hub},
      # Hercules — AI-powered E2E test runner
      {Exhub.Hercules.Runner, []},
      {Exhub.Router.ReasoningCache, []},
      {Exhub.Llm.LlmConfigServer, name: Exhub.Llm.LlmConfigServer},
      {Exhub.Llm.Mcp.ServerManager, name: Exhub.Llm.Mcp.ServerManager},
      {Exhub.Llm.Mcp.ClientManager, name: Exhub.Llm.Mcp.ClientManager},
      Exhub.MacKeepAlive,
      Exhub.HealthCheck,
      {Exhub.MCP.HabitStore, name: Exhub.MCP.HabitStore},
      # MCP Habit Server — 24h session idle timeout to survive mcpproxy inactivity
      {Exhub.MCP.HabitServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Time Server
      {Exhub.MCP.TimeServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Think Server (scratchpad-backed think/plan tools)
      {Exhub.MCP.ScratchpadStore, name: Exhub.MCP.ScratchpadStore},
      {Exhub.MCP.ThinkServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Web Tools Server
      {Exhub.MCP.WebToolsServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Archery Server (SQL audit platform)
      {Exhub.MCP.ArcheryServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Kuri Daemon — auto-starts the kuri HTTP server (Chrome CDP backend) via Exile
      Exhub.KuriDaemon,
      # MCP Browser Server
      {Exhub.MCP.BrowserUseServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Browser Agent Store — session state for the Jev-style browser loop
      {Exhub.BrowserAgent.Store, name: Exhub.BrowserAgent.Store},
      # MCP Browser Agent Server (kuri-agent observation + Smart Decide policy)
      {Exhub.MCP.BrowserAgentServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Image Generation Server
      {Exhub.MCP.ImageGenServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Video Generation Server (MiniMax-H3 via Gitee AI / moark.com)
      {Exhub.MCP.VideoGenServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Document Extraction Server (PDF, DOCX, images via Gitee AI Unlimited-OCR-2)
      {Exhub.MCP.DocExtractServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Look Server (image understanding via Gitee AI vision models)
      {Exhub.MCP.LookServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP WebTerm Server (drive a browser web terminal via the chrome upstream)
      {Exhub.MCP.WebTermServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP ClickHouse Server (run SQL through a Chrome tab's ClickVisual session)
      {Exhub.MCP.ClickHouseServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Listen Server (audio transcription via Gitee AI / moark.com)
      {Exhub.MCP.ListenServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Speak Server (text-to-speech: TeleTTS realtime / Step-Audio-TTS-3B sync / Qwen3-TTS async)
      {Exhub.MCP.SpeakServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Smart Decide Server (System One structured decisions via Gitee AI / moark.com)
      {Exhub.MCP.SmartDecideServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Todo Server (multi-tenant, 2-hour expiry)
      {Exhub.MCP.TodoStore, name: Exhub.MCP.TodoStore},
      {Exhub.MCP.TodoServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Desktop Server (filesystem, process, search tools)
      {Exhub.MCP.Desktop.ProcessStore, name: Exhub.MCP.Desktop.ProcessStore},
      # Owns the working-dir verdict cache ETS table (must start before the
      # Desktop server, so the table outlives the per-request tool tasks)
      {Exhub.MCP.Desktop.WorkingDir, []},
      # Owns the proxy-env verdict cache ETS table (same reasoning as above)
      {Exhub.MCP.Desktop.ProxyEnv, []},
      # Owns the cost-guard verdict cache ETS table (same reasoning as above)
      {Exhub.MCP.Desktop.CostGuard, []},
      # Owns the secret-guard verdict cache ETS table (same reasoning as above)
      {Exhub.MCP.Desktop.SecretGuard, []},
      # Owns the PII-redaction identity table (must outlive the proxied request
      # that fills it, or placeholder ids drift mid-conversation)
      {Exhub.Redaction.Store, []},
      # Loopback-only preview page (`http://127.0.0.1:9070/`) for the redactor
      {Exhub.Redaction.UiServer, []},
      {Exhub.MCP.DesktopServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Agent Server (ACP agent management)
      {Exhub.MCP.Agent.Store, name: Exhub.MCP.Agent.Store},
      # Agent bus — persistent participant identity + durable message streams
      {Exhub.Agent.Registry, []},
      {Exhub.Agent.Bus, []},
      {Exhub.MCP.AgentBusServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      {Exhub.MCP.AgentServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Brain RAG vector index (SQLite + sqlite-vec)
      Exhub.MCP.Brain.RAG.VectorIndex,
      # Brain Index Refresh — daily incremental rebuild via Quantum scheduler
      Exhub.BrainIndexRefresh,
      # MCP Brain Server (Obsidian vault as second brain)
      {Exhub.MCP.BrainServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Memory Server (Beacon-style memory layer on the Brain vault)
      {Exhub.MCP.MemoryServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Toonflow — native AI short-drama pipeline core: project registry store
      {Exhub.Toonflow.Store, name: Exhub.Toonflow.Store},
      # Toonflow — semantic memory index (SQLite + sqlite-vec), Phase 4
      {Exhub.Toonflow.Memory.Index, name: Exhub.Toonflow.Memory.Index},
      # MCP Toonflow Server (project management; pipeline tools land in later phases)
      {Exhub.MCP.ToonflowServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Exhub Self-Management Server (compile, reload, restart, status)
      {Exhub.MCP.ExhubServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Unified computer-use server (nanocua preferred + axcli fallback)
      {DynamicSupervisor, strategy: :one_for_one, name: Exhub.MCP.ComputerUse.ClientSupervisor},
      {Exhub.MCP.ComputerUse.Nanocua, []},
      {Exhub.MCP.ComputerUseServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Emacs Server (buffer operations via WebSocket)
      {Exhub.MCP.EmacsServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP LLM Server (LangChain chat: models, chat, chat_json)
      {Exhub.MCP.LlmServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Lua code-mode Server — run Lua snippets across all visible MCP tools
      {Exhub.MCP.LuaServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # MCP Tool Execution TaskSupervisor — enables concurrent tool dispatch
      # so that one long-running tool call doesn't block other requests.
      {Task.Supervisor, name: Exhub.MCP.ToolTaskSupervisor},
      # MCP Hub - TaskSupervisor for non-blocking parallel client startup
      {Task.Supervisor, name: Exhub.MCP.Hub.TaskSupervisor},
      # MCP Hub - Store for ETS tables (must start before ClientManager and Hub.Server)
      {Exhub.MCP.Hub.Store, name: Exhub.MCP.Hub.Store},
      # MCP Hub - ClientManager for upstream server management
      {Exhub.MCP.Hub.ClientManager, name: Exhub.MCP.Hub.ClientManager},
      # MCP Hub Server - unified endpoint for all upstream MCP servers
      {Exhub.MCP.Hub.Server,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Token Usage Tracking
      {Exhub.TokenUsage.TokenUsageStore, name: Exhub.TokenUsage.TokenUsageStore},
      # Performance Metrics Tracking
      {Exhub.Metrics.PerformanceStore, name: Exhub.Metrics.PerformanceStore},
      # Blink Search — coordinator for Emacs blink-search-exhub UI
      {Exhub.BlinkSearch.Server, []},
      # LspBridge — Elixir port of lsp-bridge (language-server manager)
      Exhub.LspBridge.Application,
      # MCP LSP Server — workspace-agnostic diagnostics/navigation over the
      # LspBridge sessions (shared with Emacs)
      {Exhub.MCP.LspServer,
       transport: :streamable_http,
       request_timeout: 600_000,
       session_idle_timeout: 86_400_000 * 365},
      # Exhub FIM — async code-completion coordinator for Emacs exhub-fim
      # (also lazily started; supervised child covers future boots)
      {Exhub.Fim.Server, []},
      cowboy_spec()
    ]
  end

  defp load_secrets do
    case SecretVault.Config.fetch_from_current_env(:exhub) do
      {:ok, config} ->
        SecretVault.Storage.to_persistent_term(config)
        Exhub.Redaction.Vault.refresh()

      {:error, reason} ->
        require Logger
        Logger.warning("SecretVault config not loaded: #{inspect(reason)}")
        :ok
    end
  end

  defp cowboy_spec do
    # `idle_timeout` counts *client* silence, and an MCP SSE GET stream is silent
    # by design: the client sends one request and then only reads. At the
    # previous 1_800_000 ms (30 min) Cowboy severed every open stream four times
    # an hour; AiderDesk's MCP SDK reconnected all 18 connectors at once, which
    # is the register/close storm in the transport log (458 handlers / 40
    # sessions for a day's work) — and an in-flight tool call can be answered on
    # an already-closed stream. `reset_idle_timeout_on_send` counts the server's
    # own writes (Anubis keepalive pings every 5 s) as liveness, so a live
    # stream is never reaped, while the 24 h cap still bounds a half-open
    # connection whose peer vanished without a FIN.
    base_opts = [
      port: port(),
      dispatch: dispatch(),
      protocol_options: [idle_timeout: 86_400_000, reset_idle_timeout_on_send: true]
    ]

    options = Keyword.merge(base_opts, Exhub.GracefulRestart.socket_options())

    Plug.Cowboy.child_spec(
      scheme: :http,
      plug: Exhub.Router,
      options: options
    )
  end

  defp dispatch, do: PlugSocket.plug_cowboy_dispatch(Exhub.Router)
  defp port, do: Application.get_env(:exhub, :port, 9069)
end
