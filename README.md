# Exhub

Exhub is an Elixir-powered enhancement plugin for Emacs, based on WebSocket communication. It facilitates real-time interaction and communication between Emacs and the Elixir server.

## Features

- **WebSocket Communication**: Establishes a bi-directional connection between Emacs and Elixir using WebSockets.
- **Message Handling**: Enables sending and receiving messages between Emacs and the Elixir server.
- **Erlang/Elixir Backend**: Leverages Elixir and Erlang for robust backend processing.
- **Emacs Integration**: Provides Emacs Lisp functions to interact seamlessly with the Elixir server.
- **Agent Integration**: Allows integration with agents for enhanced functionality.
- **MCP Tools Integration**: Provides integration with MCP Tools for extended functionality.
- **Mac Keep Alive**: Maintains Bluetooth connections on macOS using scheduled health checks.
- **Health Check**: Monitors target URLs with scheduled checks and sends webhook notifications (supports Feishu/Lark and generic webhooks).
- **Habit Management**: MCP-based user habit and environment configuration storage with protected keys and persistent storage.
- **Think/Plan Tools**: MCP-based reasoning scratchpad tools (`think` and `plan`) for LLM chain-of-thought and step planning without side effects.
- **Archery SQL Audit**: MCP-based integration with the Archery SQL audit platform, exposing tools for querying instances, databases, executing read-only SQL, and retrieving query history and resource groups.
- **Time Tools**: MCP-based timezone-aware time utilities for getting current time and converting between timezones.
- **Code Completion**: LLM-powered code completion with dual modes: specialized prompts and various enhancements for chat-based LLMs on code completion tasks, and fill-in-the-middle (FIM) completion for compatible models.
- **Advanced Configuration Management**: Enhanced LLM configuration server with validation, error handling, and type specifications.
- **Browser Automation**: MCP-based Chrome browser automation via `kuri-agent` (CDP), exposing tools for navigation, element interaction, screenshots, security audits, JWT scanning, and IDOR probing. Chrome is auto-managed by `KuriDaemon` — no manual Chrome startup required.
- **Image Generation**: MCP-based AI image generation from text descriptions using Gitee AI, supporting Qwen-Image 2.0, Wan 2.7, GLM-Image, FLUX.2-klein, MiniMax H3-Image, LongCat-Image, and more.
- **Todo Management**: MCP-based multi-tenant todo list management with `set_items`, `get_items`, `update_item_completion` (single item or batch), and `clear_items` tools; backed by an in-memory ETS store with automatic 2-hour TTL expiry.
- **Desktop Commander**: MCP-based local filesystem and process management — read/write/edit/search files, list directories, execute commands, and manage long-running background processes. Supports document extraction: Office files (`.docx`, `.xlsx`, `.pptx`) via local [nanoxml](https://github.com/justrach/nanoxml) CLI, and PDF/images via Gitee AI (Unlimited-OCR-2 / MinerU2.5-Pro). Exposes 17 tools at `/desktop/mcp`, including `read_multiple_files` for parallel file reading.
- **Mac-use (Native macOS Automation)**: MCP-based automation of any native macOS application via the Accessibility API, powered by [axcli](https://github.com/andelf/axcli). Explore accessibility trees, click buttons, type text, press keys, scroll, take occlusion-proof screenshots, and control mouse/keyboard — all background-safe (no focus steal). Exposes 17 tools at `/mac-use/mcp`.
- **Computer Use (macOS)**: Independent macOS computer-use MCP server built in Zig on [otpz](https://github.com/edmondfrank/otpz) ([mcp-computer-use-zig](https://github.com/EdmondFrank/mcp-computer-use-zig)), inspired by nanocua but with no runtime dependency on it. 15 tools: `list_apps`, `get_ui_tree`, `screenshot`, `click`, `type_text`, `press_key`, `scroll`, `move_mouse`, `set_value`, `open_app`, `focus`, `scroll_to`, `get_attribute`, `wait`, `activate`. Trees come with stable refs and frames, screenshots are occlusion-proof JPEGs with a pixel→point mapping (optional on-device Vision OCR), and input runs in the background behind explicit *Allow input* / *Allow whole screen* / *Stop* switches with an activity ring log (the ExHub registration passes `--allow-input --allow-whole-screen`, so input and whole-screen mode are on by default). Trees are compact by default (cap 200 nodes; `compact=false` for indentation) and `screenshot(auto_ocr=true)` appends Vision OCR text to the inline image. Registered as an external stdio hub upstream named `computer-use`, so tools appear as `computer-use__*`. See [docs/modules/computer-use.md](docs/modules/computer-use.md).

- **Document Extraction**: MCP-based document text extraction (PDF, DOCX, images, etc.) via Gitee AI Unlimited-OCR-2, supporting both local files and remote URLs. Returns extracted content in Markdown format at `/doc-extract/mcp`.
- **Smart Decide (System One)**: MCP-based structured decision making via Gitee AI / System One (`APUS-OpenJev-v1-9B`). Evaluates a `state` against typed questions (`noul` yes/no, `choice`, `score`) and returns one answer per question with calibrated probabilities — no free-form text generated. Exposes the `smart_decide` tool at `/smart-decide/mcp`. See [docs/modules/smart-decide.md](docs/modules/smart-decide.md).
- **ACP Agent MCP Server**: MCP-based bridge to ACP (Agent Communication Protocol) agents like Claude Code, Gemini CLI, OpenCode, and Codex. Spawn, manage, and interact with AI coding agents via MCP tools at `/agent/mcp`. Supports session management, prompts, permission handling, and multi-agent pipelines.
- **Vault (Org-mode Password Book)**: Emacs org-mode password vault integrated with Exhub. Encrypts secrets with AES-256-GCM on the backend and stores them as org links (`[[exhub-vault:CIPHERTEXT][description]]`). Supports quick insert (`C-c v i`), decrypt & copy (`C-c v c` / `C-c C-o`), and decrypt & show (`C-c v s`). Reuses the existing `SECRET_VAULT_PASSWORD` — no additional configuration needed.
- **Blink Search**: Elixir-powered incremental multi-backend searcher for Emacs — an OTP port of blink-search replacing the Python/EPC backend. Concurrent searches across 13 backends (files via `fd`, content via `rg`, PDFs via `rga`, buffers, recent files, imenu, elisp symbols, Google suggest, history, key-value store, common directories) with progressive rendering, group navigation, quick-key actions, and search history. Scoped prefixes: `#` current buffer, `!` grep files, `;` grep PDFs, `:` current PDF. See [docs/modules/blink-search.md](docs/modules/blink-search.md).
- **Code Search (Probe)**: Emacs code-search frontend that runs ExHub's `search_files` tool over the WebSocket connection instead of a subprocess — semantic (probe-backed, AST-aware BM25), glob, and content search in per-query+directory result buffers with file collapse, syntax highlighting, and `RET`-to-jump. See [docs/modules/probe.md](docs/modules/probe.md).
- **LSP (Language Server Intelligence)**: MCP server at `/lsp/mcp` on top of the lsp-bridge sessions (shared with Emacs) — `lsp_diagnostics` (re-read from disk, `didSave` so build-on-save servers really type-check), `lsp_ledger` (errors recorded out of band, across projects), `lsp_definition`/`lsp_references`/`lsp_hover`/`lsp_symbols`/`lsp_code_actions`, and `lsp_status`. Tools take a **file path** and resolve that file's own project root, so any project on the machine is in scope rather than a single working directory. See [docs/modules/lsp.md](docs/modules/lsp.md).
- **Brain (Obsidian Vault)**: MCP-based interface to an Obsidian vault as a "second brain". Exposes tools for listing notes and directories (recursive, flat, absolute paths) and searching by content, filename, or tags (including hierarchical tag search) at `/brain/mcp`.
- **MCP Tool Filtering**: All MCP servers support `x-include-tools` and `x-exclude-tools` headers — a server-wide allow/deny list applied to both the `tools/list` response **and** `tools/call` dispatch. Include only specific tools or exclude unwanted ones via comma-separated tool names (bare tool name or `server__tool` form). Because the filter is server-wide, an include list must also name the tool being invoked (e.g. `code_mode`).
- **MCP Hub (Unified Gateway)**: Aggregates multiple upstream MCP servers into a single endpoint with `{server}__{tool}` namespacing. Supports virtual route proxying for direct 1:1 server access. Now includes **TF-IDF tool search** (`retrieve_tools`) for intelligent discovery — results include a compact `params` summary (e.g. `"query: string (required)"`) instead of full schemas — **health monitoring** with auto-reconnect and exponential backoff, and structured logging for all tool calls. Namespaced tool calls (`{server}__{tool}`) are normalized to the bare tool name before dispatch. Features **built-in server integration** — all 14 local MCP servers are auto-registered and accessed directly in-process via `BuiltInRegistry`, bypassing HTTP loopback for zero-latency tool calls. Hub tools are now modular `Anubis.Server.Component` modules (`retrieve_tools`, `call_tools`, `code_mode`), and ETS ownership is centralized in `Hub.Store`. Features **Code Mode** (`code_mode`) — run one Lua 5.3 snippet that calls any visible hub tool as a function (`desktop.read_file({path = "/etc/hosts"})`), fetch/filter/loop and return a distilled answer in a single round trip instead of one LLM call per tool (sandboxed; design ported from AiderDesk's `programmatic_tool_calls`). Snippets fan calls out concurrently with `parallel({…})` / `parallel_all({…})`, and tool failures — including MCP results with `isError = true` — raise Lua errors catchable via `pcall`.
- **Agent Hub (Sagents Integration)**: MCP-based agent orchestration platform powered by `sagents`. Manage multiple LLM-backed agents with middleware, tools, and conversation state. Exposes agents via HTTP REST chat API (`POST /agent-hub/agents/{name}/chat` with SSE streaming) and MCP server (`/agent-hub/mcp`). Each agent can selectively use exhub's MCP tools (desktop, web-tools, brain, etc.). Default agents: coder, researcher, assistant, **genclaw** (image generation agent with perception, search, reasoning, and multi-tool pipelines). See [docs/modules/agent-hub.md](docs/modules/agent-hub.md).
- **GenClaw (Image Generation Agent)**: A specialised `sagents` agent for text-to-image generation. Uses a perception middleware (sub-LLM extracts painter notes) and a completion guard middleware to ensure image production. Tools include `t2i` (text-to-image), `i2i` (image-to-image refinement), `search` (web search for references), `reason` (math/physics/logic derivation), `format_prompt` (multi-reference prompt fusion), `vlm_review` (vision-model self-review with retry), `code_scene_draft` (LLM-generated SVG → headless Chrome PNG for exact object counts/positions, with VLM review loop), and `code_text_draft` (HTML/CSS rendering for verbatim text in images). All image tools use Gitee AI models (Qwen-Image-2512 for generation, kimi-k2.6 for perception). See [priv/genclaw/diagrams.txt](priv/genclaw/diagrams.txt) for architecture diagrams.

## Installation

### Elixir Server

1. **Clone the Repository**:
   ```bash
   git clone https://github.com/edmondfrank/exhub.git
   cd exhub
   ```

2. **Install Dependencies**:
   ```bash
   mix deps.get
   ```

   **Note**: For Mac Keep Alive feature, ensure `blueutil` is installed:
   ```bash
   brew install blueutil
   ```

   **Note**: For Browser Automation (`browser_*` MCP tools), `kuri-agent` must be
   installed and available on your `PATH`. Chrome is now **auto-managed** by
   `KuriDaemon` — no manual Chrome startup required. See
   [docs/modules/browser-use.md](docs/modules/browser-use.md) for full setup
   instructions.

   **Note**: For Mac-use (`mac_*` MCP tools), `axcli` must be installed and the
   terminal app must have Accessibility and Screen Recording permissions:
   ```bash
   cargo install axcli
   ```
   See [docs/modules/mac-use.md](docs/modules/mac-use.md) for full setup instructions.

   **Note**: For Computer Use (`computer-use__*` MCP tools), clone and build the
   Zig binary, grant it Accessibility + Screen Recording in System Settings,
   then register it in `~/.config/exhub/mcp_servers.json` as a stdio upstream
   with `"args": ["--allow-input", "--allow-whole-screen"]` (enables input and
   whole-screen mode by default):
   ```bash
   git clone https://github.com/EdmondFrank/mcp-computer-use-zig
   cd mcp-computer-use-zig && zig build -Doptimize=ReleaseFast
   ```
   See [docs/modules/computer-use.md](docs/modules/computer-use.md) for build,
   permissions, policy switches and the tool reference.


   **Quick setup for browser automation:**
   ```bash
   # 1. Build kuri-agent (requires Zig)
   git clone https://github.com/justrach/kuri && cd kuri
   zig build agent -Doptimize=ReleaseFast
   cp ./zig-out/bin/kuri-agent /usr/local/bin/kuri-agent

   # 2. Verify kuri-agent is on PATH
   which kuri-agent

   # 3. (Optional) Build kuri server for KuriDaemon
   zig build -Doptimize=ReleaseFast
   cp ./zig-out/bin/kuri /usr/local/bin/kuri
   ```

3. **Configuration**:

   Secrets (API keys, cookies, etc.) are managed via **SecretVault** and loaded at runtime from encrypted vault files. No secrets are hardcoded in `config/config.exs`.

   #### SecretVault Setup

   **a. Set the master password:**
   ```bash
   export SECRET_VAULT_PASSWORD="your-secure-master-password"
   ```

   **b. Create secrets** using the provided setup script (recommended):
   ```bash
   chmod +x scripts/setup_secrets.sh
   ./scripts/setup_secrets.sh
   ```

   Or insert secrets individually with `mix scr.insert`:
   ```bash
   mix scr.insert dev gitee_api_key        "your-gitee-ai-api-key"
   mix scr.insert dev giteeai_token_api_key    "your-giteeai-token-pool-key"
   mix scr.insert dev giteeai_request_api_key  "your-giteeai-request-pool-key"
   mix scr.insert dev openai_api_key       "your-openai-api-key"
   mix scr.insert dev gitee_cookie         "your-gitee-cookie-string"
   mix scr.insert dev siliconflow_api_key  "your-siliconflow-key"
   mix scr.insert dev mistral_api_key      "your-mistral-key"
   mix scr.insert dev codestral_api_key    "your-codestral-key"
   mix scr.insert dev anthropic_api_key    "your-anthropic-key"
   mix scr.insert dev groq_api_key         "your-groq-key"
   mix scr.insert dev gemini_api_key       "your-gemini-key"
   mix scr.insert dev cohere_api_key       "your-cohere-key"
   mix scr.insert dev samba_api_key        "your-samba-key"
   mix scr.insert dev mimo_api_key         "your-mimo-key"
   mix scr.insert dev runinfra_api_key     "your-runinfra-key"
   ```

   All LLM configurations and the Gitee Cat cookie are automatically assembled from these secrets at runtime via `config/runtime.exs`. Secrets are encrypted at rest using AES-256-GCM — only the encrypted `.vault_secret` files are committed to Git.

   > 📖 See [docs/SECRETS.md](docs/SECRETS.md) for full documentation on creating, editing, listing, and auditing secrets.
   > 🔄 Migrating from a previous hardcoded config? See [docs/MIGRATION.md](docs/MIGRATION.md).

   #### Customizing API Base URLs

   The default API base URLs for LLM providers are configured in `config/runtime.exs`. If you need to change the API endpoint for a specific provider (e.g., to use a proxy or different region), you can modify `config/runtime.exs`:

   ```elixir
   # Example: Change the API base for a specific model
   "openai/Qwen2.5-72B-Instruct" => %{
     api_base: "https://your-custom-endpoint.com/v1",  # Change this
     api_key: giteeai_api_key,
     model: "openai/Qwen2.5-72B-Instruct"
   }
   ```

   The `api_base` field can be customized per model while still using SecretVault-managed API keys.

   #### Codex / Responses API Proxy

   ExHub proxies the OpenAI Responses API at `POST /v1/responses` to Moark (`https://api.moark.com/v1/responses`) so Codex (and any OpenAI Responses-compatible client) can use Moark through ExHub. All GPT-related models (`gpt-*`, `chatgpt-*`, and the OpenAI `o1`/`o3`/`o4` families) are routed to Moark by this endpoint.

   Point Codex at ExHub in `~/.codex/config.toml`:

   ```toml
   model_provider = "ExHub"
   model = "gpt-5-codex"

   [features]
   api_key_model_discovery = true

   [model_providers.ExHub]
   name = "ExHub"
   wire_api = "responses"
   base_url = "http://127.0.0.1:9069/v1"
   model_catalog_url = "http://127.0.0.1:9069/v1/models"
   experimental_bearer_token = "exhub"
   ```

   `GET /v1/models` (and `/v1/models/*path`, e.g. `/v1/models/capabilities`) is proxied to Moark's model catalog for dynamic model discovery (or to GPTLoad when `"gptload"` precedes `"giteeai"` in `provider_order`, or explicitly with `?provider=gptload`). The client body is forwarded unchanged (no temperature backfill); authentication is supplied by ExHub using the configured Gitee AI / Moark token pool.

   #### Gitee AI Token Pool (optional)

   Gitee AI (moark) bills in two modes — per-token and flat per-request. Exhub can automatically pick the cheaper pool per request based on the estimated context size:

   ```elixir
   # config/config.exs (defaults shown; override in runtime.exs)
   config :exhub,
     giteeai_token_api_key: "",      # token-based billing pool key (small contexts)
     giteeai_request_api_key: "",    # request-based billing pool key (large contexts)
     giteeai_pool_threshold: 20_000  # estimated context tokens at/above this → request-based pool
   ```

   Contexts below the threshold use the token-based key; contexts at or above it use the request-based (flat-fee) key. The pool applies to Gitee AI upstream router requests and LangChain chains, and is disabled when neither pool key is set — falling back to the regular `giteeai_api_key`. See [docs/recent-enhancements.md](docs/recent-enhancements.md) for details.

   #### Runtime Router Headers

   Custom outbound headers (e.g. model/provider-specific package headers) can be configured at runtime in a JSON file without recompiling `config.exs` or restarting Exhub. The file is selected by `EXHUB_ROUTER_CONFIG` or defaults to `~/.config/exhub/router.json`:

   ```json
   {
     "headers": [
       {
         "models": ["deepseek-*"],
         "providers": ["openai"],
         "headers": { "X-package-id": "8848" }
       }
     ]
   }
   ```

   - `models` / `providers` are optional; omitted lists are unrestricted. Model patterns use glob semantics (`*` matches any characters) and matching is case-insensitive.
   - Multiple matching rules are merged case-insensitively, with later rules taking precedence.
   - Authentication headers (`authorization`, `x-api-key`, `proxy-authorization`) are always generated by Exhub and cannot be overridden via JSON.
   - A missing file is treated as empty; malformed JSON or invalid rules are logged and ignored.
   - When custom headers apply to a forwarded request, they are logged (header names only, never values) at `info` level.
   - Changes are picked up automatically (file metadata cache); use `Exhub.Router.Config.reload_router_settings/0` to force reload. See `priv/router.json.example` and `Exhub.Router.Settings`.
   - Optionally, `provider_order` lists provider names in descending priority order. When a model is supported by multiple providers, the first listed provider is used. An empty or absent list falls back to the built-in order. For `/v1/responses`, GPT models are served by `giteeai` (Moark) and `gptload` (`https://gptload.adekang.cc/v1`, always routed through the configured HTTP proxy); put `"gptload"` before `"giteeai"` to prefer GPTLoad.

   #### Other Optional Configuration

   The following optional settings can be placed in `config/config.exs`:

   ```elixir
   # Mac Keep Alive Configuration (optional)
   config :exhub, Exhub.MacKeepAlive,
     device_name: "Your Device Name",  # Must be a paired Bluetooth device
     jobs: [
       {"*/5 * * * *", {Exhub.MacKeepAlive, :run_keep_alive_check, []}}
     ]

   # Health Check Configuration (optional)
   config :exhub, Exhub.HealthCheck,
     targets: [
       [name: "Example API", url: "https://api.example.com/health"],
       [name: "Main Site", url: "https://example.com", expected_status: 200]
     ],
     webhook_url: "https://open.feishu.cn/open-apis/bot/v2/hook/your-webhook-token",
     webhook_provider: :feishu,  # or :default for generic webhooks
     jobs: [
       {"*/5 * * * *", {Exhub.HealthCheck, :run_health_checks, []}}
     ]

   # MCP Habit Server Configuration (optional)
   # The habit server provides an MCP endpoint at /mcp for managing user preferences
   # Habits are stored in ~/.config/exhub/habits.json with metadata tracking
   ```

4. **Build**:
   ```bash
   MIX_ENV=prod mix release
   ```

5. **Run the Server**:
   ```bash
   # detached: survives the shell and the editor that started it
   _build/prod/rel/exhub/bin/exhub daemon    # log: tmp/log/erlang.log.N
   # or foreground, for a throwaway instance (cannot coexist with the daemon)
   _build/prod/rel/exhub/bin/exhub start
   ```

   Stop either one with `_build/prod/rel/exhub/bin/exhub stop`.

### Emacs Setup

1. **Install the Emacs Package**:
   Add the following to your Emacs configuration file (e.g., `~/.emacs.d/init.el`):
   ```elisp
   (add-to-list 'load-path (expand-file-name "site-lisp/exhub" user-emacs-directory))
   (require 'exhub)
   (exhub-start)          ; client only: connect the /exhub WebSocket
   (require 'exhub-keys)
   (exhub-keys-mode 1)    ; C-c e = the ExHub command tree
   ```

   `(exhub-start)` only connects; a backend must already be listening (start it
   as above).  To have Emacs manage it, `~/.emacs.d/lisp/local/my-exhub-process.el`
   adds `my/exhub-ensure-running` — reuse whatever answers on 9069, otherwise
   launch `bin/exhub daemon` — plus `my/exhub-restart`, `my/exhub-stop` and
   `my/exhub-open-log`.  The older `(exhub-start-elixir)` still exists, but it
   runs the release as Emacs's child, so quitting Emacs kills it.

## Keybindings

`exhub-keys.el` groups every ExHub command that has no short key of its own
under one prefix.  `which-key` describes each level, and `C-c e ?` lists the
whole tree.  Existing chords are untouched (`C-x b` blink-search, `C-|`
translate insert, `C-c s *` probe, `C-c g d` Gitee dashboard, `M-q`
agent-shell menu, and the local `C-b …` / `C-c v …` mode maps).

| Key | Group | Highlights |
|-----|-------|------------|
| `C-c e c` | chat | `c` chat, `m` multiline, `t` with MCP tools, `a` code actions, `r` git/review |
| `C-c e t` | translate | `i` insert, `r` replace, `p` posframe, `f` fix grammar, `v` style variants |
| `C-c e f` | inline completion | `c` complete, `TAB` accept, `n`/`p` cycle, `t` toggle automatic suggestions |
| `C-c e l` | LSP | `d` definition, `D` references, `h` hover, `r` rename, `f` format, `T` toggles |
| `C-c e a` | agent | `c` chat, `t` tool call, `i` init tools, `k` kill |
| `C-c e s` | search | `b` blink-search, `s`/`.`/`g`/`f` probe search/at-point/glob/content |
| `C-c e g` | Gitee | `d` dashboard, `e` enterprise, `o` open detail, `r` refresh |
| `C-c e v` | vault | `i` insert secret, `c` decrypt and copy, `s` decrypt and show |
| `C-c e d` | documents | `p` Markdown preview, `w` preview in EWW |
| `C-c e m` | model | `m` switch model, `c` current model, `r` refresh catalog |
| `C-c e M` | MCP servers | `s` start, `x` stop, `X` stop all |
| `C-c e o` | operations | `l` log buffer, `h` hot reload, `k` reload keys, `v` version; `b`/`r`/`s`/`S` restart or release after confirmation |

Change `exhub-keys-prefix` to move the tree (e.g. `"C-c E"`, since `envrc-mode`
owns `C-c e` in buffers under an `.envrc`).  Edit `exhub-keys-tree` and run
`M-x exhub-keys-rebuild` to reshape the bindings.

## Basic

### Sending Messages

Use the `exhub-send` function to send messages to the Elixir server:
```elisp
(exhub-send "your message here")
```

## Documentation

| Module             | Description                                                           | Doc                                                          |
|--------------------|-----------------------------------------------------------------------|--------------------------------------------------------------|
| exhub-tool         | MCP tool server integration (Git, File, K8s, Gitee, GitHub)           | [docs/modules/tool.md](docs/modules/tool.md)                 |
| exhub-chat         | Chat, code generation, translation, and document polishing            | [docs/modules/chat.md](docs/modules/chat.md)                 |
| exhub-agent        | Emacs client for the Agent Hub (Sagents agent profiles)               | [docs/modules/agent.md](docs/modules/agent.md)               |
| exhub-translate    | Symbol and region translation utilities                               | [docs/modules/translate.md](docs/modules/translate.md)       |
| exhub-file         | File operations and posframe Markdown/Mermaid preview                 | [docs/modules/file.md](docs/modules/file.md)                 |
| exhub-gherkin      | Gherkin `.feature` preview rendered as Org                            | [docs/modules/gherkin.md](docs/modules/gherkin.md)           |
| exhub-fim          | LLM-powered fill-in-the-middle code completion                        | [docs/modules/fim.md](docs/modules/fim.md)                   |
| exhub-keep-alive   | macOS Bluetooth connection maintenance                                | [docs/modules/keep-alive.md](docs/modules/keep-alive.md)     |
| exhub-health-check | URL monitoring with webhook notifications                             | [docs/modules/health-check.md](docs/modules/health-check.md) |
| exhub-habit        | MCP-based habit/environment config storage                            | [docs/modules/habit.md](docs/modules/habit.md)               |
| exhub-web-tools    | MCP web search and URL fetch tools                                    | [docs/modules/web-tools.md](docs/modules/web-tools.md)       |
| exhub-think        | MCP reasoning scratchpad (think & plan tools)                         | [docs/modules/think.md](docs/modules/think.md)               |
| exhub-archery      | MCP Archery SQL audit platform integration                            | [docs/modules/archery.md](docs/modules/archery.md)           |
| exhub-time         | MCP time utilities (timezone conversion, current time)                | [docs/modules/time.md](docs/modules/time.md)                 |
| exhub-browser-use  | MCP Chrome browser automation via kuri-agent (CDP)                    | [docs/modules/browser-use.md](docs/modules/browser-use.md)   |
| exhub-image-gen    | MCP AI image generation via Gitee AI (5 models)                       | [docs/modules/image-gen.md](docs/modules/image-gen.md)       |
| exhub-todo         | MCP multi-tenant todo list management with TTL expiry                 | [docs/modules/todo.md](docs/modules/todo.md)                 |
| exhub-desktop      | MCP desktop commander (filesystem, search, process management)        | [docs/modules/desktop.md](docs/modules/desktop.md)           |
| exhub-mac-use      | MCP macOS native app automation (accessibility via axcli)             | [docs/modules/mac-use.md](docs/modules/mac-use.md)           |
| computer-use (ext.)| MCP macOS computer use via mcp-computer-use (refs, JPEG screenshots)   | [docs/modules/computer-use.md](docs/modules/computer-use.md) |
| exhub-doc-extract  | MCP document text extraction (PDF, DOCX, images) via Gitee AI         | [docs/modules/doc-extract.md](docs/modules/doc-extract.md)   |
| exhub-agent-mcp    | MCP ACP Agent bridge for AI coding agents integration                 | [docs/modules/agent-mcp.md](docs/modules/agent-mcp.md)       |
| exhub-vault        | Org-mode password vault (AES-256-GCM encrypted org links)             | [docs/modules/vault.md](docs/modules/vault.md)               |
| exhub-brain        | MCP Obsidian vault "second brain" (list & search notes)               | [docs/modules/brain.md](docs/modules/brain.md)               |
| exhub-blink-search | Elixir-powered multi-backend incremental searcher (blink-search port) | [docs/modules/blink-search.md](docs/modules/blink-search.md) |
| exhub-probe        | WebSocket code search (semantic/glob/content) for Emacs               | [docs/modules/probe.md](docs/modules/probe.md)               |
| exhub-mcp-hub      | MCP Hub — unified gateway with search, health, auto-reconnect         | [docs/modules/mcp-hub.md](docs/modules/mcp-hub.md)           |
| exhub-agent-hub    | Agent Hub — sagents-based agent orchestration platform                | [docs/modules/agent-hub.md](docs/modules/agent-hub.md)       |

For a full changelog see [docs/recent-enhancements.md](docs/recent-enhancements.md).
For secrets management see [docs/SECRETS.md](docs/SECRETS.md) and [docs/MIGRATION.md](docs/MIGRATION.md).

## Contributing

Feel free to contribute to Exhub by opening issues or pull requests on the [GitHub repository](https://github.com/edmondfrank/exhub).

## License

Exhub is licensed under the [MIT License](LICENSE).
