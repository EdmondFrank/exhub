# MCP Hub

## Overview

The MCP Hub is a unified gateway that aggregates multiple upstream MCP (Model Context Protocol) servers into a single endpoint. It allows MCP clients to discover and invoke tools from all connected upstream servers through one connection, with automatic tool name namespacing to avoid conflicts.

The Hub also provides **virtual route proxying** — each upstream server can optionally be exposed at its own direct endpoint (e.g., `/probe/mcp`), bypassing the namespace prefix for clients that need a 1:1 mapping.

## Architecture

```text
┌─────────────────────────────────────────────────────────────────────────────┐
│                      MCP Client (Claude Code, Zed, etc.)                    │
└──────────────┬──────────────────────────────────────────────┬───────────────┘
               │ HTTP POST /mcp-hub/mcp                       │ HTTP POST /probe/mcp
               │ (unified — all tools)                        │ (virtual — direct proxy)
               ▼                                              ▼
┌──────────────────────────┐              ┌────────────────────────────────────┐
│  Exhub.MCP.Hub.Server    │              │  Exhub.MCP.Hub.ProxyPlug           │
│  (Anubis.Server)         │              │  (Plug — streamable HTTP proxy)    │
│  component: RetrieveTools│              │  Tool: tool (no prefix)            │
│  component: CallTools    │              └──────────────┬─────────────────────┘
└──────────────┬───────────┘                             │
               │                                         │
               ▼                                         ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│                    Exhub.MCP.Hub.ClientManager (GenServer)                  │
│  ┌──────────────────┐  ┌──────────────────┐  ┌──────────────────────────┐   │
│  │ DynamicSupervisor│  │  Config Store    │  │  Tool Aggregation        │   │
│  │  (Anubis.Client) │  │  (JSON file)     │  │  (namespaced listing)    │   │
│  └──────────────────┘  └──────────────────┘  └──────────────────────────┘   │
└───────────┬──────────────────────────────────────────────┬──────────────────┘
            │                                              │
            ▼                                              ▼
┌──────────────────────────┐              ┌────────────────────────────────────┐
│  BuiltInRegistry         │              │  Exhub.MCP.Hub.Store               │
│  (in-process tools)      │              │  (ETS table owner)                 │
│  14 built-in servers     │              │  :mcp_hub_search_index             │
│  direct function calls   │              │  :mcp_hub_proxy_sessions           │
└──────────────────────────┘              └────────────────────────────────────┘
            │
            ▼
     ┌──────────┐  ┌──────────┐  ┌──────────────┐
     │  probe   │  │  skills  │  │  deepwiki    │  ... (any external MCP server)
     │  (stdio) │  │  (stdio) │  │  (HTTP)      │
     └──────────┘  └──────────┘  └──────────────┘
```

### Components

| Module                               | Role                                                                               |
|--------------------------------------|------------------------------------------------------------------------------------|
| `Exhub.MCP.Hub.ClientManager`        | GenServer that manages upstream connections, tool aggregation, and CRUD operations |
| `Exhub.MCP.Hub.ClientState`          | Struct tracking per-server connection state (pid, status, tools, errors)           |
| `Exhub.MCP.Hub.ServerConfig`         | Configuration struct with transport options, validation, and serialization         |
| `Exhub.MCP.Hub.Server`               | Anubis.Server exposing the unified `{server}__{tool}` namespace                    |
| `Exhub.MCP.Hub.ProxyPlug`            | Plug for virtual route proxying to individual upstream servers                     |
| `Exhub.MCP.Hub.BuiltInRegistry`      | Maps 14 built-in MCP servers to their modules for direct in-process tool calls     |
| `Exhub.MCP.Hub.Store`                | GenServer owning ETS tables for search index and proxy sessions                    |
| `Exhub.MCP.Hub.ToolRelevance`        | Smart Decide (System One) relevance filter applied over TF-IDF candidates          |
| `Exhub.MCP.Tools.Hub.RetrieveTools`  | Anubis.Server.Component: two-stage tool search (TF-IDF + Smart Decide filter)      |
| `Exhub.MCP.Tools.Hub.CallTools`      | Anubis.Server.Component: execute tools on upstream servers via the hub             |
| `Exhub.Controllers.MCPHubController` | REST API controller for management operations                                      |

### Application Supervision

```text
Exhub.Supervisor
  └── Exhub.MCP.Hub.Store              (GenServer — ETS table owner, starts first)
  └── Exhub.MCP.Hub.TaskSupervisor     (Task.Supervisor — async client startup)
  └── Exhub.MCP.Hub.ClientManager      (GenServer — connection lifecycle)
  └── Exhub.MCP.Hub.Server             (Anubis.Server — unified MCP endpoint)
```

---

## Transport Types

The Hub supports all MCP transport types via [Anubis.Client](https://hexdocs.pm/anubis):

| Transport           | Config Key                      | Description                                         |
|---------------------|---------------------------------|-----------------------------------------------------|
| **stdio**           | `"stdio"`                       | Spawns a local process (e.g., `npx`, `uvx`, binary) |
| **SSE**             | `"sse"`                         | Connects to a Server-Sent Events endpoint           |
| **Streamable HTTP** | `"streamable_http"` or `"http"` | Connects via HTTP Streamable transport              |
| **WebSocket**       | `"websocket"`                   | Connects via WebSocket transport                    |

---

## Configuration

### Config File

Servers are configured in `~/.config/exhub/mcp_servers.json` (or the path given by the `EXHUB_MCP_SERVERS_CONFIG` environment variable):

```json
{
  "servers": [
    {
      "name": "probe",
      "transport": "stdio",
      "command": "probe",
      "args": ["mcp"],
      "enabled": true,
      "expose_route": "probe"
    },
    {
      "name": "deepwiki",
      "transport": "streamable_http",
      "url": "https://mcp.deepwiki.com/mcp",
      "enabled": true,
      "expose_route": "deepwiki"
    },
    {
      "name": "remote-mcp",
      "transport": "sse",
      "url": "http://localhost:3001/sse",
      "headers": {"Authorization": "Bearer token"},
      "enabled": false
    }
  ]
}
```

### Secret Templating (`${VAR}`)

Server configs are persisted back to disk on every change, so secrets must not
live in `mcp_servers.json` in plaintext. Any string field may instead reference
an environment variable with `${VAR_NAME}`:

```json
{
  "name": "github",
  "transport": "stdio",
  "command": "npx",
  "args": ["-y", "@modelcontextprotocol/server-github"],
  "env": {"GITHUB_PERSONAL_ACCESS_TOKEN": "${GITHUB_TOKEN}"}
}
```

Placeholders are expanded in `command`, each `args` element, each `env` value,
`url`, and each `headers` value **only when a client is started**
(`ServerConfig.to_anubis_client_opts/1`). The stored config — and therefore the
config file on disk and the `GET /mcp_hub/configs` REST response — keeps the raw
`${VAR_NAME}`, so resolved secrets are never persisted and never logged.

Values resolve in order:

1. the process environment (`System.get_env/1`);
2. the shared [envless](https://github.com/biliboss/envless) vault, when the
   variable is not in the environment. The value is read transiently with
   `envless exec`: the child writes it to a private (0600) temp file that is
   read and immediately unlinked, because current envless versions redact
   stored secret values from the child's stdout/stderr (`[REDACTED:KEY]`). The
   secret never touches argv, the config file, or the ExHub process
   environment (so it is never inherited by `desktop`/stdio children) and is
   never logged. The vault is `$ENVLESS_ROOT` (default `~/GTD`), environment
   `dev` by default.

Tune or disable the vault fallback via application config:

```elixir
config :exhub, Exhub.MCP.Hub.EnvTemplate,
  envless: true,        # false = resolve from the process environment only
  envless_env: "dev",   # envless --env
  envless_root: "/path/to/vault"
```

A `${VAR_NAME}` found in neither the environment nor the vault is left literal
and a warning naming the variable (never its value) is logged, so a
misconfiguration is visible rather than silently sending an empty credential.
See `mcp_servers.json.example`.

### Server Config Fields

| Field          | Type    | Required | Default   | Description                                                     |
|----------------|---------|----------|-----------|-----------------------------------------------------------------|
| `name`         | string  | yes      | —         | Unique server identifier (used in tool namespace)               |
| `transport`    | string  | yes      | `"stdio"` | One of: `stdio`, `sse`, `streamable_http`/`http`, `websocket`   |
| `enabled`      | boolean | no       | `true`    | Whether the server is active                                    |
| `builtin`      | boolean | no       | `false`   | Whether this is a built-in server (auto-registered, protected)  |
| `command`      | string  | yes*     | —         | Executable command (required for `stdio`)                       |
| `args`         | array   | no       | `[]`      | Arguments passed to the command                                 |
| `cwd`          | string  | no       | `null`    | Working directory for the stdio process                        |
| `env`          | object  | no       | `{}`      | Environment variables for the process                           |
| `url`          | string  | yes*     | —         | Remote URL (required for `sse`, `streamable_http`, `websocket`) |
| `headers`      | object  | no       | `{}`      | HTTP headers for remote transports                              |
| `expose_route` | string  | no       | `null`    | Virtual route name for direct proxy access                      |
| `instructions` | string  | no       | `null`    | Guidance published in the MCP `initialize` result (see below)   |

### Server Instructions

MCP clients accept an `instructions` string in the `initialize` result — the
place a server states how its tools are meant to be used. The hub publishes one
composed from every enabled server (`Exhub.MCP.Hub.Instructions`):

```
GET /mcp-hub/mcp   → initialize → instructions: "<preamble>\n\n## chrome\n..."
POST /chrome/mcp   → initialize → instructions: "## chrome\n..."
```

Two sources feed it:

1. a built-in server's `server_instructions/0` callback (read through
   `BuiltInRegistry`, no wire round trip);
2. the `instructions` field of an entry in `mcp_servers.json`.

The second exists because upstream instructions cannot be forwarded: the Anubis
client keeps `serverInfo`/`capabilities` from the upstream handshake but drops
its `instructions`, so a server whose usage discipline is essential — Browser
MCP's "act in batches / re-snapshot after navigating" is the difference between
a working and a flailing browser session — has to be copied into its entry:

```json
{
  "name": "chrome",
  "transport": "stdio",
  "command": "npx",
  "args": ["-y", "@browsermcp/mcp@2.4.0"],
  "env": {"BROWSER_MCP_HOME": "${HOME}/.browsermcp"},
  "expose_route": "chrome",
  "instructions": "Browser MCP drives the user's own signed-in Chrome through the single `browser` tool; one command per line, stopping at the first error. Look with `snapshot -i`, re-snapshot after navigating: refs from an older page fail."
}
```

Guidance is capped at 8 KB in total, ordered by server name, and a failure to
read a server's config degrades to "no instructions" rather than a failed
handshake.

### Validation Rules

- `name` is required and must be unique
- `command` is required when `transport` is `stdio`
- `url` is required when `transport` is `sse`, `streamable_http`, or `websocket`

---

## Built-in Server Integration

The Hub automatically registers all **built-in MCP servers** that run in the same BEAM VM. These servers are managed by `Exhub.MCP.Hub.BuiltInRegistry` and are accessed directly via in-process function calls, bypassing the Anubis.Client → HTTP → Anubis.Server indirection.

### Built-in Servers

| Server Name   | Module                       | Route              | Description                       |
|---------------|------------------------------|--------------------|-----------------------------------|
| `habit`       | `Exhub.MCP.HabitServer`      | `/mcp`             | Habit/environment config storage  |
| `time`        | `Exhub.MCP.TimeServer`       | `/time/mcp`        | Timezone-aware time utilities     |
| `think`       | `Exhub.MCP.ThinkServer`      | `/think/mcp`       | Reasoning scratchpad              |
| `web-tools`   | `Exhub.MCP.WebToolsServer`   | `/web-tools/mcp`   | Web search and URL fetch          |
| `archery`     | `Exhub.MCP.ArcheryServer`    | `/archery/mcp`     | SQL audit platform                |
| `browser-use` | `Exhub.MCP.BrowserUseServer` | `/browser-use/mcp` | Chrome browser automation         |
| `image-gen`   | `Exhub.MCP.ImageGenServer`   | `/image-gen/mcp`   | AI image generation               |
| `doc-extract` | `Exhub.MCP.DocExtractServer` | `/doc-extract/mcp` | Document text extraction          |
| `look`        | `Exhub.MCP.LookServer`       | `/look/mcp`        | Image analysis via vision models  |
| `speak`       | `Exhub.MCP.SpeakServer`      | `/speak/mcp`       | Text-to-speech (TeleTTS realtime / Step-Audio-TTS-3B sync / Qwen3-TTS async) |
| `todo`        | `Exhub.MCP.TodoServer`       | `/todo/mcp`        | Multi-tenant todo list management |
| `desktop`     | `Exhub.MCP.DesktopServer`    | `/desktop/mcp`     | Filesystem and process management |
| `agent`       | `Exhub.MCP.AgentServer`      | `/agent/mcp`       | ACP agent bridge                  |
| `brain`       | `Exhub.MCP.BrainServer`      | `/brain/mcp`       | Obsidian vault interface          |
| `exhub`       | `Exhub.MCP.ExhubServer`      | `/exhub/mcp`       | Exhub management tools            |

### How Built-in Servers Work

1. **Auto-registration**: On startup, `ClientManager` merges built-in configs (from `builtin_server_configs/0`) with external configs from `~/.config/exhub/mcp_servers.json` (or `$EXHUB_MCP_SERVERS_CONFIG`). External configs take precedence if names collide.

2. **Zero-latency execution**: Built-in servers start with status `:connected` immediately — no HTTP handshake or tool discovery is needed. Tool calls are routed directly to the server module via `BuiltInRegistry.call_tool/3`, executed in a supervised `Task` so a slow tool cannot stall the hub — see [Tool-Call Dispatch](#tool-call-dispatch-non-blocking).

3. **Tool aggregation**: Built-in server tools are included in both `list_all_tools` and `search_tools` responses, merged with upstream tools.

4. **Protection**: Built-in servers cannot be removed (`DELETE`) or toggled (`POST /toggle`) via the REST API. These operations return `{:error, :cannot_remove_builtin}` or `{:error, :cannot_toggle_builtin}`.

5. **Config persistence**: Built-in servers are excluded from the config file persistence — they are always regenerated from the registry at startup.

---

## Endpoints

### Unified MCP Endpoint

**`POST /mcp-hub/mcp`** — Streamable HTTP MCP endpoint exposing all tools from all connected servers.

Tool names follow the convention `{server_name}__{original_tool_name}`:

| Original Tool | Server              | Hub Exposed Name               | Description                              |
|---------------|---------------------|--------------------------------|------------------------------------------|
| `read_file`   | `desktop-commander` | `desktop-commander__read_file` | `[desktop-commander] Read file contents` |
| `web_search`  | `fetch-server`      | `fetch-server__web_search`     | `[fetch-server] Web search`              |

### Virtual Route Proxy

**`POST /:group/mcp`** — Direct proxy to a specific upstream server (no namespace prefix).

Only servers with `expose_route` configured are accessible:

| Server Config                | Virtual Route   | Tool Names                         |
|------------------------------|-----------------|------------------------------------|
| `"expose_route": "probe"`    | `/probe/mcp`    | Original names (e.g., `read_file`) |
| `"expose_route": "deepwiki"` | `/deepwiki/mcp` | Original names                     |

### REST Management API

| Method   | Endpoint                        | Description                  |
|----------|---------------------------------|------------------------------|
| `GET`    | `/mcp-hub/servers`              | List all servers with status |
| `POST`   | `/mcp-hub/servers`              | Add a new server             |
| `GET`    | `/mcp-hub/servers/:name`        | Get server status            |
| `PUT`    | `/mcp-hub/servers/:name`        | Update server config         |
| `DELETE` | `/mcp-hub/servers/:name`        | Remove a server              |
| `POST`   | `/mcp-hub/servers/:name/toggle` | Enable/disable a server      |
| `GET`    | `/mcp-hub/tools`                | List all aggregated tools    |

---

## REST API Reference

### List Servers

```
GET /mcp-hub/servers
```

**Response (200)**

```json
{
  "servers": [
    {
      "name": "probe",
      "transport": "stdio",
      "enabled": true,
      "status": "connected",
      "tool_count": 12,
      "last_error": null,
      "expose_route": "probe"
    }
  ]
}
```

### Add Server

```
POST /mcp-hub/servers
Content-Type: application/json

{
  "name": "my-server",
  "transport": "stdio",
  "command": "npx",
  "args": ["-y", "some-mcp-package"],
  "enabled": true,
  "expose_route": "my-server"
}
```

**Response (201)**

```json
{
  "success": true,
  "message": "Server added successfully",
  "server": {
    "name": "my-server",
    "transport": "stdio",
    "enabled": true,
    "expose_route": "my-server",
    "created_at": "2025-01-15T10:30:00Z",
    "updated_at": "2025-01-15T10:30:00Z"
  }
}
```

**Error Responses**

| Status | Error                        | Condition                       |
|--------|------------------------------|---------------------------------|
| 400    | `name_required`              | Missing server name             |
| 400    | `command_required_for_stdio` | stdio transport without command |
| 400    | `url_required`               | Remote transport without URL    |
| 409    | `server_already_exists`      | Duplicate server name           |

### Get Server Status

```
GET /mcp-hub/servers/:name
```

**Response (200)**

```json
{
  "server": {
    "name": "probe",
    "transport": "stdio",
    "enabled": true,
    "status": "connected",
    "tool_count": 12,
    "last_error": null,
    "expose_route": "probe"
  }
}
```

**Error (404)** — Server not found.

### Update Server

```
PUT /mcp-hub/servers/:name
Content-Type: application/json

{
  "args": ["-y", "updated-package@2.0"],
  "enabled": true
}
```

Merges the provided fields with the existing config. The server is restarted with the new configuration.

**Response (200)** — Same format as Add Server.

### Remove Server

```
DELETE /mcp-hub/servers/:name
```

Stops the client process and removes the configuration.

**Response (200)**

```json
{
  "success": true,
  "message": "Server removed successfully"
}
```

**Error (400)** — `cannot_remove_builtin`: Built-in servers cannot be removed.

### Toggle Server

```
POST /mcp-hub/servers/:name/toggle
Content-Type: application/json

{"enabled": false}
```

**Response (200)** — Same format as Add Server.

**Error (400)** — `cannot_toggle_builtin`: Built-in servers cannot be toggled.

### List All Tools

```
GET /mcp-hub/tools
```

**Response (200)**

```json
{
  "tools": [
    {
      "name": "probe__read_file",
      "description": "[probe] Read file contents",
      "inputSchema": { ... },
      "server": "probe"
    }
  ]
}
```

---

## Hub Meta-Tools

The Hub Server exposes three meta-tools as `Anubis.Server.Component` modules:

### `retrieve_tools` — Tool Search & Discovery

Two-stage retrieval across all connected servers (both upstream and built-in):

1. **Recall — TF-IDF** (`Exhub.MCP.Hub.ToolSearch`): pulls a wide candidate pool (default 30) ranked by term overlap with the query. Meta servers (`exclude_servers`) are dropped up front.
2. **Precision — Smart Decide** (`Exhub.MCP.Hub.ToolRelevance`): each candidate is judged by a single `noul` (yes/no) System One question — **one tool per request** so the tool text fits the model's context — and only the relevant tools are kept. Judgments run concurrently. If nothing passes the pass falls back to the TF-IDF pool.

Instead of returning all tools (which can overwhelm clients), the search returns only the most relevant tools for a given natural language query.

**Module**: `Exhub.MCP.Tools.Hub.RetrieveTools`

**Parameters**:

| Parameter | Type    | Required | Default | Description                          |
|-----------|---------|----------|---------|--------------------------------------|
| `query`   | string  | yes      | —       | Natural language search query        |
| `limit`   | integer | no       | 5       | Maximum number of results to return  |
| `filter`  | boolean | no       | `true`  | Smart Decide relevance filtering; `false` returns the raw TF-IDF ranking |

**Example**:

```json
{
  "method": "tools/call",
  "params": {
    "name": "retrieve_tools",
    "arguments": {
      "query": "read file contents",
      "limit": 3
    }
  }
}
```

**Response:**

```json
{
  "tools": [
    {
      "name": "desktop-commander__read_file",
      "description": "[desktop-commander] Read file contents",
      "server": "desktop-commander",
      "params": "path: string (required)"
    }
  ],
  "count": 1,
  "filtered": true,
  "fallback": false,
  "candidates": 30
}
```

`candidates` is the size of the TF-IDF pool the filter judged; `filtered` reports whether the Smart Decide pass ran, and `fallback` whether the returned list is the unfiltered TF-IDF pool (nothing was judged relevant).

### Smart Decide relevance filtering

`Exhub.MCP.Hub.ToolRelevance` turns each TF-IDF candidate into a single `noul` question:

```text
state:        Tool: <server>__<name>
              Server: <server>
              Description: <description>
instructions: Decide whether the tool described in the state could help with
              this task: "<query>". Answer yes if the tool is relevant, related
              or plausibly useful — partial matches and sensible intermediate
              steps count. Answer no only if the tool is clearly unrelated.
              When unsure, answer yes.
```

A tool is kept when the `noul` probability is `>= threshold`. The pass is fault-tolerant:

- meta servers (`exclude_servers`, default `mcp-hub` and `smart-decide`) are removed from the pool before judging — asking Smart Decide whether Smart Decide is relevant is circular;
- a per-tool failure (timeout, API error, decode error) is treated as **relevant** (fail-open, preserving recall) and counted in the filter stats;
- a blank query or an empty candidate list skips the pass entirely;
- if no tool is judged relevant the whole TF-IDF pool is returned with `fallback: true` (disable with `fallback: false`).

Configuration (in-code defaults in `Exhub.MCP.Hub.ToolRelevance`, overridable under `config :exhub, Exhub.MCP.Hub.ToolRelevance` in `config/config.exs`):

| Key | Default | Meaning |
|-----|---------|---------|
| `enabled` | `true` | Master switch (`retrieve_tools.filter` overrides per call) |
| `candidate_limit` | `30` | TF-IDF pool size judged when filtering (always ≥ `limit`) |
| `max_concurrency` | `8` | Concurrent System One requests |
| `threshold` | `0.5` | Minimum `noul` probability to keep a tool |
| `timeout` | `30_000` | Per-request timeout in ms |
| `state_char_limit` | `18000` | Tool text truncation, to stay within the model's context |
| `query_char_limit` | `3200` | Query truncation embedded in `instructions` |
| `exclude_servers` | `["mcp-hub"]` | Servers dropped from the candidate pool before judging |
| `fallback` | `true` | Return the TF-IDF pool when nothing is judged relevant |

### `call_tools` — Execute Tool on Upstream Server

Execute a tool on a specific upstream MCP server through the hub. Use this to call any tool from any connected server (upstream or built-in) by specifying the server name and tool name explicitly.

**Module**: `Exhub.MCP.Tools.Hub.CallTools`

**Parameters**:

| Parameter     | Type    | Required | Default | Description                                    |
|---------------|---------|----------|---------|------------------------------------------------|
| `server_name` | string  | yes      | —       | Name of the upstream server to call the tool on|
| `tool_name`   | string  | yes      | —       | Name of the tool to execute (without prefix)   |
| `arguments`   | map     | no       | `{}`    | Arguments to pass to the tool                  |

**Example**:

```json
{
  "method": "tools/call",
  "params": {
    "name": "call_tools",
    "arguments": {
      "server_name": "desktop",
      "tool_name": "read_file",
      "arguments": {"path": "/tmp/test.txt"}
    }
  }
}
```

**Response:**

```json
{
  "result": { ... }
}
```

**Note**: Namespaced tool names of the form `{server}__{tool}` (e.g. `desktop__read_file`) are accepted and normalized to the bare tool name **before** dispatch — `ClientManager.normalize_tool_name/2` strips the `{server}__` prefix when it matches the target server, avoiding a useless "tool not found" round-trip to the upstream server.

### `code_mode` (moved)

The Lua code-mode tool moved to a standalone MCP server, `lua`, at `/lua/mcp` (tool `code_mode`); the hub no longer exposes it. See [docs/modules/lua.md](lua.md).

---

## Search Endpoint (HTTP)

The MCP Hub also exposes tool search via an HTTP endpoint:

```
GET /mcp-hub/tools/search?query=<query>&limit=<limit>
```

| Parameter | Type    | Required | Default | Description                          |
|-----------|---------|----------|---------|--------------------------------------|
| `query`   | string  | yes      | —       | Natural language search query        |
| `limit`   | integer | no       | 5       | Maximum number of results to return  |

**Response (200)**

```json
{
  "tools": [
    {
      "name": "desktop-commander__read_file",
      "description": "[desktop-commander] Read file contents",
      "server": "desktop-commander",
      "inputSchema": { ... }
    }
  ],
  "query": "read file"
}
```

### How Search Works

The search uses an in-memory **TF-IDF (Term Frequency-Inverse Document Frequency)** index stored in `Exhub.MCP.Hub.Store`:

1. **Tokenization**: Query and tool descriptions are tokenized (lowercased, punctuation removed, stop words filtered)
2. **Scoring**: Each tool is scored based on term frequency matches between the query and tool name/description
3. **Ranking**: Results are sorted by score and the top-k are returned

The index is rebuilt automatically when:
- A new upstream server connects (via `ClientManager.rebuild_search_index/1`)
- The Hub Server initializes (in `init/2`)
- The `retrieve_tools` component finds no index and falls back to rebuilding

---

## Health Monitoring & Auto-Reconnect

The MCP Hub includes built-in health monitoring and automatic reconnection for upstream servers.

### Health Check Behavior

- **Periodic checks**: Every 30 seconds, all connected clients are checked
- **Health status**: Each client tracks `:healthy`, `:degraded`, or `:unhealthy` status
- **Auto-reconnect**: Clients in `:error` state are automatically reconnected with exponential backoff

### Reconnect Strategy

| Attempt | Delay  |
|---------|--------|
| 1st     | 5s     |
| 2nd     | 10s    |
| 3rd     | 20s    |
| 4th+    | 40s    |

- Maximum 3 reconnect attempts before requiring manual intervention
- Reconnects are staggered to avoid thundering herd
- Health status is exposed in the server list API

### Health Fields in Server Response

```json
{
  "servers": [
    {
      "name": "probe",
      "status": "connected",
      "health_status": "healthy",
      "tool_count": 12,
      "last_error": null,
      "connected_at": "2025-01-15T10:30:00Z",
      "last_health_check": "2025-01-15T10:35:00Z",
      "reconnect_attempts": 0
    }
  ]
}
```

---

## Startup Behavior

The ClientManager uses a **non-blocking startup** pattern to avoid delaying the Exhub application supervisor tree:

1. **`init/1`** — Loads config from `~/.config/exhub/mcp_servers.json` (or `$EXHUB_MCP_SERVERS_CONFIG`), merges with built-in server configs (from `BuiltInRegistry`), creates the `DynamicSupervisor`, and marks all enabled servers as `:connecting` (external) or `:connected` (built-in). Returns immediately.
2. **`handle_continue(:start_clients)`** — Spawns a `Task` for each enabled **external** server under `Exhub.MCP.Hub.TaskSupervisor`. Built-in servers are skipped since they run in the same BEAM VM. Each task:
   - Starts the `Anubis.Client` under the `DynamicSupervisor`
   - Performs the MCP handshake (initialize)
   - Discovers available tools (with retry, up to 5 attempts with 1s backoff)
   - Reports the result back to the `ClientManager`
   - On success, triggers `rebuild_search_index/1` to update the TF-IDF index
3. Tasks complete independently — one server failing does not block others.

### Reconnection

- If the `DynamicSupervisor` crashes, it is recreated and a reconnect is scheduled after 30 seconds.
- Failed/error clients are periodically reconnected via `:reconnect_failed_clients` messages.
- Upstream server failures **do not crash** the main Exhub application.

### Tool-Call Dispatch (non-blocking)

`handle_call({:call_tool, server, tool, args}, from, state)` never runs a tool
inside the GenServer process. Both branches execute the call in a
`Task.Supervisor.async_nolink(Exhub.MCP.Hub.TaskSupervisor, …)` task, register
`task.ref → {from, server, tool, start_time}` in `state.pending_tool_calls`, and
return `{:noreply, state}`. The task result arrives in
`handle_info({ref, result}, …)`, which `GenServer.reply/2`s to the caller; a task
that dies without replying is answered from the `{:DOWN, …}` clause with
`{:error, {:task_crashed, reason}}`.

| Tool source     | Work done in the task                            |
|-----------------|--------------------------------------------------|
| Built-in server | `BuiltInRegistry.call_tool/3` (in-VM, no HTTP)   |
| Upstream server | `Anubis.Client.call_tool/4` (HTTP)               |

Consequences:

- **Concurrency**: a slow built-in tool — a long `execute_command`, a blocking
  subprocess, an outbound HTTP call — no longer stalls every other hub request.
  Before this change the built-in branch ran `BuiltInRegistry.call_tool/3`
  inline: concurrent calls were serialized (measured 19,075 ms of queue wait
  behind a 20 s call) and a built-in call that recursed back into
  `ClientManager` (e.g. an `rpc` shell command calling
  `ClientManager.list_all_tools/0`) self-deadlocked until the caller's timeout.
- **Real durations**: built-in calls previously recorded a hardcoded
  `duration = 0`; they now record the task's wall-clock time.
- **Crash safety**: a raising tool is caught inside the task
  (`rescue`/`catch` → `{:error, reason}`), so it degrades to a tool error
  instead of blocking the hub.

Calls are still *dispatched* through the single `ClientManager` GenServer, so its
mailbox remains the front door — now O(1) per call instead of O(tool runtime).

### Secret masking of tool results

Every `tools/call` response is passed through `Exhub.Redaction.Vault` before it
is encoded: values stored in `SecretVault` are replaced with `[REDACTED:KEY]` at
the dispatcher (this section) and in `Exhub.MCP.Hub.ProxyPlug` for virtual
`/:group/mcp` routes. See [PII Redaction → Vault value
masking](redaction.md#vault-value-masking-exhubredactionvault) for the matching
rules and the known gaps.

---

## Client Lifecycle States

| State           | Description                                                     |
|-----------------|-----------------------------------------------------------------|
| `:connecting`   | Client task is running (handshake + tool discovery in progress) |
| `:connected`    | Client is alive, handshake complete, tools discovered           |
| `:disconnected` | Client is not running (disabled or not yet started)             |
| `:error`        | Client failed to start or crashed (see `last_error`)            |

---

## Registry Keys

Upstream clients are registered in `Exhub.Registry`:

| Key Pattern                         | Purpose                            |
|-------------------------------------|------------------------------------|
| `{:mcp_hub_client, server_name}`    | Anubis.Client process registration |
| `{:mcp_hub_transport, server_name}` | Transport process registration     |

---

## Connecting an MCP Client

### Unified Endpoint (all tools)

Configure your MCP client to connect to:

```
http://localhost:9069/mcp-hub/mcp
```

Tools will appear with the `{server}__{tool}` naming convention.

### Direct Virtual Route (single server)

If a server has `expose_route` configured, connect directly:

```
http://localhost:9069/probe/mcp
```

Tools appear with their original names (no prefix).

---

## Configuration Persistence

All configuration changes (add, update, remove, toggle) are automatically persisted to `~/.config/exhub/mcp_servers.json` (or the path given by `EXHUB_MCP_SERVERS_CONFIG`). The file is rewritten on every modification, so manual edits to the file are picked up on the next application restart.

Built-in servers are **excluded** from persistence — they are always regenerated from `BuiltInRegistry` at startup. External configs that override a built-in server name take precedence.

---

## Tool Filtering

All MCP servers (including the Hub and individual upstream servers) support filtering the `tools/list` response via HTTP headers. This allows clients to include only specific tools or exclude unwanted ones.

### Headers

| Header            | Description                                                                       | Example                       |
|-------------------|-----------------------------------------------------------------------------------|-------------------------------|
| `x-include-tools` | Comma-separated list of tool names to include. Only these tools will be returned. | `read_file,write_file`        |
| `x-exclude-tools` | Comma-separated list of tool names to exclude. Applied after the include filter.  | `delete_file,execute_command` |
| `x-project-dir`   | Absolute path of the caller's repository. Relative paths and a missing `working_dir` are resolved against it. | `/Users/me/repo` |

### Behavior

1. If `x-include-tools` is provided, only tools whose names appear in the list are returned.
2. If `x-exclude-tools` is provided, any tools whose names appear in the list are removed from the result.
3. Both headers can be used together — exclusion is applied after inclusion.
4. Tool names are trimmed but are **case-sensitive**.
5. Unknown tool names in either header are silently ignored.

### Examples

**Include only specific tools:**
```
POST /desktop/mcp
x-include-tools: read_file,write_file,list_directory

{"method": "tools/list"}
```

**Exclude sensitive tools:**
```
POST /desktop/mcp
x-exclude-tools: execute_command,kill_process

{"method": "tools/list"}
```

**Combined filtering (Hub):**
```
POST /mcp-hub/mcp
x-include-tools: desktop-commander__read_file,desktop-commander__write_file
x-exclude-tools: desktop-commander__delete_file

{"method": "tools/list"}
```

### Implementation

Tool filtering is implemented in `Exhub.MCP.ServerHelpers` and applied automatically to all MCP servers via `handle_request_with_filtered_tools/3`. The filtering wraps the default Anubis `tools/list` handler, so no server-specific changes are required beyond including the helper.

### Request context: `x-project-dir`

One long-lived MCP server is shared by many clients — and by a single client
across many repositories — so the server process's cwd is *not* the caller's.
A client that knows the repository root sends `x-project-dir` on every request;
`Exhub.MCP.ServerHelpers.request_cwd/1` validates it (absolute, existing
directory, otherwise `:error` — never guessed) and the desktop tools use it:

- `execute_command` takes it as the default `working_dir` and
  echo the effective directory back as `cwd`; the Smart Decide
  `WorkingDir.needs_working_dir?/1` gate is only consulted when the header is
  absent.
- `read_file`, `write_file`, `edit_block`, `search_files`, `list_directory`,
  `get_file_info`, `create_directory`, `delete_file`, `move_file` and
  `read_multiple_files` resolve repository-relative paths
  (`lib/foo.ex`) against it via `Helpers.resolve_path/2`. Without the header a
  relative path is rejected exactly as before, so existing clients are
  unaffected.

The header is forwarded across in-process hops: `code_mode` captures it and
re-attaches it when dispatching bridged calls (`ClientManager.call_tool/4` →
`BuiltInRegistry.call_tool/4`, which rebuilds a frame with the caller's
headers), and the hub meta server (`call_tools`, `server.ex`) forwards it too.
Upstream *HTTP* servers are shared long-lived `Anubis.Client`s that cannot take
per-call headers, so the context only reaches built-in servers — which is where
filesystem and shell tools live.

In AiderDesk this is wired with `${projectDir}` interpolation:

```json
"desktop": {
  "url": "http://localhost:9069/desktop/mcp",
  "headers": { "x-project-dir": "${projectDir}" }
}
```

Because the placeholder makes `configHasInterpolation` true, the connector is
scoped per project: each repository gets its own MCP session and process store.

---

## Concurrent Tool Dispatch

By default, the Anubis `Session` GenServer processes ALL MCP requests via a synchronous `handle_call({:mcp_request, ...})`. This means that when a `tools/call` handler is executing (e.g., `execute_command` waiting 30 seconds), the session GenServer is **blocked** — no other requests to the same MCP server can be processed until the tool returns.

Exhub solves this by intercepting `tools/call` requests in `Exhub.MCP.LazyPlug` **before** they reach the session GenServer, and executing the tool handler in a separate `Task.Supervisor` child.

### Architecture

```text
HTTP POST /desktop/mcp
        │
        ▼
┌──────────────────────────────────────────────────┐
│  Exhub.MCP.LazyPlug.call/2                       │
│  ┌────────────────────────────────────────────┐  │
│  │ ConcurrentToolDispatcher.maybe_handle/2    │  │
│  │  • Parse body → is it tools/call?          │  │
│  │  • Find tool from server.__components__(:tool)│
│  │  • Apply x-include/x-exclude filtering     │  │
│  │  • Validate params                         │  │
│  │  • Task.Supervisor.async_nolink → execute  │  │
│  │  • Reply directly to HTTP client           │  │
│  └────────────────────────────────────────────┘  │
│         │ handled?          │ not handled        │
│         ▼                   ▼                    │
│   {:handled, conn}    delegate_to_anubis/1       │
│                              │                   │
│                              ▼                   │
│                    Anubis.Server.Transport       │
│                    .StreamableHTTP.Plug          │
│                    (session GenServer —          │
│                     for initialize, tools/list,  │
│                     notifications, etc.)         │
└──────────────────────────────────────────────────┘
```

### Key Modules

| Module                               | Role                                                                               |
|--------------------------------------|------------------------------------------------------------------------------------|
| `Exhub.MCP.ConcurrentToolDispatcher` | Intercepts `tools/call` requests, executes tool handlers in Task children          |
| `Exhub.MCP.LazyPlug`                 | Entry point for all MCP HTTP requests; delegates to dispatcher or Anubis           |
| `Exhub.MCP.ToolTaskSupervisor`       | `Task.Supervisor` for tool execution tasks (added to application supervision tree) |
| `Exhub.MCP.ScratchpadStore`          | Session-keyed ETS store backing the stateful `think`/`plan` tools                  |

### How It Works

1. **Interception**: `LazyPlug.call/2` calls `ConcurrentToolDispatcher.maybe_handle/2` before delegating to the Anubis Plug.
2. **Detection**: The dispatcher checks `conn.body_params` for `{"method": "tools/call", ...}`. If not a `tools/call`, returns `{:not_handled, conn}` and the request proceeds through the normal Anubis session path.
3. **Tool discovery**: Tools are obtained from `server_module.__components__(:tool)` — the same source Anubis uses. `x-include-tools` / `x-exclude-tools` header filtering is applied via `ServerHelpers.filter_tools_by_headers/2`.
4. **Param validation**: Input parameters are validated using `tool.validate_input.(params)`, identical to `Anubis.Server.Handlers.Tools.validate_params/3`.
5. **Concurrent execution**: The tool handler (`tool.handler.execute(params, frame)`) runs in a `Task.Supervisor.async_nolink/2` child under `Exhub.MCP.ToolTaskSupervisor`. The calling Plug process waits via `Task.yield/2` with the configured `request_timeout`.
6. **Response**: The result is encoded via `Response.to_protocol/1` → `Message.build_response/2` → `JSON.encode!/1` and written back **on the same POST connection** (`200` + `application/json`). Request responses are never diverted to the session's standalone GET stream: per the MCP Streamable HTTP spec a request must be answered on the stream that carried it, `202 Accepted` is only legal for notifications/responses, and clients that keep a GET stream open (e.g. pi-mcp) treat `202` for a request as a fatal transport error.
7. **Error handling**: Tool-not-found, invalid params, execution crashes, and timeouts all produce proper MCP error responses (`Error.build_json_rpc/2`).

### Safety Guarantees

- **No frame-state persistence**: Handlers must not keep state in `frame.assigns` — the dispatcher builds a fresh frame per call and discards the returned one, so frame-backed state would never survive across calls. Stateful tools instead use external stores keyed on the transport-independent `frame.context.session_id`: `Exhub.MCP.ScratchpadStore` (the `think`/`plan` journals), plus `ProcessStore`, `AgentStore`, `HabitStore`, `TodoStore`, etc.
- **No session notification dependency**: No tool handler calls `Anubis.Server.send_*` notification functions (which require the session process).
- **Fresh frame per call**: A new `Frame` with proper `Context` (session_id, headers, remote_ip) is constructed for each tool call, matching what the session would have prepared.
- **Non-tools/call requests unaffected**: `initialize`, `tools/list`, notifications, and all other MCP methods still go through the session GenServer, preserving session state and protocol semantics.

---

## Security Considerations

- Upstream server failures are isolated — a crashed upstream client does not affect the Hub or other servers.
- Built-in servers run in-process and cannot be removed or toggled via the REST API.
- The `DynamicSupervisor` uses `max_restarts: 100` in 60 seconds to handle flaky connections.
- Virtual route proxy sessions are tracked in `Exhub.MCP.Hub.Store` (`:mcp_hub_proxy_sessions` ETS table) with `mcp-session-id` headers.
- ETS tables are owned by `Exhub.MCP.Hub.Store` GenServer, ensuring proper cleanup on shutdown.
- Environment variables in server configs may contain secrets — the config file should be protected accordingly.
- **Tool filtering headers** (`x-include-tools`, `x-exclude-tools`) are evaluated server-side and do not bypass any underlying tool permissions. They only affect the `tools/list` discovery response.
