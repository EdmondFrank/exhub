# Tools Guide

## File Operations
- Use file_read to inspect files before editing
- Use file_write for creating new files
- Use file_edit for modifying existing files (find-replace)

## Shell
- Use shell for commands, builds, and tests
- Prefer non-destructive commands
- Be cautious with rm, overwrite, and network operations

## Web Content Fetching

When fetching web content or online content, use the standard tool discovery workflow:

**Usage workflow:**
1. Use retrieve_tools with query web fetch or web search to discover available tools
2. Call the identified tool using MCP Tool Calls format
3. Pass the target URL as specified in the tool schema

**Example:**
retrieve_tools with query web fetch url content
Returns: web:web_fetch, web:web_search, etc.
Call: web:web_fetch with url: https://example.com

This approach is preferred over direct HTTP requests as it provides consistent tool interface through MCP.

## Web Content Searching

When searching the web for information, prioritize using the exa web search tool.

Exa provides AI-powered web search with neural relevance ranking.

**Usage workflow:**
1. First, retrieve available tools using retrieve_tools with the query exa web search.
2. Call the specific tool using the MCP Tool Calls format.
3. Pass the parameters as specified in the tool schema.

## Image Reading

When you need to understand or analyze an online image, use the `look` tool via the standard tool discovery workflow.

**Usage workflow:**
1. Use retrieve_tools with query `look image read understand` to discover the tool.
2. Call `look:look` with the image URL and a prompt describing what to extract or analyze.
3. Supported image formats: PNG, JPG, JPEG, GIF, WebP, BMP.

**Example:**
retrieve_tools with query `look image read understand`
Returns: look:look
Call: look:look with image: https://example.com/photo.png, prompt: "Describe what's in this image"

The `look` tool supports multiple vision models (default: deepseek-v4.1-flash). Use the `model` parameter to switch models if needed.

## Audio Transcription

When you need to transcribe audio to text, use the `listen` tool via the standard tool discovery workflow.

**Usage workflow:**
1. Use retrieve_tools with query `listen audio transcribe speech` to discover the tool.
2. Call `listen:listen` with the audio file path.
3. Supported formats: MP3, WAV, M4A, FLAC, OGG, OPUS, WebM, MP4, AAC.

**Example:**
retrieve_tools with query `listen audio transcribe speech`
Returns: listen:listen
Call: listen:listen with file: "/path/to/audio.mp3"

The `listen` tool uses OpenAI-compatible speech-to-text API (default: whisper-large-v3-turbo). Use the `model` parameter to switch models, and `language` for a language hint (e.g. `zh`, `en`).

## Structured Decisions (System One / Smart Decide)

When you need fast, typed decisions about a piece of content (routing, policy
checks, yes/no judgments, rubric scoring) without free-form reasoning, use the
`smart_decide` tool.

**Usage workflow:**
1. Use retrieve_tools with query `decide choice score classify route` to discover the tool.
2. Call `smart-decide:smart_decide` with `state` (the content to judge) and `questions`.

**Question types:** `noul` (yes/no probability), `choice` (pick one option from `criteria`),
`score` (rate along an ordered `criteria` list).

**Example:**
```json
{
  "state": "Help! My payouts have been failing for 3 days.",
  "questions": {
    "is_urgent": {"type": "noul", "instructions": "Does this convey urgency?"},
    "department": {"type": "choice", "instructions": "Which team should handle this?",
      "criteria": {"billing": "Payments, refunds", "technical": "Bugs, outages", "sales": "Pricing, upgrades"}},
    "frustration": {"type": "score", "instructions": "How frustrated is the customer?",
      "criteria": ["Calm", "Frustrated", "Very angry"]}
  }
}
```

Returns one structured answer per question with probabilities and confidence
(set `compact: true` to drop that detail). Default model: `Intern-Decision-4B`.
## MCP Tool Calls

### Pre-invocation Rule
Before invoking any tool, or if unsure about available tools, use `retrieve_tools` to obtain a list of usable tools.

Example `retrieve_tools` call:
```json
{
  "limit": 15,
  "query": "Gitee list pull requests issues"
}
```

### Format
```
server:tool_name
```

### Examples
- ✅ Correct: `gitee:gitee-v5#list_user_notifications`
- ❌ Wrong: `list_user_notifications` (missing server prefix)
- ❌ Wrong: `gitee-v5#list_user_notifications` (missing server prefix)

### Components
| Part | Description | Example |
|------|-------------|----------|
| **server** | MCP server name | `gitee`, `github`, `grafana` |
| **tool_name** | Full tool name (with version) | `gitee-v5#list_user_notifications` |

### Getting the Values
From `retrieve_tools` results:
```json
{
  "name": "gitee-v5#list_user_notifications",
  "server": "gitee",
  "score": 0.201
},
{
  "name": "Github-list_issues",
  "server": "github",
  "score": 0.036
}
```
→ Call with: `{"server": "gitee", "name": "gitee-v5#list_user_notifications"}` or `{"server": "github", "name": "Github-list_issues"}`

→ Note: *Must* strictly follow the return values of server and name for invocation.

## Advanced Tools Usage

When executing complex or large tasks, or receiving specific instructions, you can use your master's computer workstation through two tool suites: **Desktop** for filesystem/process control and **Mac Use** for native macOS app automation.

### Desktop Commander

Provides comprehensive filesystem, editing, process control, and search capabilities.

**Usage workflow:**
1. Use `retrieve_tools` with the query `desktop` to obtain the tools.
2. Follow the MCP Tool Calls format to invoke the retrieved tools.

**Tool categories:**

| Category | Tools |
|----------|-------|
| **Filesystem** | `read_file`, `read_multiple_files`, `write_file`, `create_directory`, `list_directory`, `move_file`, `get_file_info`, `delete_file` |
| **Editing** | `edit_block` — targeted find-and-replace within a text file |
| **Process / Terminal** | `execute_command` (also starts long-running managed processes), `read_process_output`, `interact_with_process`, `list_managed_processes`, `list_processes`, `kill_process` |
| **Search** | `search_files` — search a codebase: probe-backed semantic code search (default), filename match, or content match |

### Computer Use (macOS)

Computer use for native macOS apps through the independent
[mcp-computer-use](https://github.com/EdmondFrank/mcp-computer-use-zig) stdio
MCP server (Zig on otpz), registered as the `computer-use` hub upstream. It owns
its Accessibility/Screen Recording grants and exposes 15 tools.

**Usage workflow:**
1. `retrieve_tools` with the query `computer-use` — or call `computer-use__*` directly.
2. `list_apps` → `get_ui_tree` (refs like `[12]`, frame in screen points) → act on
   a ref (`click`, `type_text`, `set_value`, `press_key`, `scroll`) → re-read the
   tree or `screenshot` to verify.
3. Refs stay valid until the next `get_ui_tree`; re-read after every action.

**Tool categories:**

| Category | Tools |
|----------|-------|
| **Discovery** | `list_apps` — running apps with windows, bundle id, frontmost |
| **Inspection** | `get_ui_tree` (role/title/value/frame per element + ref), `screenshot` (window JPEG, occlusion-proof, pixel→point mapping, optional OCR), `scroll_to`, `get_attribute`, `wait` |
| **Interaction** | `click` (by ref, or `x,y`; right/double), `type_text`, `press_key`, `scroll`, `move_mouse`, `focus`, `activate` |
| **Fields / apps** | `set_value` (set text through accessibility), `open_app` |

**Tool reference:**

- `list_apps` — list running macOS apps with windows (name, bundle id, pid, frontmost).
- `get_ui_tree` — read the app's accessibility tree: one line per element with refs like `[12]` (valid until the next `get_ui_tree`); `selector` filters returned lines locally.
- `screenshot` — capture an app window as JPEG (occlusion-proof); saves to `output` or a temp path and returns `saved_to` + a pixel→point mapping. `selector` captures that element's region; `ocr=true` returns local Vision OCR text instead of an image; `whole_screen` captures the display.
- `click` — click in the app: `selector`, `ref` (from `get_ui_tree`), or `x,y`; `count=2` double-clicks; coordinate clicks need the app frontmost.
- `type_text` — type into the focused element, or the element selected by `ref`/`selector`; `clear=true` selects all (cmd+a) and replaces existing text.
- `press_key` — press a key combo, e.g. `cmd+s`, `shift+tab`, `enter`, `escape`.
- `scroll` — scroll by `selector` + `direction` (up/down/left/right) + `amount` (lines), or `ref`, or `x,y` with `dx`/`dy` (positive = down/right).
- `move_mouse` — move/hover the pointer to a `selector`'s element center or `x,y`; the user's pointer stays put unless `whole_screen`.
- `set_value` — set an element's value via accessibility (e.g. a text field's text), exact and without typing; requires a `ref` from `get_ui_tree`.
- `open_app` — open an app by name (behind other windows by default); `whole_screen=true` (when allowed) brings it forward.
- `focus` — focus an element: resolve `selector` to a ref, then click it.
- `scroll_to` — check whether `selector` is visible in the current tree (on-screen only); errors if not found; use `scroll` to bring off-screen items into view.
- `get_attribute` — read an attribute of the first element matching `selector`: `role`, `title`, `desc`, `value`, `text`, `ref`, `frame`, `position`, `x`, `y`, `width`, `height`, `disabled`, `focused`, `selected`.
- `wait` — wait for a `selector` to appear (polls the tree; `timeout` default 10000 ms) or sleep `milliseconds`.
- `activate` — bring an app to the foreground (requires whole-screen permission); use before coordinate clicks.

Action tools are refused until the user turns on **Allow input** via
`mcp-computer-use ctl allow input`; whole-screen actions additionally need
**Allow whole screen**, and **Stop** kills every call. See
[docs/modules/computer-use.md](docs/modules/computer-use.md).

### Mac Use

Provides Playwright/Puppeteer-style control over any macOS application using the Accessibility API.

> Fallback for what `computer-use` does not cover and for hosts where the axcli
> process already holds Accessibility + Screen Recording.
 Explore UI trees, interact with elements, take screenshots, and automate native apps.

**Usage workflow:**
1. Use `retrieve_tools` with the query `mac-use` to obtain the tools.
2. Follow the MCP Tool Calls format to invoke the retrieved tools.

**Tool categories:**

| Category | Tools |
|----------|-------|
| **App Discovery** | `list_apps` — list running macOS apps visible to accessibility |
| **Inspection** | `snapshot` — print accessibility tree; `get_attribute` — get element attribute value |
| **Interaction** | `click`, `dblclick`, `input` (append text), `fill` (clear then type), `press` (key combos), `hover`, `focus` |
| **Scrolling** | `scroll_to` — scroll element into view; `scroll` — scroll within element (up/down/left/right) |
| **Screenshots** | `screenshot` — occlusion-proof capture with optional OCR |
| **Utility** | `wait` — wait for element or sleep; `activate` — bring app to foreground |

**Important considerations:**
- This is your master's workstation, so do not casually delete or modify files without explicit permission.

## Agent Collaboration Usage

When executing complex or large tasks, or when receiving specific instructions, you can collaborate with your master's computer agent through the `mcacp` tool suite, which provides access to available tools and guidance.

**Usage workflow:**
1. Use `retrieve_tools` with the query `agent` to obtain the necessary tools for your task.
2. Use the `desktop` tool to ensure that both you and the agent are working within the same desktop environment.
3. Follow the MCP Tool Calls format to invoke the retrieved tools.

## Knowledge Base Management

When receiving specific instructions, you can use the `retrieve_tools` with query `brain` to obtain the relevant tools needed to complete the task.
