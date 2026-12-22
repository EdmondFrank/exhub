# Computer-Use (mcp-computer-use, Zig on otpz)

ExHub no longer bundles a computer-use MCP server. The `computer-use` route and
tools come from the external stdio upstream **mcp-computer-use**
([github.com/EdmondFrank/mcp-computer-use-zig](https://github.com/EdmondFrank/mcp-computer-use-zig)),
an independent macOS computer-use server built on `otpz` and exposing 15 tools:
list_apps, get_ui_tree, screenshot, click, type_text, press_key, scroll,
move_mouse, set_value, open_app, focus, scroll_to, get_attribute, wait,
activate.

## Build

Requires macOS and Zig 0.17; `build.zig.zon` fetches `otpz` automatically.

```sh
git clone https://github.com/EdmondFrank/mcp-computer-use-zig
cd mcp-computer-use-zig
zig build -Doptimize=ReleaseFast
# binary: zig-out/bin/mcp-computer-use
```

## Registration

Add an entry to `~/.config/exhub/mcp_servers.json`:

```json
{
  "name": "computer-use",
  "transport": "stdio",
  "command": "${HOME}/.local/bin/mcp-computer-use",
  "args": [],
  "enabled": true,
  "expose_route": "computer-use"
}
```

## Policy

The server starts with input and whole-screen off. Control it with the CLI:

```sh
mcp-computer-use ctl status
mcp-computer-use ctl allow input
mcp-computer-use ctl allow screen
mcp-computer-use ctl stop
mcp-computer-use ctl resume
```

Tool calls never turn policy on.

## Permissions

macOS TCC grants belong to the binary itself:

- `mcp-computer-use permissions` triggers the Accessibility + Screen Recording
  prompts and prints their grant state.
- On startup the binary re-execs itself once with
  `responsibility_spawnattrs_setdisclaim`, so TCC evaluates the check against
  `mcp-computer-use` instead of the spawning daemon (e.g. the ExHub BEAM
  release).
- Grants are tied to the ad-hoc signature's cdhash: after rebuilding the
  binary, remove and re-add it in System Settings > Privacy & Security >
  Accessibility and Screen & System Audio Recording.

Linked at `~/.local/bin/mcp-computer-use`.

## Tools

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
