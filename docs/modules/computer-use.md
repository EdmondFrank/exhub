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

Add an entry to `~/.config/exhub/mcp_servers.json`. ExHub's registration passes
`--allow-input --allow-whole-screen`, so input and whole-screen mode are on by
default at startup:

```json
{
  "name": "computer-use",
  "transport": "stdio",
  "command": "${HOME}/.local/bin/mcp-computer-use",
  "args": ["--allow-input", "--allow-whole-screen"],
  "enabled": true,
  "expose_route": "computer-use"
}
```

To apply a changed registration without restarting the VM, call
`ClientManager.update_server("computer-use", %{"args" => ["--allow-input", "--allow-whole-screen"]})`
over `exhub rpc` (or `toggle_server/2`); ExHub restarts only that stdio client.

## Policy

Without flags the binary starts with input and whole-screen off;
`--allow-input` and `--allow-whole-screen` turn them on at startup (the ExHub
registration above passes both). Either way they can be toggled live with the
CLI:

```sh
mcp-computer-use ctl status
mcp-computer-use ctl allow input
mcp-computer-use ctl allow screen
mcp-computer-use ctl stop
mcp-computer-use ctl resume
```

Tool calls never turn policy on. `scroll_to` counts as an action and is gated by
input permission.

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
  Accessibility and Screen & System Audio Recording, then restart the ExHub
  client (`ClientManager.update_server/2`) — a client started before the grant
  keeps returning permission-denied.

Linked at `~/.local/bin/mcp-computer-use`.

## Tools

**Targeting:** a call acts on its `app`/`pid` argument, else the app last read
or acted in, else the frontmost app. Unknown arguments are rejected with the
list of accepted ones.

**Defaults:** `get_ui_tree` is compact (no indentation; pass `compact=false`
for the older indented form) and caps at 200 nodes unless `max_nodes` is
raised; elements without a title fall back to `AXHelp`, then `AXIdentifier`.

**Tool reference:**

- `list_apps` — list running macOS apps with windows (name, bundle id, pid, frontmost).
- `get_ui_tree` — read the app's accessibility tree: one line per element with refs like `[12]` (valid until the next `get_ui_tree`); `compact` (default true), `max_nodes` (default 200), `selector` filters returned lines locally.
- `screenshot` — capture an app window as JPEG (occlusion-proof) and return it inline with `saved_to` and a pixel→point mapping. `selector` captures that element's region; `whole_screen` captures the display; `ocr=true` returns local Vision OCR text instead of the image; `auto_ocr=true` keeps the image and appends the OCR text.
- `click` — click in the app: `selector`, `ref` (from `get_ui_tree`), or `x,y`; `count=2` double-clicks; coordinate clicks need the app frontmost.
- `type_text` — type into the focused element, or the element selected by `ref`/`selector`; `clear=true` selects all (cmd+a) and replaces existing text.
- `press_key` — press a key combo, e.g. `cmd+s`, `shift+tab`, `enter`, `escape`.
- `scroll` — scroll by `selector` + `direction` (up/down/left/right) + `amount` (lines), or `ref`, or `x,y` with `dx`/`dy` (positive = down/right).
- `move_mouse` — move/hover the pointer to a `selector`'s element center or `x,y`; the user's pointer stays put unless `whole_screen`.
- `set_value` — set an element's value via accessibility (e.g. a text field's text), exact and without typing; requires a `ref` from `get_ui_tree`.
- `open_app` — open an app by name (behind other windows by default); `whole_screen=true` (when allowed) brings it forward.
- `focus` — alias for `click` with a `selector`.
- `scroll_to` — scroll an off-screen `selector` into view (distance-based steps, up to 20 lines; optional `amount`) and report whether it is visible or still off-screen; `check_only=true` only checks visibility without scrolling.
- `get_attribute` — read an attribute of the first element matching `selector`: `role`, `title`, `desc`, `value`, `text`, `ref`, `frame`, `position`, `x`, `y`, `width`, `height`, `disabled`, `focused`, `selected`.
- `wait` — wait for a `selector` to appear (adaptive polling 50→400 ms; `timeout` default 10000 ms) or sleep `milliseconds`.
- `activate` — bring an app to the foreground (requires whole-screen permission); use before coordinate clicks.
