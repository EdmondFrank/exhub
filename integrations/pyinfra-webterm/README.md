# pyinfra-webterm

pyinfra connector that executes operations on a host through the JumpServer /
Luna browser terminal driven by ExHub's `webterm` MCP tool. This is the
supported bastion path — SSH forwarding through JumpServer is deprecated.

## Install

```sh
/Users/edmondfrank/miniconda3/bin/pip install -e integrations/pyinfra-webterm
```

Registers the `@webterm` connector entry point (`pyinfra.connectors`).

## Usage

```sh
pyinfra @webterm/prod-web-1 inventory.py deploy.py
pyinfra @webterm/prod-web-1 exec -- ls -lh /tmp --dry
```

The suffix after `@webterm/` is passed to `webterm {action:"attach", tab:...}`
as a tab id or a title substring. List tabs with `pyinfra-webterm-tabs`
(installed with the package; `--url` or `WEBTERM_URL` overrides the endpoint).
No browser tab is opened or closed by the connector.

Connector host data (inventory tuple or `group_data/`):

| key | default | meaning |
|---|---|---|
| `webterm_tab` | from `@webterm/<tab>` | tab id or title substring |
| `webterm_url` | `http://localhost:9069/webterm/mcp` | ExHub webterm endpoint |
| `webterm_readback` | `"buffer"` | `"buffer"` refuses OCR/vision fallback |
| `webterm_timeout_s` | `60` | wait budget when `_timeout` is not set |
| `webterm_max_output_lines` | `5000` | output line cap (max 5000) |
| `webterm_chunk_size` | `2048` | bytes per base64 transfer chunk |
| `webterm_http_timeout_s` | `120` | HTTP timeout for attach/tabs |

## How it works

- `run_shell_command` wraps the command via pyinfra's
  `make_unix_command_for_host` (sudo/env/chdir/shell), then calls
  `webterm {action:"run", readback:"buffer"}`. The reply's `exit_code`,
  `source` and `--- output ---` body become the pyinfra result.
- `put_file` / `get_file` stream base64 chunks through the same shell path, so
  no single terminal command exceeds the paste window or xterm scrollback.
- A process-wide gevent lock plus `attach` before every transaction keeps
  parallel greenlets from interleaving in the shared browser tab.

## Copying local files

`files.put` / `files.template` work through the connector's chunked base64
`put_file` (one paste+run round trip per `webterm_chunk_size` bytes):

```sh
# examples/upload_env.py uploads configures/.env -> /opt/app/.env (mode 600)
pyinfra @webterm/prod-web-1 -y examples/upload_env.py
```

`src` is resolved relative to the directory `pyinfra` is invoked from. The
file's bytes pass through the browser terminal as base64 (visible in its
scrollback), so only upload secrets to a trusted session/tab.

## Limitations

- One browser terminal is serialized: deploy speed is bounded by the terminal
  round trip (~1 s per command/fact).
- A single `run` waits at most 600 s (`webterm_timeout_s` / `_timeout` are
  clamped to 5..600); split long commands or raise `webterm_timeout_s`.
- File transfers cost one round trip per `webterm_chunk_size` bytes; large
  files are slow over the terminal.
- Full-screen programs (alternate screen) are refused by `webterm`.
- Never echo secrets into the terminal (`env`/`printenv`/private keys):
  command text and output land in model context when driven by an agent.
