# AGENTS.md

Guidance for AI agents working on this repository.

## Running tests

### The reliable way (unit tests)

Most ExUnit tests in this repo do **not** need the ExHub application booted.
Run them with `--no-start` to skip app boot:

```sh
MIX_ENV=test mix test --no-start test/exhub/router/                  # a directory
MIX_ENV=test mix test --no-start test/exhub/proxy_plug_stream_test.exs
MIX_ENV=test mix test --no-start test/exhub/router/ test/exhub/mcp/encoding_test.exs
```

> **⚠️ Set `MIX_ENV=test` explicitly.** The agent shell here (Emacs launches the
> dev/prod release from it) exports `MIX_ENV=prod`, and `mix test` does **not**
> override an already-set `MIX_ENV`. Plain `mix test` therefore loads
> `config/prod.exs`, so the Smart Decide gates (`CostGuard`, `SecretGuard`,
> `ProxyEnv`, `WorkingDir`) stay enabled — the tests then make real model calls
> instead of running against `config/test.exs` (`enabled: false`) and can behave
> differently. Use `MIX_ENV=test mix test …`.

Prefer targeted file/directory runs. **Avoid plain `mix test --no-start`
(full suite)**: most tests pass, but a graceful-restart path schedules
`:init.stop/0` (3s) which halts the VM before the final summary prints, so the
run never reports a clean "Finished in …" line.

### Why not plain `mix test`?

Plain `mix test` boots the ExHub application first. In the current local
environment that boot **crashes**, so plain `mix test` exits with an error
before reliably running tests:

- `Application exhub exited: ... failed to start child:
  {:ranch_listener_sup, Exhub.Router.HTTP}` — the HTTP listener fails to start
  (typically a port conflict with a running dev instance).
- An external `skillport` MCP subprocess (Python/FastMCP) crashes with a
  `BrokenPipeError` and pollutes the output.

This is pre-existing local environment noise, unrelated to code changes. If your
change causes a test failure, reproduce it with `mix test --no-start <that
file>` rather than reasoning from a plain `mix test` error.

### Caveats

- Tests that exercise app-supervised servers/endpoints (e.g. desktop tool tests,
  restart/hot-reload, brain integration) may require the app booted and can fail
  in this environment for the same reasons — not because of your change.
  `graceful_restart_test.exs` itself is pure; the `:init.stop/0` comes from
  elsewhere during a full run.
- `test/test_helper.exs` configures `ExUnit.configure(exclude: [:e2e_ssh])` —
  SSH e2e tests are excluded by default.
- `config/test.exs` sets `config :exhub, :port, 0` (random port) to avoid
  conflicts with a running dev instance.
- Expect output noise: `[TokenUsage] TokenUsageStore not available, skipping
  tracking` warnings and the skillport MCP banner. All normal.

## Compile & style checks

```sh
mix compile --force --warnings-as-errors   # project compiles warning-clean
mix format <changed files>                 # format only what you touched
```

Note: `mix format --check-formatted` (repo-wide) currently fails on one
pre-existing unformatted file: `lib/exhub/mcp/brain/search/policy.ex`. Don't
chase it; format only the files you changed.

## Operating the running prod release (zero-downtime deploy)

A **prod release is usually already running** on port 9069 (binary at
`_build/prod/rel/exhub/bin/exhub`). It is started **detached** by Emacs's
process manager (`my-exhub-process.el` in `~/.emacs.d/lisp/local/`) with
`bin/exhub daemon` — the release's own `--pipe-to`/run_erl detach — so the VM
is reparented to launchd and **outlives the editor that started it**. Emacs
owns only the client half (the `/exhub` WebSocket): a new Emacs reuses whatever
answers on 9069, and `C-x C-c` leaves the VM running.

- Log: `_build/prod/rel/exhub/tmp/log/erlang.log.N` (newest file wins; run_erl
  rotates it, `tmp/log/run_erl.log` records launches). There is no `*exhub*`
  buffer any more — that was the child process's stdout before the switch.
- Backend control from Emacs: `M-x my/exhub-status`, `my/exhub-restart`,
  `my/exhub-stop`, `my/exhub-open-log` (they confirm before dropping traffic).
  Shell equivalents: `bin/exhub pid` and `bin/exhub stop`; never a raw `kill`
  of the beam process.
- `bin/exhub start` still works for a throwaway foreground instance, but it
  cannot coexist with the daemon (same node name and port).

> **⚠️ Never restart or stop the running VM** — no `exhub_restart` tool calls,
> no `bin/exhub stop`, no killing the beam process, unless the user explicitly
> asks for it (`my/exhub-restart` is the deliberate, confirmed exception).
> All local AI tooling LLM API traffic is forwarded through ExHub's upstream
> proxy (`proxy_plug.ex`); a restart cuts off in-flight model requests,
> including your own session's.

### Build a new prod release

```sh
MIX_ENV=prod mix release --overwrite
# Output: _build/prod/rel/exhub   (verify: bin/exhub version → "exhub 0.1.0")
```

`runtime.exs` is evaluated at VM boot (SecretVault), not at build time, so
assembling the release needs no `SECRET_VAULT_PASSWORD`.

### Apply code changes without downtime

`Exhub.HotReload.reload/0` scans the running release's ebin dir
(`_build/prod/rel/exhub/lib/exhub-<vsn>/ebin`) and soft-purges + reloads every
`:exhub` module. In-flight requests finish on old code; new requests use new
code immediately.

1. Edit code, then `MIX_ENV=prod mix release --overwrite` (fresh beams land in
   the release ebin).
2. Trigger reload (either works):
   - MCP hub upstream `exhub` → tool `exhub_hot_reload` (no params), or
   - RPC: `_build/prod/rel/exhub/bin/exhub rpc "Exhub.HotReload.reload_and_summarize()"`
3. Rotate secrets without downtime: tool `exhub_reload_keys`, or
   `bin/exhub rpc "Exhub.Router.Config.reload_from_scr()"`.
4. Verify with `exhub_get_status` / `exhub_get_version` or
   `curl localhost:9069`.
5. Reloading `ClientManager` itself is the one case that needs care:
   `Exhub.HotReload.reload/0` does `:code.soft_purge/1` + `:code.load_abs/1`, and
   the load fails with `:not_purged` while any process still runs that module's
   *old* code — surfaced as a `✗ Exhub.MCP.Hub.ClientManager` line and a non-zero
   `errors` count, with the module keeping its old code. A hub tool call used to
   hold `ClientManager.handle_call/3` on the stack for its whole duration, so a
   reload triggered *by* a hub tool call could not reload `ClientManager`. Built-in
   calls now execute in `Task`s (see "Tool-Call Dispatch" in
   `docs/modules/mcp-hub.md`), so the GenServer is idle between calls and this no
   longer bites; keep the detach trick for emergencies:
   `nohup sh -c 'sleep 5; bin/exhub rpc "IO.puts(Exhub.HotReload.reload_and_summarize())"' > /tmp/exhub_reload.log 2>&1 &`
   then read `/tmp/exhub_reload.log` (expect `N reloaded, 0 errors`).

### Activating new supervision-tree children without restart

Hot reload only swaps BEAM code. A **new** child added to the supervision tree
in `application.ex` will NOT be started in the running VM — and starting it
via plain RPC (`bin/exhub rpc 'MyModule.start_link()'`) fails silently later:
the new process is *linked* to the transient RPC evaluator, so it gets killed
when the RPC session disconnects (verified the hard way).

Zero-downtime recipe for new modules (verified with `Exhub.BrainIndexRefresh`,
a Quantum scheduler added to the tree):

```sh
# 1) Inject runtime config if the module needs config.exs settings —
#    release sys.config is only read at VM boot; the running VM still
#    has the old one.
bin/exhub rpc 'Application.put_env(:exhub, MyNewModule, jobs: [...])'

# 2) Attach the child spec to the permanent supervisor. It survives
#    because Exhub.Supervisor is permanent.
bin/exhub rpc 'Supervisor.start_child(Exhub.Supervisor, MyNewModule)'

# 3) Verify processes are alive and registered.
bin/exhub rpc 'IO.inspect(Process.whereis(MyNewModule))'
```

- Only needed for modules that must run as part of the supervision tree
  (GenServers, Quantum schedulers, stores…). Pure code changes need nothing
  beyond step 2 of the deploy flow above.
- After the next full VM restart, the `application.ex` child spec takes over
  naturally — no manual step remains.

### Hot-reloading Elisp frontends (no Emacs restart)

The elisp side (`blink-search-exhub.el`, `exhub.el`) has its own analogue of
`Exhub.HotReload.reload/0`: re-evaluating the file redefines `defun`s and
`defmacro`s in place, so the next call uses the new code without restarting
Emacs.

From the agent shell (works because the running Emacs has `(server-start)`):

```sh
emacsclient -e '(load-file "~/.emacs.d/site-lisp/exhub/blink-search-exhub.el")'
```

Inside Emacs: `M-x load-file RET blink-search-exhub.el`, or `M-x eval-buffer`
in the file's buffer.

Caveats:

- `defvar`/`defcustom` keep their current values on reload — changed defaults
  do NOT apply until you set them manually or restart Emacs.
- Same for keymaps: `blink-search-exhub-mode-map` is defined with `defvar`, so
  keymap edits are ignored while the variable is bound. Force them with
  `emacsclient -e '(makunbound (quote blink-search-exhub-mode-map))'` before
  reloading.
- Top-level `add-to-list` calls are idempotent — repeated reloads are safe.
- Reload only adds/redefines: DELETED functions remain defined until restart
  (`fmakunbound`/`makunbound` them explicitly if they must go away).
- An active blink-search session holds closures over old definitions; quit it
  (`C-g`) and start a fresh search after reloading.

### Self-management MCP tools (upstream server `exhub`, route `/exhub/mcp`)

| Tool | Safe? | Purpose |
|------|-------|---------|
| `exhub_hot_reload` | ✅ zero-downtime | Reload compiled BEAM modules |
| `exhub_reload_keys` | ✅ zero-downtime | Re-read API keys from SecretVault |
| `exhub_get_status` / `exhub_get_version` | ✅ read-only | VM stats / versions |
| `exhub_restart` (soft/hard) | ⛔ do not use | Restarts the VM; kills proxied LLM traffic |

### Observing service logs

The backend runs detached, so its output is a file, not a buffer. The newest
channel is the most recently modified `erlang.log.*`:

```sh
LOG=$(ls -t _build/prod/rel/exhub/tmp/log/erlang.log.* | head -1)
tail -n 50 "$LOG"
```

`M-x my/exhub-open-log` opens it with `auto-revert-tail-mode`. The file rotates
(`erlang.log.1`, `.2`, …) and carries ANSI escapes; `run_erl.log` beside it
records each launch. Emacs buffers still worth reading: `*exhub-reload*` and
`*exhub-release*` (build output), `*Messages*`, and ` *exhub-daemon*` (the
short-lived launcher's stdout). Use `emacs_list_buffers` to discover them.

### Known issue: the Exile error path logs the child's whole environment

When an Exile-managed process is killed you get
`GenServer … terminating ** (stop) :kill_timeout`, often preceded by
`[exile] failed to send signal: No such process`. That `:error` log line inspects
`%Exile.Process.State{}`, whose `env:` field carries the child's **full
environment** — `SECRET_VAULT_PASSWORD`, `COTP_PASS` and the provider API keys —
into the backend log (`tmp/log/erlang.log.N`). So:

- treat that log (and anything derived from it) as **sensitive** when sharing
  it; and
- prefer the `desktop__start_process` tool over a shell `&`/`nohup` background
  job — backgrounding a command inside `execute_command` is a reliable way to
  trigger that kill path (`start_process` returns immediately and leaves nothing
  for the exit sequence to reap).

## Test layout

- `test/exhub/` — module-level unit tests mirroring `lib/exhub/` structure
  (e.g. `test/exhub/router/` ↔ `lib/exhub/router/`, plus MCP tool tests under
  `test/exhub/mcp/`).
- `test/exhub/*_test.exs` at the top level for cross-module behavior
  (e.g. `proxy_plug_stream_test.exs`, `graceful_restart_test.exs`).
- New tests typically use `use ExUnit.Case, async: true` and avoid booting the
  app; prefer pure functions over side-effectful setup.