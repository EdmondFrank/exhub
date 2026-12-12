# PII Redaction (`Exhub.Redaction`)

In-band scrubbing of PII and secrets from everything ExHub forwards to a
language model. Modelled on nullclaw's `src/redaction.zig`, adapted to a
long-lived BEAM process with no single request pipeline.

## Layers

| Module | Role |
|--------|------|
| `Exhub.Redaction` | Scanner: detectors, placeholder formatting, request-body and message walking |
| `Exhub.Redaction.Store` | Supervised ETS table: HMAC interning + per-kind counters |
| `Exhub.Redaction.Scrub` | Boundary scrubbing: logs, provider errors, header masking |

## Detectors

| Kind | What matches |
|------|--------------|
| `TOKEN` | `key=value` / `"key": "value"` for `api_key`, `secret`, `token`, `password`, `pwd`, `private_key`, …, `Bearer <token>`, and prefix tokens (`sk-`, `xoxb-`, `ghp_`, `glpat-`, `AKIA…`, `pypi-`, `npm_`, `shpat_`, JWT) |
| `EMAIL` | Addresses outside `:email_allowlist` |
| `CARD` | 13–19 digit runs that pass a Luhn check |
| `PHONE` | `+`-prefixed international forms and `415-555-2671` / `(415) 555-2671` |
| `ID` | SSN-shaped `\d{3}-\d{2}-\d{4}` and label-anchored runs (`passport`, `ssn`, `national id`, …) |

Priority is `TOKEN > EMAIL > CARD > PHONE > ID`: the token pass runs first so a
credential inside a `password=` assignment becomes one `[TOKEN_n]` rather than
being partially redacted as something else.

## Placeholders

`[EMAIL_1]`, `[PHONE_2]`, `[CARD_3]`, `[ID_4]`, `[TOKEN_5]`.

Ids are interned by HMAC-SHA256 fingerprint under a random 32-byte key created
at boot (`Exhub.Redaction.Store.init/1`). The table stores fingerprints only,
never plaintext, and `:max_identity_entries` (default 1024) bounds it; new
identities past the cap collapse to `KIND_0` without growing the table.

Stability is **per VM boot** — enough for a conversation, since every turn in it
hits the same VM. A restart rotates the key, so the same value gets a new id.

Without the store (unit tests, a hot-reloaded VM before the child is attached)
`placeholder/2` falls back to six hex characters of the fingerprint, e.g.
`[EMAIL_9f3a2c]` — still stable, just less readable.

## Where it is wired

| Path | Hook |
|------|------|
| Reverse proxy (all provider routes) | `ProxyPlug.encode_body_with_model_transforms/2` — `maybe_redact/2` before model-name normalisation |
| `POST /v1/messages` | `router.ex` redacts `conn.body_params` before `AnthropicConverter.to_langchain/1` |
| `Exhub.Llm.Client.chat/2` (the `llm` MCP tools, sagents) | `redact_messages/1` after message building |
| `Exhub.Llm.Chain.execute|run|execute_with_schema` | `redact_messages/1` on the incoming message list |

Exempt by design:

- **FIM** (`Exhub.Fim.Client`) — completions are code from the user's own
  buffers; redacting them would corrupt the result.
- **`tool_calls` arguments** — machine-consumed JSON that must round-trip
  exactly. A tool that sends mail to a real address needs the real address.
- **`tools`, `model`, `response_format`, `tool_choice`** — structural fields.

## Escape hatch

`x-exhub-pii-redaction: off` on a proxied request forwards the body untouched.
This is the deliberate path for "draft an email to alice@corp.com": the model
cannot invent an address it never saw.

## Responses

Redaction is one-way. A model that echoes a placeholder shows the user
`[EMAIL_1]`, not the address. This is the same trade-off nullclaw makes in its
default mode; its opt-in reverse map (`record_originals`) is not implemented
here — the local consumer of these responses is the user's own editor, which
already has the plaintext in its buffer.

## Images

Content parts of type `image_url`/`file_url` are dropped when the URL carries
credentials (userinfo, or a query parameter named like `token`, `key`,
`signature`, …). Text parts are redacted in place.

## Scrubber (`Exhub.Redaction.Scrub`)

Boundary surfaces use the same token detectors with a different replacement:

- `scrub_secrets/2` → `[REDACTED:abcd]` (last four characters as a triage hint);
  `hint: false` gives the bare `[REDACTED]` for persisted surfaces.
- `scrub_headers/1` masks `authorization`, `x-api-key`, `cookie`, … to
  `***REDACTED***`.
- `scrub_error/2` scrubs then caps at 200 characters (provider errors can echo
  the whole prompt).

Wired into `ProxyPlug.log_response/2` and the `LLMChain.run` error logs.
`Exhub.Memory.SecretScan.redact/1` now delegates here with `hint: false`; its
`scan/1` write gate keeps its own label list.

## Configuration

```elixir
config :exhub, Exhub.Redaction,
  enabled: true,
  email: true,
  phone: true,
  card: true,
  id: true,
  tokens: true,
  max_identity_entries: 1024,
  drop_credentialed_image_urls: true,
  email_allowlist: ~w(example.com example.org example.net example test invalid localhost github.com)
```

`github.com` is allowlisted because `git@github.com` is a remote URL in code
and diffs, not personal data; remove it if GitHub addresses matter to you.

## Preview UI

`http://127.0.0.1:9070/` — a local page that runs the real code path, so what it
shows is what the proxy forwards (`Redaction.analyze/1` shares its match list
with `redact/1`; the body panel calls `redact_body/1` directly).

- **Text panel** — paste anything; each match is highlighted in place and listed
  with its kind, original value, placeholder and byte offsets. The
  `placeholders` / `boundary scrub` toggle switches between `[EMAIL_1]` and
  `[REDACTED:abcd]` so both treatments can be compared.
- **Request body panel** — paste a chat request; the redacted body is shown as
  JSON, with `tool_calls` left verbatim.
- **Config panel** — the effective `:exhub, Exhub.Redaction` settings and the
  store's identity count.

Served by `Exhub.Redaction.UiPlug` through `Exhub.Redaction.UiServer`, a
separate loopback listener rather than an `Exhub.Router` route: the main router
cannot be hot-reloaded while MCP SSE sessions hold its old code, so a route
added there only appears after a VM restart. The listener binds `127.0.0.1`
only — the page echoes back whatever is pasted into it. Disable with
`ui_enabled: false`, move it with `ui_port`.

## Vault value masking (`Exhub.Redaction.Vault`)

The detectors above know token *shapes*; they cannot recognise a key whose
format they do not model. `Exhub.Redaction.Vault` closes that gap by masking the
actual values stored in `SecretVault` — a port of envless's redactor.

- **Match by value, not shape.** Every secret in the vault is an entry; a
  response that contains one is rewritten to `[REDACTED:KEY]`. Values shorter
  than `min_secret_len` are ignored so a username or short password cannot
  rewrite ordinary output; keys listed in `exclude_keys` are never masked. A
  vault can mix credentials with identifiers, so a value equal to the OS user,
  login name or home-directory basename (a password that *is* the login name)
  is also skipped — masking it would rewrite every path and hostname.
- **Longest-first, one pass.** Entries are sorted longest-value-first, so a
  secret that contains another is masked whole, and two placeholders can never
  overlap. The placeholder does not contain the value, so masking is idempotent.
- **Term-level, not JSON-level.** The mask walks the decoded tool result, so a
  secret is matched against its raw bytes even when JSON would escape it. Map
  keys are preserved and `image`/`audio` content parts are skipped so base64
  payloads are never corrupted.
- **Where it runs.** At the two `tools/call` exits:
  `Exhub.MCP.ConcurrentToolDispatcher` (every `/…/mcp` endpoint and `/mcp-hub`)
  and `Exhub.MCP.Hub.ProxyPlug` (virtual `/:group/mcp` routes). Error messages
  are masked too.
- **Cache.** Entries live in `:persistent_term`, rebuilt at boot
  (`Exhub.Application.load_secrets/0`) and on
  `Exhub.Router.Config.reload_from_scr/0`, so a response pays one lookup, not a
  vault decrypt, and a rotated value is masked by its new bytes.

```elixir
config :exhub, Exhub.Redaction.Vault,
  enabled: true,
  min_secret_len: 12,
  exclude_keys: []
```

Known gaps: a batched JSON-RPC request (list body) bypasses the dispatcher, and
non-`tools/call` methods (`resources/read`, `prompts/get`) are built inside the
Anubis session without a maskable boundary. Both are rare for the clients this
server serves.

## Limits

A text scanner, not a DLP engine or an OCR pipeline. It does not see PII inside
images, EXIF, binaries, or opaque tool results, and an unsupported document
format passes through unless another tool extracts it as text first. It also
makes the model unable to validate or compare a redacted value — "is this a
valid card number?" cannot be answered once the number is `[CARD_1]`.

## Tests

- `test/exhub/redaction_test.exs` — detectors, false positives, idempotence,
  body/message walking, credentialed image URLs.
- `test/exhub/redaction/store_test.exs` — stable ids, per-kind separation,
  bound behaviour, key rotation.
- `test/exhub/redaction/scrub_test.exs` — hint format, headers, error cap.
- `test/exhub/proxy_plug_redaction_test.exs` — the proxy body path, the
  `x-exhub-pii-redaction: off` header, and byte-identical clean bodies.
- `test/exhub/redaction/vault_test.exs` — vault-value masking: longest-first,
  minimum length, idempotence, image/audio skip, exclusion.
- `test/exhub/mcp/concurrent_tool_dispatcher_test.exs` — a tool result carrying
  a stored value leaves the dispatcher as `[REDACTED:KEY]`.