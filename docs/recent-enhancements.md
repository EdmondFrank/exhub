# Recent Enhancements

## FIM — MoArk Default Switched to Qwen3.5-4B

- **Change**: the `moark` FIM provider now defaults to `Qwen3.5-4B` (was `MiniCPM5-2B`), in both `Exhub.Fim.Client` and `exhub-fim-moark-options`.
- **Benchmark** (`FIM_BENCH_MODEL` support added to `bench/fim_bench.exs`): on the 14-case code bench `complete` scored Qwen 13/14 useful vs MiniCPM 12/14 (both 0 echo/double-indent/dedent/fence), avg 936ms vs 720ms; on 5 agent-shell prose prompts Qwen produced coherent continuations (`please help` → `with that task.`, `problem is in the` → `code.`) while MiniCPM produced `me` / `thinking.`. Qwen fixed `elixir-map-field`; both miss `elixir-map-update`.
- **Sanitizer hardening**: `strip_markdown_emphasis/1` removes markdown bold wrapped around every token (Qwen's `[**x** **for** **x** **in** **nums**]` artefact) only when two or more `**token**` pairs are present, leaving `2 ** 3` intact.
- **Prose candidate diversity**: prose variants use a wider temperature spread (0.5 / 0.75 / 1.0) than code (0.2 / 0.4 / 0.6 … 0.8) so parallel prose candidates differ.
- **Modified Files**:
  - `lib/exhub/fim/client.ex` — default model, prose temperature spread, `strip_markdown_emphasis/1`
  - `exhub-fim.el` — `exhub-fim-moark-options` model and labels
  - `test/exhub/fim/client_test.exs` — model assertions, prose temperature, markdown emphasis
  - `bench/fim_bench.exs` — `FIM_BENCH_MODEL` override and model in report
  - `docs/modules/fim.md` — MoArk default/default-switch notes

---


## exhub-translate — Posframe Sized and Wrapped

- **Change**: `exhub-translate-posframe` no longer passes the translation as posframe `:string`, which is measured as one long line and produced a frame as wide as the text. The text now goes into the buffer with `word-wrap'` on, and the frame is shown at an explicit width/height.
- **Sizing**: width hugs the longest line, clamped by `exhub-translate-posframe-min-width` (24) and `exhub-translate-posframe-max-width` (80). Height is **measured by posframe** (`:max-height`, never `:height`): an arithmetic `string-width` estimate undercounted word-heavy text (11 computed vs 14 rendered for the same paragraph) because `word-wrap` breaks at word boundaries, and the extra lines were cut off.
- **Overflow**: text taller than `exhub-translate-posframe-max-height` (80 lines, also capped to the parent frame) is shown in the `*Translation Results*` window instead of the frame — a child frame cannot scroll, so it would otherwise be silently clipped. Detected by comparing the posframe window's `window-end` with the end of the text; a very long translation skips the show-and-check round trip entirely.
- **Verified in the running Emacs**: short CJK → 24×1; 161-column English → 80×3; 40 long words → 80×14 with `window-end` = `point-max` (was 80×11, clipped); 5892-character CJK → no frame, window shown.
- **Modified Files**:
  - `exhub-translate.el` — `exhub-translate-posframe-min-width`, `-max-width`, `-max-height`, `exhub-translate-posframe-width/1`, `-lines/2`, `-max-lines/0`, `exhub-translate-posframe--clipped-p/2`, rewritten `exhub-translate-show-translation-posframe/1`
  - `docs/modules/translate.md` — posframe behavior documented

---

## exhub-translate — Immersive-Translate-Style Prompts

- **Change**: `Exhub.Llm.Translate` prompts rewritten after Immersive Translate's public "AI Expert" prompt format (`immersive-translate/prompts`): the model is now addressed as a *native translator of the target language*, followed by a numbered rule list instead of the previous single-sentence role.
- **Rules**: output only the translation (no preamble, notes, quotes, or code fences); preserve code, identifiers, paths, URLs, numbers, and format placeholders (`%s`, `{:ok, _}`, `${VAR}`); keep Markdown/HTML/org markup and translate only the prose; keep library/product/command names; preserve structure and sentence count; idiomatic rather than word-for-word; return the text unchanged when already in the target language.
- **Language names**: `language_name/1` maps the codes the frontend sends (`ZH`, `zh-CN`, `zh_TW`, `EN`, …) to names (`Simplified Chinese`, `Traditional Chinese`, `English`), so the prompt names the target instead of echoing a code. Unknown values pass through, blanks default to English.
- **Delimiter**: the payload is wrapped in `<<<`/`>>>` rather than a Markdown code fence, and the closing delimiter ends the prompt — HY-MT3-7B is a 7B MT model and echoes any trailing instruction (`>>>` plus "following the translation rules" in the output).
- **Language pin**: `source_language/1` detects the input's script (Han/kana/Hangul) so `fix_grammar` states "The text is in Chinese — keep the answer in Chinese"; unpinned, the model answered an already-correct Chinese sentence in Japanese. The grammar input is delimited, not quoted, because a quoted input comes back wrapped in quotes.
- **Context hint**: a `## Context` section carries the buffer name (`.rs` vs `.md` vs `*git-commit*`), the Emacs analogue of Immersive Translate's page-title/summary hint, wired from the buffer name the translate handler already receives. Ignored when blank.
- **Fix grammar**: same format against editing rules — smallest change, no rewrite/paraphrase/shorten, code and placeholders intact, original language, unchanged output when already correct.
- **Modified Files**:
  - `lib/llm/translate.ex` — `system_prompt_for/1`, `user_prompt_for/3`, `fix_grammar_system_prompt/0`, `language_name/1`, `context_section/1`
  - `lib/exhub/response_handlers/exhub_translate.ex` — passes `context: buffer_name`
  - `test/exhub/llm/translate_test.exs` — prompt/`language_name` coverage (19 tests)
  - `docs/modules/translate.md` — "Prompt Design" section

---

## exhub-translate — HY-MT3-7B Default (was HY-MT2-30B-A3B)

- **Change**: `:exhub, :translate_llm` now defaults to `openai/HY-MT3-7B` (Tencent Hunyuan MT3 7B on Moark, served over `/v1/chat/completions`); it drives both `exhub-translate-*` and `exhub-translate-fix-grammar`.
- **Id casing**: `HY-MT3-7B` is listed in `giteeai_models/0` under the capitalised id that `GET https://api.moark.com/v1/models` reports, matching the `GLM-5.3-Flash` precedent — the token pool compares ids exactly, so a lowercase spelling would silently fall back to the non-pooled key.
- **Compatibility**: `hy-mt2-30b-a3b` stays in the model list so an existing `EXHUB_TRANSLATE_LLM=openai/hy-mt2-30b-a3b` override keeps resolving instead of falling back to the default LLM.
- **Modified Files**:
  - `config/config.exs` — `:translate_llm` default
  - `lib/exhub/llm_models.ex` — `HY-MT3-7B` in `giteeai_models/0`
  - `priv/llm_models.default.json` — mirror synced
  - `test/exhub/llm_models_test.exs` — verbatim-id coverage
  - `docs/modules/translate.md` — default documented

---

## Redaction — In-Band PII Scrubbing for LLM Traffic

- **Feature**: `Exhub.Redaction` scrubs PII and secrets from every prompt that leaves the machine — emails, `+`-prefixed and local phone numbers, Luhn-valid card numbers, SSN/passport runs, and token shapes (`key=value`, `Bearer`, `sk-`/`ghp_`/`glpat-`/`AKIA…`) — replacing each with a stable numbered placeholder (`[EMAIL_1]`, `[CARD_2]`). Modelled on nullclaw's `redaction.zig`.
- **Wiring**: `ProxyPlug.encode_body_with_model_transforms/2` (all provider proxy routes), `POST /v1/messages`, `Exhub.Llm.Client.chat/2` (the `llm` MCP tools and sagents), and `Exhub.Llm.Chain`'s execute/run/schema paths — the three forward paths that existed, since ExHub has no single request pipeline.
- **Identity**: `Exhub.Redaction.Store` (supervised, ETS) interns placeholders by HMAC-SHA256 fingerprint under a random per-boot key; fingerprints only, never plaintext, bounded by `:max_identity_entries` with `KIND_0` overflow. Without the store, placeholders fall back to a six-hex digest.
- **Boundaries**: `Exhub.Redaction.Scrub` replaces tokens with `[REDACTED:abcd]` (hint format) in `ProxyPlug.log_response/2` and the `LLMChain.run` error logs, masks credential headers, and caps provider errors at 200 chars. `Memory.SecretScan.redact/1` delegates to it with `hint: false` — memory notes are persisted and promotable, so no credential characters may survive.
- **Exempt**: FIM completions (code), `tool_calls` arguments (must round-trip), and structural fields (`model`, `tools`, `response_format`). Remote image/file parts whose URL carries userinfo or a credential-ish query parameter are dropped.
- **Escape hatch**: `x-exhub-pii-redaction: off` on a proxied request forwards the body untouched — needed when the model must see the real address, which a placeholder can never supply.
- **Config**: `:exhub, Exhub.Redaction` (`enabled`, per-detector switches, `max_identity_entries`, `email_allowlist`, `drop_credentialed_image_urls`). The allowlist defaults to RFC 2606 dev domains plus `github.com`, so `git@github.com` in diffs is untouched.
- **Preview UI**: `http://127.0.0.1:9070/` (`Exhub.Redaction.UiPlug` on its own loopback listener) highlights matches in place, lists kind/value/placeholder/offsets, toggles between numbered placeholders and boundary scrubbing, and previews `redact_body/1` on a pasted request — using `analyze/1`, which shares its match list with `redact/1`, so the page cannot disagree with the forwarding path. A separate listener because `Exhub.Router` cannot be hot-reloaded while MCP SSE sessions hold its old code.
- **Modified Files**:
  - `lib/exhub/redaction.ex`, `lib/exhub/redaction/store.ex`, `lib/exhub/redaction/scrub.ex` — new
  - `lib/exhub/redaction/view.ex`, `lib/exhub/redaction/ui_plug.ex`, `lib/exhub/redaction/ui_server.ex` — new preview UI
  - `lib/exhub/proxy_plug.ex` — `maybe_redact/2`, header opt-out, log/error scrubbing
  - `lib/exhub/router.ex` — redact `/v1/messages` body
  - `lib/llm/client.ex`, `lib/llm/chain.ex` — redact messages on the direct-provider paths
  - `lib/exhub/memory/secret_scan.ex` — `redact/1` delegates to `Scrub`
  - `lib/exhub/application.ex` — supervise `Exhub.Redaction.Store`
  - `config/config.exs` — `:exhub, Exhub.Redaction` block
  - `docs/modules/redaction.md` — new
  - `test/exhub/redaction_test.exs`, `test/exhub/redaction/store_test.exs`, `test/exhub/redaction/scrub_test.exs`, `test/exhub/proxy_plug_redaction_test.exs` — new

---

## FIM — MoArk MiniCPM5-2B Provider (new default)

- **Feature**: new `moark` FIM provider, `MiniCPM5-2B` on MoArk (`https://api.moark.com/v1`), and it is now the default `exhub-fim-provider`.
- **Constraint**: MoArk answers `400 暂不支持该接口` on `/v1/completions` for every model (verified with the production token for `MiniCPM5-2B`, `Qwen3-Coder-Flash`, `Kimi-K2.7-Code`, `DeepSeek-V4-Flash`), so the provider is chat-style: `Exhub.Fim.Client` posts the language/tab comment and before/after-cursor context as two messages to `/v1/chat/completions`, with `chat_template_kwargs.enable_thinking: false` (without it the model streams only `reasoning` and no `content`) and a system prompt asking for raw code only.
- **Provider styles**: `Exhub.Fim.Client` providers now carry `style` (`:completions` for the existing prompt/suffix FIM providers, `:chat` for MoArk); `request_body/2` builds the matching body and the SSE parser already handles `choices[0].delta.content`.
- **Key**: resolved server-side from `:exhub, :giteeai_api_key` (SecretVault `gitee_api_key`), then `GITEEAI_API_KEY`; `exhub-fim--moark-available-p` treats a connected ExHub WebSocket as sufficient.
- **Config**: `exhub-fim-moark-options` (model/endpoint/style) can override the defaults; `:style` accepts `"completions"` for a FIM endpoint that really does take `prompt`/`suffix`.
- **Completion quality (prompt rework)**: the chat prompt is now a **prefilled assistant turn** — `system` (code completion engine), `user` (language comment plus the text after the cursor), `assistant` (the file up to the cursor, last 2000 chars on a line boundary) — with `chat_template_kwargs.add_generation_prompt: false`. That flag is the fix for the meaningless suggestions: with the default `true` the template closes the assistant turn, so MiniCPM5-2B started a new turn and rewrote or echoed the surrounding code, including the old `<contextAfterCursor>` markers (which no longer appear in the prompt). `max_tokens: 96` keeps candidates short.
- **Completion cleanup**: `Exhub.Fim.Client.sanitize_completion/2` drops tool calls, markdown fences and prompt artefacts, strips the longest prefill suffix the model restarted (`… do` + `do\n …` becomes `\n …`), keeps leading newlines/indentation and trims trailing whitespace. `exhub-fim--remove-spaces` now preserves leading whitespace for the same reason: `string-trim` used to strip a candidate's leading newline, gluing continuations onto the current line.
- **Modified Files**:
  - `lib/exhub/fim/client.ex` — `moark` provider, `style`, `request_body/2`, prefilled chat prompt, `sanitize_completion/2`
  - `exhub-fim.el` — `exhub-fim-moark-options`, `-available-p`, `-complete`, default provider, configure-provider entry, leading-whitespace-preserving normalisation
  - `test/exhub/fim/client_test.exs` — defaults, style, key resolution, body shape, prefill truncation, cleanup, reasoning-only chunk
  - `docs/modules/fim.md` — MoArk section

---

## Router — MiniMax M4

- **Feature**: added MiniMax M4 (2.74T total / 66B active parameters, 1M-token context, native multimodal) to the direct MiniMax open-platform route (`https://api.minimax.cn/v1`).
- **Routing**: `minimax-m4` is a member of `@minimax_models`, so `provider_for_model/1` selects `:minimaxi`, `/llms` discovery and `known_model?/1` include it, and `get_anthropic_target/1` resolves it to the MiniMax Anthropic-compatible endpoint.
- **Upstream id**: `@minimax_model_aliases` rewrites `minimax-m4` → `MiniMax-M4` before forwarding (the proxy applies `resolve_model_alias/1` on the base model).
- **Modified Files**:
  - `lib/exhub/llm_models.ex` — `minimax-m4` in `minimax_models/0`
  - `lib/exhub/router/config.ex` — `minimax-m4` alias + doctest
  - `priv/llm_models.default.json` — mirror synced
  - `test/exhub/llm_models_test.exs`, `test/exhub/router/config_test.exs` — coverage

---

## Brain — Agent-Friendly Search Bounds + `brain_read_note`

- **Feature**: `brain_search_vault` responses are now bounded and self-describing. New params `limit` (final notes; default policy `top_n`, else 8), `snippets_per_note` (matching lines shown per note, default 3), and `format` (`"text"` default, `"json"`, `"toon"`). The response reports the untruncated pool (`total_candidates`), `selected`, `returned` and `truncated`, and text output says `Showing X of Y ranked note(s)` plus `… +N more match(es)` per note. Previously a single search could return 59–104 KB of matching lines.
- **New tool**: `brain_read_note` reads a note or one Markdown `heading` section with line-numbered output, `offset`/`limit` pagination, a `max_chars` budget, optional backlink count, and `text`/`json`/`toon` output — closing the search → read loop inside the Brain server.
- **Fix**: `policy` was read by `SearchVault.execute/2` but absent from the tool schema, so Peri's strict validation silently dropped it (verified: `policy: "filename"` and inline `top_n: 3` returned identical results). The field now accepts a policy name or an inline map.
- **Fix**: an explicit `semantic: false` could not override a policy's `:auto`/`:on`; the schema default `false` also made the param indistinguishable from absent. Absent now follows the policy, and an explicit `false` disables semantic search.
- **Behavior**: the Smart Decide relevance filter (one System One call per candidate) no longer runs by default on single-word and `tag:` queries — only on conversational queries (4+ words); `filter: true`/`false` forces it.
- **Tests**: `test/exhub/mcp/tools/brain/read_note_test.exs`; new cases in `search_vault_test.exs` (policy schema, filename policy, limit truncation, snippet cap, JSON envelope) and `search_vault_filter_test.exs` (default conversational-only filtering).
- **Modified Files**:
  - `lib/exhub/mcp/tools/brain/search_vault.ex` — schema (`policy`, `limit`, `snippets_per_note`, `format`), bounded rendering, JSON/TOON envelope, filter default
  - `lib/exhub/mcp/tools/brain/read_note.ex` — new tool
  - `lib/exhub/mcp/brain_server.ex` — registers `brain_read_note`
  - `docs/modules/brain.md` — parameters, response format, new tool section

---

## MCP Gateway — a `tools/call` Is Answered on Its Own POST Connection

- **Fix**: `Exhub.MCP.ConcurrentToolDispatcher` pushed a `tools/call` response onto the session's standalone GET SSE stream and acknowledged the POST with `202 Accepted {}` whenever such a stream was attached. Per MCP Streamable HTTP a request must be answered on the stream that carried it — `202` is only legal for notifications and responses — and clients that keep a GET stream open, pi-mcp (`@earendil-works/pi-mcp`) among them, treat `202` for a request as a fatal transport error and drop the response that arrives on GET. In practice ~67% of nested tool calls failed on such a client, drifting per server with "is the GET stream up at call time?". The dispatcher now always writes `200` + `application/json` back on the POST connection; nothing is diverted to the GET stream, which carries only keepalives and server-initiated messages. Anubis' own plug already behaved this way for non-`tools/call` requests.
- **Fix**: `brain_search_vault` rejected an integer `min_score` (`expected type of :float received 0`) even though its published schema says `number` and JSON cannot distinguish `0` from `0.0`. The field is now `{:either, {:float, :integer}}`, the same pattern `image_gen`/`i2i` use for `guidance_scale`.
- **Tests**: `test/exhub/mcp/concurrent_tool_dispatcher_test.exs` — with a fake SSE handler registered for the session, a `tools/call` still answers on the POST and the handler receives nothing; `search_vault_test.exs` gains an integer-`min_score` validation case.
- **Modified Files**:
  - `lib/exhub/mcp/concurrent_tool_dispatcher.ex` — response transport documented in the moduledoc, SSE-divert branch removed
  - `lib/exhub/mcp/tools/brain/search_vault.ex` — `min_score` field type
  - `docs/modules/mcp-hub.md` — response step of "Concurrent Tool Dispatch"
  - `test/exhub/mcp/concurrent_tool_dispatcher_test.exs`, `test/exhub/mcp/tools/brain/search_vault_test.exs`

---

## exhub-file — EWW Preview Without Switching Buffers

- **Feature**: the EWW preview (`exhub-preview-markdown-in-eww`, `C-c C-v`, `C-u M-x exhub-preview-markdown`, the non-posframe fallback, and `exhub-markdown-preview-use-posframe` = nil) no longer calls `switch-to-buffer`. It goes through `display-buffer` with an action chosen by the new `exhub-markdown-preview-eww-display` option — `side-window` (default, right side window, 45% wide), `bottom` (full-width window at the bottom, 40% high), `popup` (split below the selected window), `switch` (historical behavior). The buffer you are editing keeps the selected window in every mode but `switch`.
- **Reuse**: the preview buffer is no longer killed and recreated; an existing window showing `*eww-<buffer>*` is reused, so previewing again updates the visible preview instead of splitting the frame a second time or leaving a stale buffer behind.
- **Sizing**: the buffer is displayed *before* it is rendered, and `shr-width` is bound to the preview window's width, so text wraps and Mermaid images scale to the side window instead of to the wider selected window.
- **Quit**: `q` in the preview buffer runs `exhub-markdown-preview-quit-eww`, which deletes the preview windows and buries the buffer. If `display-buffer` cannot find or make a window (e.g. `popup` mode with split thresholds the frame cannot satisfy), the preview falls back to `switch-to-buffer` rather than staying invisible.
- **Modified Files**:
  - `exhub-file.el` — new `exhub-markdown-preview-eww-display` defcustom, `exhub-markdown-preview-eww-buffer`, `exhub-markdown-preview--eww-display-action`, `exhub-markdown-preview-quit-eww`, rewritten `exhub-file-show-with-eww-casual`
  - `docs/modules/file.md` — EWW display behavior, `q` key, new customization row

---

## exhub-file — Posframe Markdown/Mermaid Preview with Region Support

- **Feature**: `exhub-preview-markdown` now previews the **active region** when there is one (whole buffer otherwise) and shows the result in a **posframe near point** instead of switching to an EWW buffer. The frame closes on the next key press; `exhub-preview-markdown-in-eww` (or `C-u M-x exhub-preview-markdown`) keeps the old dedicated-EWW-buffer behavior, and the posframe path also falls back to it when posframe cannot work (terminal Emacs) or when `exhub-markdown-preview-use-posframe` is nil.
- **Sizing**: the frame is sized from the rendered content, not left to `posframe-show`'s fitting — text is re-wrapped to `exhub-markdown-preview-posframe-width` (84) and images count toward the width/height in character cells, so a Mermaid diagram gets the rows it needs. `exhub-markdown-preview-posframe-max-height` (0.7) caps the height.
- **Image clamping**: `shr-rescale-image` only scales images when their buffer already has a window, so a buffer rendered ahead of the posframe kept the natural SVG size (a 12-node `flowchart LR` was 1448 px in a ~590 px frame, i.e. clipped). `exhub-markdown-preview--clamp-images` now rewrites each embedded image with `:max-width`/`:max-height` limits before display; small diagrams keep their natural size.
- **No Elixir change**: `Exhub.ResponseHandlers.ExhubFile` already renders fences server-side and returns base64 SVG, so both preview targets share the same Markdown pipeline.
- **Modified Files**:
  - `exhub-file.el` — region-aware `exhub-preview-markdown`, `exhub-preview-markdown-in-eww`, `exhub-file-show-with-posframe`, `exhub-markdown-preview-{content,--render,--clamp-images,--line-metrics,--posframe-max-height,hide-posframe,quit-on-key}`, three new defcustoms
  - `docs/modules/file.md` — usage, customization table, Mermaid/posframe caveats

---

## Gitee AI Token Pool — Faithful Context Estimate & Decision Logging

- **Fix**: the pool's estimate only counted textual `content` and divided characters by 4, so tool-call arguments, `tool_results`, `reasoning_content` and (on the LangChain path) the tool definitions were invisible. Long agent requests therefore looked small and stayed on the token-based pool past the break-even — a 180k-token request was estimated below the 100k threshold.
- **Estimator**: `Exhub.Router.Helpers.estimate_input_tokens/3` now JSON-serializes the whole request (`messages` with every field, `system`, `tools`) and divides by 4 chars/token; non-encodable structs fall back to a full `inspect/2` (`limit: :infinity`) instead of a truncated one. Empty parts count as 0, so `TokenPool.estimate_tokens(%{})` stays 0.
- **LangChain**: `TokenPool.estimate_langchain_tokens/2` takes the chain's tool definitions and counts `tool_calls` arguments and `tool_results`; `resolve_langchain_key/3` accepts `:tools`, and `Exhub.Llm.Chain.maybe_apply_pool/3` passes the functions it used to drop on the floor.
- **Observability**: `resolve_token/3` (HTTP `/openai/v1` + `/anthropic/v1` proxy paths) now logs `[TokenPool] <model> (HTTP) — estimated N context tokens, using <mode> pool`, matching the existing LangChain line. The key itself is never logged.
- **Unchanged**: selection policy (weights/threshold), which account each mode maps to, and all call sites' behaviour.
- **Modified Files**:
  - `lib/exhub/router/helpers.ex` — JSON-based `estimate_input_tokens/3`
  - `lib/exhub/router/token_pool.ex` — full LangChain message/tool estimate, `resolve_token/3` logging
  - `lib/llm/chain.ex` — pass tools to `maybe_apply_pool/3`
  - `test/exhub/router/token_pool_test.exs` — 7 new tests (tool args, tool results, tool schemas, 240k-token agent payload, decision log)

---

## Lua code-mode — Compact (Single-Line) JSON Results

- **Change**: `Exhub.Lua.Value.render_value/1` and `render_values/1` now JSON-encode **compactly** (plain `Jason.encode/2`, no `pretty: true`), so a `code_mode` result — including a `describe_tool("server__tool")` dump — comes back as one line with no indentation and no `": "`/`", "` spacing. The returned Lua value is unchanged (a snippet can still index `describe_tool(...).input_schema`); only the rendered whitespace is gone, cutting the tokens a tool-discovery response costs.
- **Fallback**: `inspect_unencodable/2` (was `/3`, whose only caller passed the now-removed `pretty` flag) inspects single-line too.
- **Scope**: code-mode result rendering only; the other `Jason.encode(..., pretty: true)` call sites (genclaw artifacts, sagents state, MCP tool responses) are untouched.
- **Modified Files**:
  - `lib/exhub/lua/value.ex` — compact `render_value/1` / `render_values/1`; `inspect_unencodable/2`
  - `test/exhub/lua/engine_test.exs` — regression test asserting the rendered JSON contains no whitespace

---

## Gitee AI Token Pool — Configurable Token Weights & Anthropic Coverage

- **Feature**: the Gitee AI (moark) pool now selects its billing mode with a configurable **weighted cost model**, applies pooling to the Anthropic-compatible upstream, and raises the default break-even from 20k to 64k context tokens.
- **Weighted selection**: a request uses the token-based pool when `token * context_tokens < request`, and the request-based pool otherwise. `:exhub -> :giteeai_pool_weights` (`%{token: 1.0, request: 64_000.0}`) tunes the model; partial maps merge over defaults and `:request` defaults to `:giteeai_pool_threshold`, so the default break-even is 64k context tokens (e.g. `%{token: 2.0, request: 64_000.0}` moves it to 32k).
- **Anthropic coverage**: `Exhub.Router.Config.get_pooled_auth_headers/3` now accepts `:openai | :anthropic`, and `POST /anthropic/v1/*path` resolves pooled `x-api-key` headers for Gitee AI/moark targets; other Anthropic-compatible upstreams (MiniMax) keep their own key.
- **New API**: `Exhub.Router.TokenPool.weights/0` returns the resolved `%{token, request}` weights; `select_mode/1` and `resolve_token/3` use it.
- **Modified Files**:
  - `lib/exhub/router/token_pool.ex` — `weights/0`, weighted `select_mode/1`
  - `lib/exhub/router/config.ex` — `:anthropic` pooled headers; `build_anthropic_headers/2`
  - `lib/exhub/router.ex` — pooled headers on the Anthropic proxy route
  - `config/config.exs` — `:giteeai_pool_weights` documented
  - `test/exhub/router/token_pool_test.exs`, `test/exhub/router/config_test.exs` — weights + anthropic tests

---

## LLM Default — `qwen3.8-flash--no-think`

- **Change**: `Exhub.LLMModels.default_llm_name/0` now returns `openai/qwen3.8-flash--no-think` (was `openai/step-3.7-flash`), and `qwen3.8-flash` was added to the GiteeAI model list. It is the `/llms` catalog default and the `LlmConfigServer` fallback default.
- **No silent fallback**: `LlmConfigServer` now resolves a variant-suffixed name to its base config (`lookup_llm/2` → `openai/qwen3.8-flash`), so the suffixed default resolves instead of falling back to an arbitrary model (the old `ensure_default_llm_exists/1` behaviour when the key was absent).
- **Scope**: the suffix governs the OpenAI-compatible proxy routes (blink-search / MCP / HTTP). LangChain chains (`Exhub.Llm.Chain`) call the provider directly and cannot express `chat_template_kwargs`, so they use the base `qwen3.8-flash` (thinking on) — the suffix is stripped by the config lookup, never forwarded upstream.
- **Modified Files**:
  - `lib/exhub/llm_models.ex` — `qwen3.8-flash` in `giteeai_models/0`; new `default_llm_name/0`; module doc
  - `lib/llm/llm_config_server.ex` — `lookup_llm/2` + `base_llm_name/1` variant-aware resolution
  - `priv/llm_models.default.json` — mirror synced
  - `test/exhub/llm_models_test.exs`, `test/exhub/llm/llm_config_server_test.exs` — NEW

---

## Router — Reasoning Controls Encoded in the Model Name (Qwen variants)

- **Feature**: a model name may carry a `--`-separated variant suffix that selects Qwen reasoning controls — `qwen3.6-flash--no-think`, `qwen3.6-flash--no-think+effort-medium`, `qwen3.6-flash--effort-xhigh`, `qwen3.6-flash--kv-top_p=0.9`. Modifiers: `think`/`no-think` → `chat_template_kwargs.enable_thinking` (and `preserve_thinking`), `keep-think`/`no-keep-think` → `preserve_thinking`, `effort-low|medium|xhigh` → top-level `reasoning_effort`, and `kv-<key>=<value>` for arbitrary `chat_template_kwargs` entries.
- **Routing and billing**: `Exhub.Router.ModelVariant.normalize/1` strips the suffix before provider lookup (`Exhub.Router.Config`), the upstream `model`, token pricing (`Exhub.TokenUsage.*`) and the GiteeAI token pool, so `qwen3.6-flash--no-think` routes and bills exactly like `qwen3.6-flash`.
- **Scope and precedence**: OpenAI-compatible routes only (`Exhub.ProxyPlug`); Qwen family (`qwen*`) only — any other name, or one where a modifier does not parse, is forwarded verbatim, so unrelated models that contain `--` are unaffected. The suffix's `reasoning_effort` is the explicit per-request override and wins over a `reasoning_effort` rule in `~/.config/exhub/router.json` (`Exhub.Router.Settings`).
- **Modified Files**:
  - `lib/exhub/router/model_variant.ex` — NEW: grammar, `split/1`, `normalize/1`, `apply_params/2`, `reasoning_effort/1`
  - `lib/exhub/proxy_plug.ex` — strip the suffix; apply variant params on OpenAI routes; suffix wins over the router.json rule
  - `lib/exhub/router/config.ex` — provider/use-proxy lookup on the base model
  - `lib/exhub/router/token_pool.ex`, `lib/exhub/token_usage/token_usage_store.ex`, `lib/exhub/token_usage/token_usage_stats.ex` — base-model normalization
  - `test/exhub/router/model_variant_test.exs`, `test/exhub/proxy_plug_model_variant_test.exs` — NEW; `test/exhub/router/config_test.exs` — provider normalization cases

---

## MCP Hub — Non-Blocking Built-in Tool Dispatch in `ClientManager`

- **Problem**: `ClientManager.handle_call({:call_tool, …})` ran built-in tools inline (`BuiltInRegistry.call_tool/3`) inside the GenServer, which had two consequences: (1) one slow built-in call — a long `execute_command`, a blocking subprocess, an outbound HTTP call — stalled **every** other hub request (measured: 19,075 ms of queue wait behind a 20 s call); and (2) a built-in call that recursed back into `ClientManager` (e.g. an `rpc` shell command invoking `ClientManager.list_all_tools/0`) self-deadlocked until the caller's 60 s timeout.
- **Solution**: the built-in branch now mirrors the upstream branch — `Task.Supervisor.async_nolink/2` under `Exhub.MCP.Hub.TaskSupervisor`, registration in `state.pending_tool_calls`, a `{:noreply, state}` return, and `GenServer.reply/2` from the existing `handle_info({ref, result}, …)` clause. Reply shape is unchanged, and a task that dies without replying is answered from the `{:DOWN, …}` clause with `{:error, {:task_crashed, reason}}`.
- **Side benefits**: built-in calls now report a **real** duration (the old branch hardcoded `duration = 0`), and a raising tool degrades to a tool error instead of stalling the hub.
- **Verified live** (zero-downtime: release + 300/300 modules hot-reloaded, VM never restarted): two built-in calls dispatched in the **same millisecond**, the short one completing in 249 ms while a 20 s call was still in flight, with a recursive `ClientManager.list_all_tools/0` returning in 981 µs inside that window.
- **Modified Files**:
  - `lib/exhub/mcp/hub/client_manager.ex` — built-in branch of `handle_call({:call_tool, …})` executes in a `Task`
  - `docs/modules/mcp-hub.md` — new "Tool-Call Dispatch (non-blocking)" section; built-in execution note
  - `docs/modules/metrics.md` — `:mcp_tool_call` recording paths
  - `docs/modules/probe.md` — corrected the stale "`ClientManager` would serialize the search" rationale
  - `AGENTS.md` — hot-reload caveat for `ClientManager`; Exile env-dump known issue

---

## Exhub Probe — WebSocket Code-Search Frontend

- **New Feature**: `exhub-probe`, an Emacs code-search frontend that runs ExHub's `search_files` tool over the existing WebSocket connection instead of a subprocess. It keeps probe.el's UX shape (per-query+directory buffers, file collapse, syntax highlighting, `RET` to jump) while replacing its transport.
- **Transport**: Emacs sends `(exhub-call "exhub-search" ACTION REQ-ID PARAMS)`; `Exhub.ResponseHandlers.ExhubSearch` calls `BuiltInRegistry.call_tool("desktop", "search_files", PARAMS)` in the same BEAM VM (no HTTP loopback or session handshake) and pushes the result back as `(exhub-probe--receive REQ-ID IS-ERROR JSON)`. The registry call runs inside the handler `Task`, so a multi-second probe run never blocks the Cowboy process; `Hub.ClientManager` is avoided because its GenServer would serialize the whole search behind one call.
- **Actions**: `"search"` (semantic), `"glob"`, `"content"`. The handler always sets `search_type`, and for semantic sets an explicit `filter` default (`true`) — never relying on the server-side default, which is off in `config/test.exs`. `glob`/`content` replies TOON-decode the tool output into a `data` field; semantic results stay plain text and are parsed in elisp. Replies for superseded requests are dropped, so a slow earlier search cannot override a newer one.
- **Commands**: `exhub-probe-search` (query + optional purpose), `-at-point`, `-region`, `-glob`, `-content`, `-dir`, `-parent-dir`, `-rerun`. Result buffers support `RET` visit, `TAB` collapse, `t` tests, `f` Smart Decide filter, `r` reranker (display-only), `D`/`^` directory, `C` config.
- **Modified Files**:
  - `exhub-probe.el` — NEW: Emacs frontend
  - `lib/exhub/response_handlers/exhub_search.ex` — NEW: WebSocket dispatch + in-VM `search_files` call
  - `lib/exhub/default_response_handler.ex` — route `"exhub-search"` to the handler
  - `docs/modules/probe.md` — NEW: module documentation
  - `README.md` — feature bullet + documentation-table entry
  - `docs/modules/desktop.md` — `search_files` cross-reference and `purpose`/`filter` parameters

---

## Desktop `search_files` — Leaner Tool Surface & Pinned `probe`

- **Leaner tool definition**: `description/0` no longer enumerates every parameter (the schema documents them) and the schema was trimmed from 22 to 12 fields — dropping probe flags that were never plumbed through (`reranker`, `files_only`, `ignore`, `exclude_filenames`, `frequency`, `strict_elastic_syntax`, `max_bytes`, `no_merge`, `merge_threshold`, `session`, `format`). Tool definition: ~6.3 KB → ~2.3 KB (≈1000 tokens saved per request), matching aider-desk's `semantic_search` footprint while still covering three modes. Unknown params are now ignored rather than rejected.
- **Simpler internals**: nine per-flag helper functions replaced by `add_flag/3`, `put_arg/3`, `positive_int/1` and `supported_language/1`.
- **`probe` pinned**: `config/config.exs` now sets `config :exhub, :probe_binary, "/usr/local/bin/probe"`. Previously the binary came from `System.find_executable("probe")`, which resolved to the npm-bundled build (`~/.bun/bin/probe`) — measured ~2.5x slower (3.03 s vs 1.20 s) and ~2x the output tokens (11.2 KB vs 6.0 KB) for the same query. Pinning brings `search_files` semantic mode to parity with aider-desk's Power Tool.
- **Benchmark finding**: with the same binary pinned, `search_files` and Power Tools' `semantic_search` returned identical file sets and within ±1 byte of output — the earlier gap was entirely the binary. `probe` itself is non-deterministic across identical runs (ordering, and occasionally size, vary), so comparisons need medians over repeats. `search_files` still pays the MCP-hub → ExHub HTTP round trip (~100–550 ms) that an in-process tool does not.
- **Modified Files**:
  - `lib/exhub/mcp/tools/desktop/search_files.ex` — terse description, 12-field schema, simplified semantic arg builder
  - `config/config.exs` — `:probe_binary` pin
  - `test/exhub/mcp/tools/desktop/search_files_test.exs` — removed-flag tests replaced by an "unknown params are ignored" test; token-budget guard on the description
  - `docs/modules/desktop.md` — `search_files` reference: semantic mode, parameter table, and a Probe Binary configuration section
  - `docs/tools.md` — Search tool summary

---

## MCP Think/Plan — Store-Backed Scratchpad (fix: only one record returned)

- **Problem**: The `think` and `plan` tools kept their journal in the MCP frame's `assigns` (`:think_notes` / `:plan_steps`). ExHub serves every `tools/call` through `Exhub.MCP.ConcurrentToolDispatcher`, which builds a fresh frame per request and discards the frame returned by the tool — so state never accumulated and every call reported `recorded: 1`. Frame-based persistence only works on the `Anubis.Server.Session` path, which `tools/call` never reaches.
- **Solution (Option C)**: Move scratchpad state out of `frame.assigns` into an external store keyed on the transport-independent `frame.context.session_id`, populated identically in both dispatch paths. Works under the concurrent dispatcher and the session path alike, and keeps concurrency.
- **New Module**: `Exhub.MCP.ScratchpadStore` — GenServer over a public ETS table, buckets keyed by `{session_id, key}`, atomic append (no lost updates under concurrency), 50-entry cap, and a periodic cleanup task pruning buckets idle > 2 hours (mirrors `Exhub.MCP.TodoStore`). Supervised just before `Exhub.MCP.ThinkServer`.
- **Modified Files**:
  - `lib/exhub/mcp/scratchpad_store.ex` — NEW: session-keyed scratchpad store
  - `lib/exhub/mcp/tools/scratchpad.ex` — facade now delegates append/read to the store (store name overridable via app env for tests); drops the unused `@max_entries` cap (owned by the store)
  - `lib/exhub/mcp/tools/think.ex`, `lib/exhub/mcp/tools/plan.ex` — derive `session_id` from `frame.context` (fallback `"__default__"` bucket when nil) and append via the store
  - `lib/exhub/application.ex` — added `Exhub.MCP.ScratchpadStore` child before `ThinkServer`
  - `lib/exhub/mcp/concurrent_tool_dispatcher.ex` — corrected the `@moduledoc` safety note that wrongly claimed no handler uses frame state
  - `test/exhub/mcp/tools/think_test.exs` — NEW: accumulation, session isolation, nil-session fallback, and plan-vs-think independence (4 tests)
- **Caveat**: In-memory only — journals reset on a full VM restart (matches TodoStore semantics).

---

## MCP Hub — Compact Params Summary in Tool Retrieval

- **New Feature**: `retrieve_tools` results now include a single compact `params` summary line (e.g. `"query: string (required), limit: integer"`) instead of the full `inputSchema` blob, keeping tool discovery responses small for AI clients.
- **Behavior**: params are sorted by name, each rendered as `name: type` with a `(required)` marker when present in the schema's `required` list; array-of-types schemas use the first type. Tools with no documented parameters omit the `params` key entirely.
- **Implementation**: `Exhub.MCP.Tools.Hub.RetrieveTools.compact_params/1` (public helper, returns `nil` for empty/absent `properties`) + `param_type/1`; the HTTP search endpoint (`GET /mcp-hub/tools/search`) is unchanged and still returns the raw `input_schema`.
- **Modified Files**:
  - `lib/exhub/mcp/tools/hub/retrieve_tools.ex` — compact `params` in formatted results
  - `test/exhub/mcp/tools/hub/retrieve_tools_test.exs` — NEW: `compact_params/1` tests (4)
  - `docs/modules/mcp-hub.md` — updated `retrieve_tools` response example

---

## MCP Hub — anubis_mcp 1.14 Upgrade & Tool Name Normalization

- **Upgrade**: `anubis_mcp` bumped from `~> 1.0.0` to `~> 1.14.0` (with `peri` 0.9.0, `castore` 1.0.21, `plug_crypto` 2.2.0).
- **Finch pool**: anubis_mcp 1.14+ no longer ships an OTP application module (its app was removed upstream), so the host application now starts the named Finch instance it hard-codes (`Anubis.Finch`, default pool size 15) in the supervision tree — otherwise every upstream HTTP request failed with `unknown registry: Anubis.Finch`.
- **Tool name normalization**: `Exhub.MCP.Hub.ClientManager.normalize_tool_name/2` strips a `{server}__` prefix from namespaced tool refs (the naming scheme tools are advertised under to AI clients, e.g. `gitee__create_enterprise_issue`) when the prefix matches the target server, before dispatching to the upstream server — avoids a useless "tool not found" round-trip.
- **Modified Files**:
  - `mix.exs` / `mix.lock` — anubis_mcp 1.14.0
  - `lib/exhub/application.ex` — `Anubis.Finch` child in the supervision tree
  - `lib/exhub/mcp/hub/client_manager.ex` — `normalize_tool_name/2` applied in `call_tool` dispatch
  - `test/exhub/mcp/hub/client_manager_test.exs` — NEW: normalization tests (6)
  - `docs/modules/agent-hub.md`, `docs/modules/mcp-hub.md` — dependency version + call_tools note

---

## exhub-translate — Fix Grammar

- **New Feature**: `exhub-translate-fix-grammar` command fixes grammar and spelling errors in the selected region (or symbol at point), replacing the original text with the corrected version (minimal-change correction). Modeled after the "Fix Grammar & Spelling" mode of the Ai-rewrite browser extension.
- **Behavior**: minimal corrections only — the original meaning, tone, style, and language are preserved; the model is instructed to return only the corrected text.
- **Implementation**:
  - `Exhub.Llm.Translate.fix_grammar/2` — new API on the backend; reuses the same model selection as translations (custom `:exhub, :translate_llm` model or default).
  - `Exhub.ResponseHandlers.ExhubTranslate` — new `"fix-grammar"` action dispatching to `Translate.fix_grammar/1` and inserting the result via the existing buffer-update callback (style forced to `"origin"`).
  - `exhub-translate.el` — new `exhub-translate-fix-grammar` command; `exhub-translate-query-translation` refactored to delegate to a new `exhub-translate-query-translation-with-action` helper.
- **Modified Files**:
  - `lib/llm/translate.ex` — `fix_grammar/2` + `fix_grammar_prompt/1`
  - `lib/exhub/response_handlers/exhub_translate.ex` — `"fix-grammar"` action
  - `exhub-translate.el` — new command + query helper refactor
  - `test/exhub/llm/translate_test.exs` — grammar prompt tests
  - `docs/modules/translate.md` — Fix Grammar section

---

## exhub-translate — Custom Translation Model

- **New Feature**: the `exhub-translate` module can now use a dedicated LLM model for translations instead of always using the default model.
- **Config Keys**:
  - `:exhub, :translate_llm` — LLM name (a key from the `llms` config map, e.g. `"codestral/codestral-latest"`); default `nil` (use the default model). Documented in `config/config.exs`, overridable in `config/runtime.exs`.
  - `EXHUB_TRANSLATE_LLM` — environment variable read by `runtime.exs`.
- **Per-call override**: `Exhub.Llm.Translate.execute/3` accepts `opts[:llm]`, which takes precedence over the app env (used by future callers; the Emacs `"exhub-translate"` path still uses the configured value).
- **Fallback**: unset, blank, or unknown model names fall back to the default LLM model — existing behavior is unchanged.
- **New Module API**: `Exhub.Llm.Translate.resolve_llm_name/1` (resolution precedence: `opts[:llm]` → app env → `nil`).
- **Modified Files**:
  - `lib/llm/translate.ex` — custom model chain selection
  - `config/config.exs`, `config/runtime.exs` — `:translate_llm` setting
  - `test/exhub/llm/translate_test.exs` — NEW: resolution/fallback tests (4)
  - `docs/modules/translate.md` — Custom Translation Model section

---

## Blink Search — Elixir Port of blink-search (Python/EPC → OTP)

- **New Feature**: blink-search-exhub, an Elixir-powered port of the blink-search Emacs package. The Python/EPC subprocess backend is replaced by an Exhub GenServer coordinating concurrent backend searches over the existing WebSocket connection.
- **Architecture**:
  - Emacs frontend: `blink-search-exhub.el` — window layout, input monitoring, rendering, keybindings; pushes buffer list / recentf / imenu / elisp symbols to the server.
  - Coordinator: `Exhub.BlinkSearch.Server` (supervision tree child) — parallel per-backend search Tasks with stale-result ticker suppression, action dispatch, history recording.
  - Renderer: `Exhub.BlinkSearch.Renderer` — pure pagination/aggregation logic mirroring upstream's `BlinkSearch` class (candidate/backend/group navigation, scroll windows).
  - Behaviour: `Exhub.BlinkSearch.Backend` + shared helpers (fuzzy regex matching, rg JSON parsing, Exile process runner); backends under `lib/exhub/blink_search/backends/`.
  - Dispatch: `Exhub.ResponseHandlers.ExhubBlinkSearch` handles `["blink-search", action, ...]` WebSocket messages.
- **Backends (13)**: History, Buffer List, Common Directory, Find File (`fd`), Recent File, IMenu, Elisp Symbol, Google Suggest (honors `:exhub, :proxy`), Key Value (file-based store), Grep File (`rg --json`), Grep PDF (`rga --json`, multi-directory with `$Dn` path compression), Current Buffer (`rg` on temp copy), PDF.
- **UI**: scoped search prefixes (`#` current buffer, `!` grep files, `;` grep PDFs, `:` current PDF), quick-key direct actions (`M-<key>`), group jumps (`M-j`/`M-k`), preview (`C-M-m`) and continue-search (`C-l`).
- **Config sync from Emacs**: common directories, grep-pdf search paths, current buffer content, and idle-synced elisp symbols are pushed to the server on start/idle.
- **Modified Files**:
  - `blink-search-exhub.el` — NEW: Emacs frontend
  - `lib/exhub/blink_search/` — NEW: server, renderer, backend behaviour, 13 backends
  - `lib/exhub/response_handlers/exhub_blink_search.ex` — NEW: WebSocket dispatch
  - `lib/exhub/default_response_handler.ex`, `lib/exhub/application.ex` — routing + supervision tree child
  - `test/exhub/blink_search/`, `test/exhub/response_handlers/exhub_blink_search_test.exs` — NEW: unit tests (37)
  - `docs/modules/blink-search.md` — NEW: module documentation

---

## Gitee AI Token Pool — Context-Based Billing Selection

- **New Feature**: Gitee AI (moark) upstream requests now automatically pick between the token-based and request-based billing pools based on the estimated context token count.
- **Why**: The moark Serverless API bills in two modes — per-token (deducted from a token resource package) and flat per-request. Small contexts are cheaper on the token pool; large contexts are capped by the flat per-request price.
- **Selection Rule**: Context tokens `< :giteeai_pool_threshold` (default `20_000`) → `:token_based` pool; `>=` threshold → `:request_based` pool. Unknown token counts fall back to `:token_based`.
- **New Config Keys** (`config/config.exs`, overridable in `config/runtime.exs` via SecretVault):
  - `:giteeai_token_api_key` — access token for the token-based pool
  - `:giteeai_request_api_key` — access token for the request-based pool
  - `:giteeai_pool_threshold` — context-token threshold (default `20_000`)
  - When neither pool key is set the pool is disabled and requests keep using the regular `:giteeai_api_key`, preserving existing behavior.
- **New Module**: `Exhub.Router.TokenPool`
  - `threshold/0`, `enabled?/0`, `select_mode/1`, `api_key/1`
  - `estimate_tokens/1` — estimates context tokens from an OpenAI-style body (`messages`/`system`/`tools`)
  - `resolve_token/3` — resolves the `Authorization` token for an OpenAI proxy request from `body_params`, falling back to the default key
  - `estimate_langchain_tokens/1` — estimates tokens from `%LangChain.Message{}` lists (binary or ContentPart content)
  - `resolve_langchain_key/3` — resolves the pool key for a LangChain request; strips provider prefixes (e.g. `openai/deepseek-v3`) before model membership checks
- **Router Wiring**: `Exhub.Router.Config.get_pooled_auth_headers/3` resolves the pooled `Authorization` token from `body_params`; `Exhub.Router` now uses it for OpenAI upstream requests.
- **LangChain Wiring**: `Exhub.Llm.Chain` `maybe_apply_pool/2` swaps the LLM `api_key` for the pooled key right before chain execution — a no-op when the pool doesn't apply (non-GiteeAI model or pool disabled).
- **Modified Files**:
  - `config/config.exs`, `config/runtime.exs` — pool config keys
  - `lib/exhub/router.ex`, `lib/exhub/router/config.ex` — pooled auth headers
  - `lib/exhub/router/token_pool.ex` — NEW: token pool selection module
  - `lib/llm/chain.ex` — LangChain pool application
  - `test/exhub/router/config_test.exs`, `test/exhub/router/token_pool_test.exs` — tests

---

## Gitee AI Model Alias Forwarding — `deepseek-v4-flash` → `deepseek-v4-flash-0731`

- **New Feature**: `deepseek-v4-flash` is now forwarded to the Gitee AI upstream API as `deepseek-v4-flash-0731` automatically.
- **Why**: The canonical internal model name `deepseek-v4-flash` differs from the model identifier the Gitee AI endpoint actually serves.
- **New Module Attribute**: `Exhub.Router.Config` now defines `@giteeai_model_aliases` — a map of canonical model names to upstream API model names.
- **New API**: `Exhub.Router.Config.resolve_model_alias/1` returns the upstream alias for a model, or the model unchanged if no alias exists.
- **Modified Files**:
  - `lib/exhub/router/config.ex` — Added `@giteeai_model_aliases` and `resolve_model_alias/1`
  - `lib/exhub/proxy_plug.ex` — After prefix normalization, the request body model is now run through `resolve_model_alias/1` before being sent upstream
- **Scope**: `deepseek-v4-flash` is exclusively in `@giteeai_models`, so the alias applies only to the Gitee AI upstream.

---

## NDJSON Persistence Format — Compact, Diff-Friendly Storage

- **PerformanceStore migrated to NDJSON**: `~/.config/exhub/performance_metrics.ndjson` replaces `performance_metrics.json`. File size reduced from 963KB → 489KB (~50% savings). Each record is a single JSON line with null fields omitted. Old `.json` file is auto-migrated and cleaned up on first write.
- **TokenUsageStore migrated to NDJSON**: `~/.config/exhub/token_usage.ndjson` replaces `token_usage.json`. File size reduced from 219KB → 152KB (~31% savings). 8,443 lines reduced to 603 lines — one per record, making diffs far more readable. Null fields (`request_id`, `user_id`) omitted.
- **Backward-compatible loading**: Both stores fall back to the old `.json` format on startup if no `.ndjson` file exists yet. Migration happens automatically on the next periodic persist.

## Performance Metrics Tracking — Latency & Error Analytics

- **New Feature**: Exhub now records and aggregates performance metrics for LLM proxy requests, MCP tool calls, and Hercules runs, with a dashboard UI and REST API for querying.
- **New Modules** (`lib/exhub/metrics/`):
  - `Exhub.Metrics.PerformanceStore` — GenServer with two-tier ETS storage: raw ring buffer (`:perf_raw`, max 10,000 records) + aggregated stats (`:perf_aggregate`, keyed by `{metric_type, entity, date}`). Persists to `~/.config/exhub/performance_metrics.ndjson` on a periodic flush and on shutdown.
  - `Exhub.Metrics.PerformanceTracker` — Fire-and-forget convenience API (cast-based, never raises). Call sites use `record_llm_proxy/3`, `record_mcp_tool_call/3`, and `record_hercules_run/3`.
  - `Exhub.Metrics.PerformanceStats` — Aggregation/query API: `aggregate_by_model/1`, `aggregate_by_tool/1`, `aggregate_by_provider/1`, `aggregate_by_day/1`, `get_summary/1`, `get_percentiles/3`, `recent_metrics/2`, `get_trends/1`, `top_models/2`, `top_tools/2`, `get_dashboard_data/1`.
- **Metric Types**:
  - `:llm_proxy` — LLM API proxy request latency (recorded in all router LLM proxy routes)
  - `:mcp_tool_call` — MCP tool call latency (recorded in Hub ClientManager and Hub Server)
  - `:hercules_run` — Hercules test run duration
- **Instrumentation Points**:
  - All LLM proxy routes in `Exhub.Router` (openai, anthropic, burncloud, bailiancloud, baidu-anthropic, google, cohere, samba, infini) now call `PerformanceTracker.record_llm_proxy/3` after forwarding upstream.
  - `Exhub.MCP.Hub.ClientManager` records `record_mcp_tool_call/3` on tool call success, task crash, and synchronous tool call paths.
  - `Exhub.MCP.Hub.Server` records `record_mcp_tool_call/2` in its tool call handler.
- **REST API Endpoints** (all under `/api/v1/metrics/`):
  - `GET /recent` — recent raw metric records (filterable by `type`, `limit`)
  - `GET /stats` — aggregated stats grouped by `model` (default), `tool`, `provider`, `day`, or `type` (filterable by `start_date`, `end_date`)
  - `GET /summary` — overall summary statistics (total requests, avg/p50/p95/p99 latency, error rate)
  - `GET /percentiles` — p50/p95/p99 for a specific `type` and optional `entity`
  - `GET /dashboard` — combined dashboard data (summary, trends, top models, top tools, recent metrics)
- **Dashboard UI**: `Exhub.Router.DashboardView` now includes a "⚡ Performance Metrics" section with stat cards (Total, Avg, P50, P95, P99, Error Rate), Top Tools table, and Recent Metrics table. Auto-refreshes every 60 seconds via `loadPerformanceMetrics()`.
- **Supervision**: `Exhub.Metrics.PerformanceStore` added to `Exhub.Application` supervision tree.
- **Full Docs**: [docs/modules/metrics.md](docs/modules/metrics.md)

---

## Concurrent Tool Dispatch — Non-Blocking MCP Tool Execution

- **Problem**: The `Anubis.Server.Session` GenServer handles ALL MCP requests via a synchronous `handle_call({:mcp_request, ...})`. When a tool handler is executing (e.g., `execute_command` waiting 30s), the session GenServer is blocked — no other requests to the same MCP server can be processed until the tool returns.
- **Solution**: `Exhub.MCP.ConcurrentToolDispatcher` intercepts `tools/call` POST requests in `Exhub.MCP.LazyPlug` **before** they reach the session GenServer, and executes the tool handler in a separate `Task.Supervisor` child (`Exhub.MCP.ToolTaskSupervisor`).
- **New Module**: `Exhub.MCP.ConcurrentToolDispatcher` — Replicates Anubis's tool dispatch logic (tool discovery, param validation, output schema validation, response encoding) but runs the tool handler asynchronously via `Task.Supervisor.async_nolink/2`.
- **Modified Files**:
  - `lib/exhub/mcp/concurrent_tool_dispatcher.ex` — NEW: Concurrent tool execution module
  - `lib/exhub/mcp/lazy_plug.ex` — `call/2` now tries `ConcurrentToolDispatcher.maybe_handle/2` first; non-`tools/call` requests fall through to the standard Anubis Plug
  - `lib/exhub/application.ex` — Added `Exhub.MCP.ToolTaskSupervisor` to the supervision tree
- **Safety**: Tool handlers must not keep state in `frame.assigns` (the dispatcher builds a fresh frame per call and discards the returned one). Stateful tools use external stores keyed on the transport-independent `frame.context.session_id` — e.g. `Exhub.MCP.ScratchpadStore` for `think`/`plan`, plus ProcessStore, AgentStore, TodoStore, etc. A fresh `Frame` with proper `Context` (session_id, headers, remote_ip) is constructed for each tool call.
- **SSE Support**: If the client requests SSE (`Accept: text/event-stream`), the response is routed through the existing SSE handler. Falls back to JSON if no SSE handler is registered.
- **Non-`tools/call` requests** (initialize, tools/list, notifications) still go through the session GenServer, preserving session state and protocol semantics.

---

## Centralized LLM Model Configuration (LLMModels)

- **New Module**: `Exhub.LLMModels` is now the single source of truth for all LLM model definitions, provider mappings, and configuration building
- **Refactored Files**:
  - `config/runtime.exs` — Removed inline `llms_config` map; now calls `Exhub.LLMModels.build_llms_config/1`
  - `lib/exhub/router/config.ex` — Removed inline model/provider definitions; now sources from `Exhub.LLMModels`
  - `lib/llm/llm_config_server.ex` — Default LLM name now sourced from `LLMModels.default_llm_name/0`
- **Public API**: `Exhub.LLMModels` exposes functions like `providers/0`, `giteeai_models/0`, `model_provider/1`, `get_model_target/1`, `build_llms_config/1`, and more
- **Deprecated Models Removed**: The following models are no longer included in `build_llms_config/1`:
  - `openai/QwQ-32B` (Samba) → use `deepseek-v3` or `deepseek-r1`
  - `openai/Qwen/Qwen2.5-Coder-32B-Instruct` (SiliconFlow) → use `qwen3-coder-30b-a3b-instruct`
  - `openai/Qwen/Qwen2.5-32B-Instruct` (SiliconFlow) → use `qwen3.5-27b`
  - `anthropic/claude-3-5-sonnet-latest` → use `claude-3.7-sonnet` (Kiro)
  - `groq/llama-3.3-70b-versatile` → use `qwen3.5-122b-a10b`
  - `openai/gemini-2.5-pro` / `gemini/gemini-2.0-flash` → use models from `giteeai_models/0`
- **Migration**: See `Exhub.LLMModels` module documentation for full deprecation details

---

## GenClaw — Image Generation Agent

- **New Agent**: `genclaw` is a specialised `sagents` agent for text-to-image generation, registered in `Exhub.Sagents.Factory` via `Exhub.Genclaw.FactoryEntry`
- **Model**: Powered by `kimi-k2.6` (via Gitee AI) for main LLM and perception sub-LLM; `Qwen-Image-2512` for image generation
- **Middleware**:
  - **Perception** (`Exhub.Genclaw.Middleware.Perception`) — Extracts user prompt, calls sub-LLM for painter notes (JSON with thoughts, image intent, planning needs), injects `<system-reminder>` into agent state
  - **CompletionGuard** (`Exhub.Genclaw.Middleware.CompletionGuard`) — Scans for `final_path` after each turn; fires a reminder (max 1) if no image was produced
- **8 Native Tools**:
  - `t2i` — Text-to-image generation (Gitee AI, Qwen-Image-2512)
  - `i2i` — Image-to-image refinement / editing
  - `search` — Web search for visual references and facts
  - `reason` — Math/physics/logic derivation via sub-LLM
  - `format_prompt` — Multi-reference prompt fusion for i2i
  - `vlm_review` — Vision-model self-review with retry strategy
  - `code_scene_draft` — LLM-generated SVG → headless Chrome PNG for exact object counts/colours/positions, with optional VLM self-review (up to 3 revise rounds). 180 s LLM receive_timeout. Error logs include model name
  - `code_text_draft` — HTML/CSS rendering for verbatim text in images (menus, posters, scoreboards)
- **Tool Cards**: Each tool has a YAML description in `priv/genclaw/tool_cards/` with `what`, `when_to_use`, `when_not_to_use`, `usage`, and `failure_modes`
- **Session Artifacts**: Each chat session creates a directory under `~/.config/exhub/genclaw_runs/` with tool outputs (PNGs, SVGs, HTML, meta.json, layout.json)
- **Rendering**: Headless Chrome via `Exile.stream/1` with `qlmanage` fallback; `CHROME_PATH` env var override
- **Architecture Diagrams**: See [priv/genclaw/diagrams.txt](../priv/genclaw/diagrams.txt)
- **System Prompt**: See [priv/genclaw/system.md](../priv/genclaw/system.md)
- **Files Changed**:
  - `lib/exhub/genclaw/factory_entry.ex` — Agent registration helper
  - `lib/exhub/genclaw/tools/code_scene_draft.ex` — SVG draft tool (180s timeout, model in error logs)
  - `lib/exhub/genclaw/tools/code_text_draft.ex` — HTML/CSS text rendering tool
  - `lib/exhub/genclaw/middleware/perception.ex` — Perception middleware
  - `lib/exhub/genclaw/middleware/completion_guard.ex` — Completion guard middleware
  - `lib/exhub/genclaw/session.ex` — Session directory and artifact management
  - `lib/exhub/genclaw/image_gen.ex` — Gitee AI image generation client
  - `lib/exhub/genclaw/system_prompt.ex` — System prompt renderer
  - `lib/exhub/genclaw/tool_cards.ex` — Tool card YAML loader
  - `priv/genclaw/diagrams.txt` — Architecture diagrams
  - `priv/genclaw/system.md` — System prompt template
  - `priv/genclaw/tool_cards/*.yaml` — Tool description cards

---

## Nanoxml Local Office File Extraction

- **New Module**: `Exhub.MCP.Desktop.Nanoxml` wraps the [nanoxml](https://github.com/justrach/nanoxml) CLI binary for fast, local Office Open XML text extraction — no API calls or network access required
- **Affected Tools**: `read_file` and `read_multiple_files` now route `.docx`, `.xlsx`, and `.pptx` files to nanoxml instead of the Gitee AI API
- **Extraction Behavior**:
  - `.docx` / `.pptx` → plain text via `nanoxml text`
  - `.xlsx` → all worksheets extracted as CSV via `nanoxml sheets` + `nanoxml csv`, joined with sheet-name headers
- **Unchanged**: `.pdf`, `.doc`, and image files (`.png`, `.jpg`, etc.) still use the Gitee AI PaddleOCR-VL-1.5 API
- **Prerequisite**: `nanoxml` binary must be on `PATH` (`cargo install nanoxml` or see [installation](https://github.com/justrach/nanoxml))
- **Shared Helper**: `Exhub.MCP.Tools.DocExtract.Client` gained `office_type?/1` to distinguish Office Open XML files from other document types
- **Files Changed**:
  - `lib/exhub/mcp/desktop/nanoxml.ex` — NEW: nanoxml CLI wrapper module
  - `lib/exhub/mcp/tools/doc_extract/client.ex` — Added `office_type?/1` + `@office_extensions`
  - `lib/exhub/mcp/tools/desktop/read_file.ex` — Office file routing to nanoxml
  - `lib/exhub/mcp/tools/desktop/read_multiple_files.ex` — Office file routing to nanoxml

---

## Agent Hub MCP Tools Temporarily Disabled

- **Status**: All Agent Hub MCP tools (`agent_hub_list`, `agent_hub_start`, `agent_hub_chat`, `agent_hub_status`, `agent_hub_reset`, `agent_hub_stop`) are temporarily commented out in `Exhub.Sagents.AgentHubServer`
- **Impact**: The HTTP REST chat API (`POST /agent-hub/agents/{name}/chat`) and Web UI remain fully operational; only the MCP endpoint (`/agent-hub/mcp`) is affected
- **Reason**: Temporary disablement during refactoring; tools will be re-enabled in a future commit

---

## Listen MCP Server (Audio Transcription via Gitee AI)

- **New MCP Server**: `Exhub.MCP.ListenServer` provides audio-to-text transcription over MCP at `/listen/mcp`
- **Gitee AI / moark.com Backend**: Calls the OpenAI-compatible `/v1/audio/transcriptions` endpoint at `https://api.moark.com/v1/audio/transcriptions`
- **Supported Models**:
  - `whisper-large-v3-turbo` (default) — OpenAI Whisper multilingual real-time recognition
  - `whisper-large-v3` — Whisper standard
- **Supported Audio Formats**: MP3, WAV, M4A, FLAC, OGG, OPUS, WebM, MP4, AAC, MPEG, OGA
- **MCP Tool**: `listen` — accepts a file path (absolute or `~` shorthand), optional `model` and `language` hint
- **Shared API key**: Reuses the existing `giteeai_api_key` SecretVault entry — no new secrets needed if already configured
- **Multipart Upload**: Uses manual multipart/form-data encoding matching the `DocExtract.Client` pattern (no external multipart library)
- **HTTP Endpoint**: Exposed at `/listen/mcp`
- **Full Docs**: [docs/modules/listen.md](docs/modules/listen.md)

---

## Mac-use MCP Server (Native macOS App Automation)

- **New MCP Server**: `Exhub.MCP.MacUseServer` provides Playwright/Puppeteer-style control over native macOS applications via the Accessibility API
- **Powered by axcli**: Uses the [axcli](https://github.com/andelf/axcli) Rust CLI (installed via `cargo install axcli`) which wraps Apple's Accessibility and ScreenCaptureKit frameworks
- **17 MCP Tools** across six categories:
  - **App Discovery (1)**: `list_apps` — list running macOS applications
  - **Inspection (2)**: `snapshot` (accessibility tree), `get_attribute` (element attribute values)
  - **Interaction (6)**: `click`, `dblclick`, `input`, `fill`, `press`, `hover`, `focus` — all background-safe by default (no focus steal, no cursor movement)
  - **Scrolling (2)**: `scroll_to` (scroll element into view), `scroll` (scroll within element)
  - **Screenshots (1)**: `screenshot` — occlusion-proof capture via ScreenCaptureKit with optional OCR
  - **Utility (2)**: `wait` (element polling or sleep), `activate` (bring app to foreground)
  - **Global Input (2)**: `mouse` (pos/move/click/scroll), `keyboard` (type/press)
- **CSS-like Locator Syntax**: Supports selectors like `.SearchButton`, `AXButton[title="Send"]`, `text~="partial"`, chaining with `>>`, pseudo-classes `:has-text()`, `:visible`, `:nth-child()`
- **Background-safe by default**: Uses `CGEventPostToPid` to deliver events directly to the target process — no focus steal, no real cursor movement
- **Exile Integration**: Uses `Exile.stream/2` for robust process execution with timeout and error handling
- **TOON Encoding**: All responses are TOON-encoded for 30–60% token reduction vs JSON
- **Prerequisites**: `axcli` binary on PATH, terminal app granted Accessibility + Screen Recording permissions
- **Supervisor Integration**: `Exhub.MCP.MacUseServer` registered in the application supervisor with streamable HTTP transport
- **HTTP Endpoint**: Exposed at `/mac-use/mcp`
- **Unit Tests**: 79 tests across 3 test files in `test/exhub/mcp/mac_use/`
- **Full Docs**: [docs/modules/mac-use.md](docs/modules/mac-use.md)

---

## Nanocua — macOS Computer Use (External Hub Upstream)

- **New Upstream**: [`nanocua`](https://github.com/justrach/nanoui/tree/main/apps/nanocua) is registered as an **external stdio MCP server** in `~/.config/exhub/mcp_servers.json` (not an in-process Anubis server), so its tools surface as `nanocua__*` next to the built-in `mac-use__*` ones
- **Architecture**: `nanocua mcp` is a thin stdio shim; `nanocua.app` owns Accessibility, Screen Recording, the policy and the activity log. Permissions therefore belong to the app, not to the terminal/ExHub host
- **10 Tools**: `list_apps`, `get_ui_tree`, `screenshot`, `click`, `type_text`, `press_key`, `scroll`, `move_mouse`, `set_value`, `open_app`
- **Refs, not selectors**: `get_ui_tree` returns one line per element with a `ref`, role, title, value and frame in screen points; refs are stable across consecutive reads and valid until the next tree read
- **Real screenshots**: app-window JPEG (occlusion-proof, even behind other windows) with an explicit pixel→point mapping; `whole_screen` covers the display or a region
- **Policy gates**: **Stop** kill switch (⌃⌥⌘.), **Allow input** off at launch, **Allow whole screen** off at launch; denials come back as agent-readable reasons
- **Measured vs `mac-use`**: Finder tree 400 nodes ≈ 10 k chars (refs + frames) vs axcli snapshot 4 k chars (role+title, no geometry); `mac-use__screenshot` returned an empty `image_base64` on this machine while nanocua captured a 96 KB JPEG
- **Build**: Zig 0.17 + `apps/nanocua/macos/package.sh aarch64-macos ~/Applications` (ad-hoc signed ⇒ TCC grants must be re-given after each rebuild)
- **Limits**: Electron/WebView apps (WeChat, Feishu) still expose an almost empty tree; `wait`, `scroll_to`, `focus`, `get_attribute` and foreground `activate` remain `mac-use`-only
- **License note**: nanocua is codegraff's modified AGPLv3 — keep it an external app, never vendor it
- **Full Docs**: [docs/modules/nanocua.md](docs/modules/nanocua.md)

---

## MCP Hub — Built-in Server Integration & Modularization

- **New Feature**: MCP Hub now auto-registers all 14 built-in MCP servers for direct in-process tool execution, bypassing HTTP loopback

### Built-in Server Registry (`Exhub.MCP.Hub.BuiltInRegistry`)
- **Zero-latency execution**: Built-in servers (habit, time, think, web-tools, archery, browser-use, image-gen, doc-extract, look, listen, speak, todo, desktop, agent, brain, exhub) are accessed directly via function calls — no HTTP handshake or Anubis.Client connection needed
- **Auto-registration**: Built-in configs are merged with external configs from `~/.config/exhub/mcp_servers.json` (or `$EXHUB_MCP_SERVERS_CONFIG`) at startup; external configs take precedence on name collision
- **Protection**: Built-in servers cannot be removed or toggled via the REST API (`:cannot_remove_builtin`, `:cannot_toggle_builtin`)
- **Config persistence**: Built-in servers are excluded from the config file — always regenerated from the registry

### Centralized ETS Store (`Exhub.MCP.Hub.Store`)
- **New GenServer**: Owns and manages ETS tables for the MCP Hub (`:mcp_hub_search_index`, `:mcp_hub_proxy_sessions`)
- **Startup ordering**: `Hub.Store` starts before `ClientManager` and `Hub.Server` in the supervisor tree
- **Replaces ad-hoc ETS creation**: `ProxyPlug` no longer creates its own ETS table; all table access goes through `Hub.Store`

### Modular Hub Components
- **`Exhub.MCP.Tools.Hub.RetrieveTools`**: Extracted from `Hub.Server` into a standalone `Anubis.Server.Component` for TF-IDF tool search
- **`Exhub.MCP.Tools.Hub.CallTools`**: New `Anubis.Server.Component` for executing tools on upstream servers with automatic prefix-stripping retry
- **`Hub.Server` simplification**: Removed inline `tools/1` and `do_handle_tool_call("retrieve_tools", ...)` — now uses `component` declarations

### ClientManager Improvements
- **Search index auto-rebuild**: Index rebuilds after each successful upstream client connection
- **Improved error handling**: `extract_error_text/1` parses MCP response content for cleaner error messages
- **Built-in server tool counts**: Server status API correctly reports tool counts for built-in servers via `BuiltInRegistry`

### Files Changed
- `lib/exhub/mcp/hub/built_in_registry.ex` — NEW: Built-in server registry
- `lib/exhub/mcp/hub/store.ex` — NEW: Centralized ETS table owner
- `lib/exhub/mcp/tools/hub/retrieve_tools.ex` — NEW: Component extracted from Hub.Server
- `lib/exhub/mcp/tools/hub/call_tools.ex` — NEW: Tool execution component
- `lib/exhub/mcp/hub/client_manager.ex` — Built-in integration, search index rebuild, error handling
- `lib/exhub/mcp/hub/server.ex` — Component registration, removed inline handlers
- `lib/exhub/mcp/hub/server_config.ex` — Added `builtin` field
- `lib/exhub/mcp/hub/proxy_plug.ex` — Uses Hub.Store for session management
- `lib/exhub/application.ex` — Hub.Store in supervision tree

- **Full Docs**: [docs/modules/mcp-hub.md](modules/mcp-hub.md)

---

## MCP Hub Enhancement — Tool Search & Health Monitoring

- **New Feature**: MCP Hub now includes intelligent tool search, health monitoring, and auto-reconnect capabilities inspired by [mcpproxy-go](https://github.com/smart-mcp-proxy/mcpproxy-go)

### Tool Search & Discovery (`retrieve_tools`)
- **TF-IDF Search**: In-memory TF-IDF search index built from tool names and descriptions
- **Natural Language Queries**: Search with natural language (e.g., "read file", "search web") instead of browsing all tools
- **HTTP Endpoint**: `GET /mcp-hub/tools/search?query=<q>&limit=<n>` returns ranked results
- **Meta-Tool**: `retrieve_tools` is automatically exposed at the unified MCP endpoint for client-side discovery
- **Auto-Rebuild**: Index rebuilds automatically when servers connect/disconnect or tools change

### Health Monitoring & Auto-Reconnect
- **Periodic Health Checks**: Every 30 seconds, all connected clients are checked
- **Health Status Tracking**: Each client tracks `:healthy`, `:degraded`, or `:unhealthy` status
- **Auto-Reconnect**: Failed clients are automatically reconnected with exponential backoff (5s → 10s → 20s → 40s)
- **Max 3 Attempts**: After 3 failed reconnects, manual intervention is required
- **Structured Logging**: All tool calls are logged with timing information in both `Hub.Server` and `ClientManager`

### Files Changed
- `lib/exhub/mcp/hub/tool_search.ex` — NEW: TF-IDF search module
- `lib/exhub/mcp/hub/client_manager.ex` — Health checks, auto-reconnect, search API, logging
- `lib/exhub/mcp/hub/server.ex` — `retrieve_tools` meta-tool, tool call logging
- `lib/exhub/controllers/mcp_hub_controller.ex` — Search endpoint
- `lib/exhub/router.ex` — Route for `/mcp-hub/tools/search`
- `test/exhub/mcp/hub/tool_search_test.exs` — Search tests

- **Full Docs**: [docs/modules/mcp-hub.md](docs/modules/mcp-hub.md)

## MCP Tool Filtering via Headers
- **New Feature**: All MCP servers now support filtering the `tools/list` response via `x-include-tools` and `x-exclude-tools` HTTP headers
- **Include Filter**: `x-include-tools` accepts a comma-separated list of tool names; only matching tools are returned
- **Exclude Filter**: `x-exclude-tools` accepts a comma-separated list of tool names; matching tools are removed after the include filter
- **Case-Sensitive**: Tool names are trimmed but matched case-sensitively; unknown names are silently ignored
- **Combined Usage**: Both headers can be used together — exclusion is applied after inclusion
- **Universal Coverage**: Applied automatically to all MCP servers via `Exhub.MCP.ServerHelpers.handle_request_with_filtered_tools/3`, including Agent, Archery, Brain, BrowserUse, Desktop, DocExtract, Exhub, Habit, Hub, ImageGen, Listen, Look, Think, Time, Todo, and WebTools servers
- **Full Docs**: [docs/modules/mcp-hub.md](docs/modules/mcp-hub.md)

## KuriDaemon — Auto-managed Chrome CDP Backend
- **New Daemon**: `Exhub.KuriDaemon` auto-starts and manages the `kuri` HTTP server binary via Exile
- **Zig-based Kuri Server**: Kuri is a Zig-based browser automation server that manages Chrome via CDP and exposes an HTTP API (tabs, navigate, snapshot, action, etc.)
- **Auto-detection**: Automatically finds the `kuri` binary from PATH, `~/Code/kuri/zig-out/bin/kuri`, or explicit `:kuri_binary` config
- **Deep Health Checks**: Verifies both HTTP liveness (`/health`) and Chrome/CDP functionality (`/tabs` with auth). Detects "zombie" state where kuri is up but Chrome is dead
- **Auto-Recovery**: After 3 consecutive failed deep checks, kills and restarts kuri automatically
- **Exponential Backoff**: Restart delay grows 5s → 10s → 20s → 40s (cap 60s), resets on successful startup
- **Proper Process Management**: Tracks the OS pid via `lsof` for clean SIGTERM; falls back to killing the Elixir spawn pid
- **Public API Token**: `Exhub.KuriDaemon.api_token/0` resolves the Bearer token from `KURI_API_TOKEN` env → `KURI_SECRET` env → `~/.kuri/api.token` file
- **Graceful Shutdown**: Sends SIGTERM to the kuri process on Exhub shutdown for clean cleanup
- **Configuration**:
  | Key              | Default       | Description                    |
  |------------------|---------------|--------------------------------|
  | `:kuri_enabled`  | `true`        | Enable/disable the daemon      |
  | `:kuri_port`     | `18080`       | HTTP listen port               |
  | `:kuri_host`     | `"127.0.0.1"` | Bind address                  |
  | `:kuri_headless` | `true`        | Run Chrome headless            |
  | `:kuri_binary`   | `nil`         | Explicit path to `kuri` binary |
- **No Manual Chrome Startup**: Chrome is now auto-managed — no need to launch Chrome with `--remote-debugging-port` manually
- **Browser Backend**: Provides the browser backend for `kuri-agent` and BrowserUse MCP tools
- **Supervisor Integration**: Registered in `Exhub.Application` supervisor for automatic lifecycle management
- **Full Docs**: [lib/exhub/kuri_daemon.ex](../lib/exhub/kuri_daemon.ex) (moduledoc)

## MiMo AI Models Integration
- **New Provider**: Added support for Xiaomi MiMo AI models (`mimo-v2.5-pro`, `mimo-v2.5`) via OpenAI-compatible endpoint
- **Dedicated Endpoint**: Routes to `https://token-plan-sgp.xiaomimimo.com/v1` (Singapore region)
- **API Key**: Configured via `mimo_api_key` SecretVault entry
- **OpenAI Proxy**: Requests with `"model": "mimo-v2.5-pro"` or `"model": "mimo-v2.5"` are automatically routed through `/openai/v1/*path`
- **Setup**:
  ```bash
  mix scr.insert dev mimo_api_key "your-mimo-api-key"
  ```
- **Configuration**: LLM config entries added to `config/runtime.exs` for LangChain integration

## Org-mode Password Vault (exhub-vault)
- **New Feature**: Emacs org-mode password vault integrated with Exhub backend for managing encrypted secrets as org links
- **AES-256-GCM Encryption**: Secrets encrypted on the Elixir server using AES-256-GCM with the existing `SECRET_VAULT_PASSWORD` (SHA-256 key derivation, random 12-byte IV per encryption)
- **Org Link Integration**: Secrets stored as `[[exhub-vault:BASE64_CIPHERTEXT][description]]` links — native org-mode rendering with custom face (forest green, underlined)
- **Three Core Commands**:
  - `exhub-vault-insert-secret` (`C-c v i`) — prompt for description + secret, encrypt, insert as org link
  - `exhub-vault-decrypt-and-copy` (`C-c v c`) — decrypt link at point or selected region, copy to clipboard
  - `exhub-vault-decrypt-and-show` (`C-c v s`) — decrypt and display in minibuffer
- **Org Link Follow**: `C-c C-o` on vault links triggers decrypt & copy via `org-link-set-parameters`
- **WebSocket Handler**: `Exhub.ResponseHandlers.ExhubVault` processes encrypt/decrypt via the existing WebSocket channel (same pattern as `exhub-tool`, `exhub-file`, etc.)
- **Zero Additional Configuration**: Reuses the existing `SECRET_VAULT_PASSWORD` — no new secrets or environment variables needed
- **Minor Mode**: `exhub-vault-mode` provides `C-c v` keybinding prefix; can be enabled globally or via `org-mode-hook`
- **New Files**: `exhub-vault.el` (Emacs client), `lib/exhub/response_handlers/exhub_vault.ex` (Elixir handler)
- **Modified Files**: `lib/exhub/default_response_handler.ex` (registered vault handler)
- **Full Docs**: [docs/modules/vault.md](docs/modules/vault.md)

## ACP Agent MCP Server (AI Coding Agents Integration)
- **New MCP Server**: `Exhub.MCP.AgentServer` provides an MCP-based bridge to ACP (Agent Communication Protocol) agents like Claude Code, Gemini CLI, OpenCode, and Codex
- **14 MCP Tools** across five categories:
  - **Lifecycle (5)**: `agent_initialize`, `agent_shutdown`, `agent_list_running`, `agent_get_status`, `agent_set_status` — spawn and manage agent processes
  - **Sessions (4)**: `agent_new_session`, `agent_load_session`, `agent_list_sessions`, `agent_close_session` — session lifecycle management
  - **Prompts (3)**: `agent_prompt_start` (non-blocking), `agent_prompt_events` (long-poll with collect window), `agent_cancel` — interact with agents via prompts
  - **Permissions (1)**: `agent_grant_permission` — operator mode for approving tool usage requests
  - **Modes (1)**: `agent_set_mode` — switch agent operating modes (auto/manual)
- **AgentStore GenServer**: `Exhub.MCP.Agent.Store` manages running agents with event queues, session tracking, and permission state
- **ACP Protocol Handler**: `Exhub.MCP.Agent.Handler` implements `ExMCP.ACP.Client.Handler` for session updates, permission requests, and file operations
- **Configuration**: Agent definitions loaded from `~/.config/exhub/agents.json` (override via `EXHUB_AGENTS_CONFIG` env var)
- **Multi-Agent Support**: Run multiple agents simultaneously with isolated sessions and event queues
- **Event-Driven Architecture**: Asynchronous event polling with waiter pattern for streaming responses
- **HTTP Endpoint**: Exposed at `/agent/mcp` for MCP protocol communication
- **Full Docs**: [docs/modules/agent-mcp.md](docs/modules/agent-mcp.md) and [docs/agent-mcp-quickstart.md](docs/agent-mcp-quickstart.md)

## Document Extraction (PDF, DOCX, Images via Gitee AI)
- **New MCP Server**: `Exhub.MCP.DocExtractServer` exposes document text extraction over MCP at `/doc-extract/mcp`
- **Gitee AI Backend**: Calls the Gitee AI Async Document Parse API (`https://api.moark.com/v1/async/documents/parse`) powered by PaddleOCR-VL-1.5 — no external scripts required
- **Async Polling Flow**: Submits a parse task, polls `https://api.moark.com/v1/task/{task_id}` every 5 seconds, up to 60 attempts (5-minute maximum), then returns the full extracted content
- **Supported Input**: Local file paths and remote http/https URLs
- **Supported Formats**: PDF, DOCX, DOC, PNG, JPG, JPEG, TIFF, BMP, GIF, WEBP, and other document/image types
- **Output Formats**: Markdown (default, layout-preserving) or plain text
- **Extended Timeout**: Transport `request_timeout` set to 300 s (5 minutes) to accommodate long-running async extractions
- **Shared API key**: Reuses the existing `giteeai_api_key` SecretVault entry — no new secrets needed if already configured
- **HTTP Endpoint**: Exposed at `/doc-extract/mcp`
- **Full Docs**: [docs/modules/doc-extract.md](docs/modules/doc-extract.md)

## Desktop MCP Server (Filesystem & Process Commander)
- **New MCP Server**: `Exhub.MCP.DesktopServer` exposes local filesystem and process management over MCP at `/desktop/mcp`
- **16 Tools** across three categories:
  - **Filesystem (8)**: `read_file`, `write_file`, `list_directory`, `delete_file`, `move_file`, `create_directory`, `get_file_info`, `edit_block`
  - **Search (1)**: `search_files` — ripgrep → grep → native Elixir fallback; per-match independent context windows (never merges overlapping windows)
  - **Process (7)**: `execute_command`, `start_process`, `read_process_output`, `kill_process`, `list_managed_processes`, `list_processes`, `terminate_process`
- **ProcessStore**: `Exhub.MCP.Desktop.ProcessStore` GenServer tracks long-running managed processes with automatic 1-hour inactivity cleanup
- **TOON Encoding**: All responses are TOON-encoded (30–60% token reduction vs JSON) with automatic JSON fallback
- **Path Expansion**: All `path` parameters support `~` and `~/...` expansion to the user home directory
- **edit_block highlights**: exact case-sensitive match, LF/CRLF/CR line-ending normalization, `expected_replacements` guard, fuzzy-match fallback with Levenshtein similarity score and character-level diff `{-removed-}{+added+}`, >50-line warning
- **search_files context fix**: `context_lines` parameter correctly slices an independent `±N` line window per match — overlapping windows between nearby matches never merge or broadcast to each other
- **Supervisor Integration**: `Exhub.MCP.Desktop.ProcessStore` and `Exhub.MCP.DesktopServer` registered in the application supervisor
- **HTTP Endpoint**: Exposed at `/desktop/mcp`
- **Unit Tests**: 47 tests across 9 test files in `test/exhub/mcp/tools/desktop/`
- **Full Docs**: [docs/desktop_mcp_server.md](docs/desktop_mcp_server.md) and [docs/modules/desktop.md](docs/modules/desktop.md)

## MCP Todo Server (Multi-Tenant Todo List Management)
- **New MCP Server**: `Exhub.MCP.TodoServer` exposes a multi-tenant todo list service over MCP at `/todo/mcp`
- **In-Memory ETS Store**: Backed by `Exhub.MCP.TodoStore` — a GenServer using an ETS table (`:todo_store`) for fast, concurrent reads
- **Automatic TTL Expiry**: Todo lists that have not been updated for more than **2 hours** are automatically purged; a cleanup task runs every **30 minutes**
- **Four MCP Tools**:
  - `set_items` — Initialise or overwrite a tenant's todo list (accepts `items` array + `initial_user_prompt`)
  - `get_items` — Retrieve a tenant's current todo list along with the original prompt and item count
  - `update_item_completion` — Set the `completed` flag of one or more items by name (single item or batch); returns the full updated list
  - `clear_items` — Remove all items from a tenant's list while keeping the tenant entry alive
- **Multi-Tenant Isolation**: Each tenant is identified by a `tenant_id` string; lists are fully isolated
- **No External Dependencies**: Pure in-memory implementation — no database, no API keys required
- **Supervisor Integration**: `Exhub.MCP.TodoStore` and `Exhub.MCP.TodoServer` registered in the application supervisor with streamable HTTP transport
- **HTTP Endpoint**: Exposed at `/todo/mcp` for MCP protocol communication
- **Full Docs**: [docs/modules/todo.md](docs/modules/todo.md)

## AI Image Generation
- **New MCP Server**: `Exhub.MCP.ImageGenServer` exposes AI image generation over MCP at `/image-gen/mcp`
- **Gitee AI Backend**: Calls the Gitee AI image generation API (OpenAI-compatible at `https://api.moark.com/v1/images/generations`) directly via HTTPoison — no external scripts required
- **5 Models Supported**:
  - `Qwen-Image` (default) — negative prompt + inference steps
  - `Kolors` — inference steps + guidance scale
  - `GLM-Image` — negative prompt + inference steps + guidance scale
  - `FLUX.2-dev` — negative prompt + inference steps + guidance scale
  - `HunyuanDiT-v1.2-Diffusers-Distilled` — negative prompt + inference steps + guidance scale
- **Per-model defaults**: Each model has sensible default `num_inference_steps` and `guidance_scale` values; unsupported params are silently filtered
- **10 output sizes**: From `256x256` to `2048x2048`, including landscape, portrait, and widescreen ratios
- **Shared API key**: Reuses the existing `giteeai_api_key` SecretVault entry — no new secrets needed if already configured
- **HTTP Endpoint**: Exposed at `/image-gen/mcp`
- **Full Docs**: [docs/modules/image-gen.md](docs/modules/image-gen.md)

## Browser Automation via kuri-agent
- **New MCP Server**: `Exhub.MCP.BrowserUseServer` exposes Chrome browser automation over MCP at `/browser-use/mcp`
- **Powered by kuri-agent**: Uses the `kuri-agent` CLI binary (Chrome CDP) via the `Exile` library for safe, back-pressure-aware process I/O
- **Tool Set** (6 focused tools replacing a single monolithic tool):
  - `browser_tabs`         — Discover open Chrome tabs, attach a session (`tabs` / `use` / `status`)
  - `browser_navigate`     — Navigate the browser (`go` / `back` / `forward` / `reload`)
  - `browser_inspect`      — Inspect page content with a11y snapshots, text extraction, JS eval, screenshots (`snap` / `text` / `eval` / `shot`)
  - `browser_interact`     — Interact with elements via `@eN` refs from a prior snap (`click` / `type` / `fill` / `select` / `hover` / `focus` / `scroll`)
  - `browser_security`     — Security testing: cookies, headers, full audit, storage dump, JWT scanning, authenticated fetch, IDOR probing
  - `browser_auth_headers` — Manage persistent CDP auth headers (`set_header` / `show_headers` / `clear_headers`)
- **Exile Integration**: Uses `Exile.stream/2` (not `stream!/2`) to tolerate non-zero exit codes from `kuri-agent` without raising
- **New Dependency**: `{:exile, "~> 0.10"}` added to `mix.exs`
- **Prerequisites**: `kuri-agent` binary must be on `PATH`. Chrome is now auto-managed by `KuriDaemon` — no manual startup required.
- **Full Docs**: [docs/modules/browser-use.md](docs/modules/browser-use.md)

## Archery SQL Audit Integration
- **New MCP Server**: New `Exhub.MCP.ArcheryServer` module providing MCP-compliant integration with the [Archery](https://github.com/hhyo/Archery) SQL audit platform
- **Active Tools**:
  - `get_instances` — retrieve the list of database instances
  - `get_databases` — list databases for a given instance
  - `query_execute` — execute read-only SQL queries (SELECT and safe operations only)
  - `get_query_history` — retrieve past query execution history
  - `get_resource_groups` — list available resource groups
  - `get_group_instances` — list instances belonging to a resource group
- **Temporarily Disabled Tools**: `sql_check`, `sql_review`, `get_workflow_list`, `get_workflow_detail`, `check_sql`, and `submit_workflow` are commented out pending further testing
- **HTTP Endpoint**: Exposed at `/archery/mcp` for MCP protocol communication
- **Configuration**: Configure via SecretVault:
  ```bash
  mix scr.insert dev archery_url "https://your-archery-instance.com"
  mix scr.insert dev archery_username "your-username"
  mix scr.insert dev archery_password "your-password"
  ```

## MCP Think/Plan Server
- **Think & Plan Tools**: New `Exhub.MCP.ThinkServer` module providing MCP-compliant reasoning scratchpad tools
- **Dual Tools**: `think` for recording reasoning thoughts and `plan` for outlining next steps
- **HTTP Endpoint**: Exposed at `/think/mcp` for MCP protocol communication
- **Supervisor Integration**: `Exhub.MCP.ThinkServer` registered in the application supervisor with streamable HTTP transport

### Persistent Scratchpad (upgrade from echo-only)
- **Per-session journal**: Both tools are now backed by `Exhub.MCP.Tools.Scratchpad` — each call appends its entry and returns all accumulated entries, giving the model consolidated working memory instead of echoing the single input back verbatim
- **JSON envelope**: Responses return `%{"recorded" => count, "scratchpad" => [...], "next" => nudge}`; the counter makes runaway thinking loops visible and the nudge directs the model to act on recorded state rather than re-think it
- **Bounded growth**: Entries are truncated to 2,000 characters and capped at 50 per tool (oldest dropped first); malformed arguments are normalized or replaced with a placeholder note instead of raising
- ~~**No new supervision children**: State lives in the Anubis session frame's assigns (`:think_notes` / `:plan_steps`)~~ — superseded by the store-backed fix below; frame assigns never persisted under the concurrent dispatcher.

## MCP Web Tools Server
- **Web Search & Fetch**: New `Exhub.MCP.WebToolsServer` module providing MCP-compliant web search and content fetching
- **Gitee AI Integration**: Web search powered by Gitee AI's web search API
- **Dual Tools**: `web_search` for AI-powered web searches and `web_fetch` for URL/file content retrieval
- **JavaScript Rendering**: `web_fetch` supports a `render_js` option that uses the Kuri browser daemon to load pages in headless Chrome, poll for meaningful content (1s interval, 10s max), and extract rendered text — ideal for SPAs and JS-heavy pages
- **Kuri Integration**: Reuses `Exhub.KuriDaemon` for browser lifecycle; authenticates via `KuriDaemon.api_token/0` (Bearer token from env or `~/.kuri/api.token`)
- **HTTP Endpoint**: Exposed at `/web-tools/mcp` for MCP protocol communication
- **Timeout Configuration**: Increased MCP transport timeout to 120s for long-running web operations
- **Schema Fix**: Fixed `count` parameter type from `:number` to `:integer` for proper validation

## Health Check Feature
- **URL Monitoring**: New `Exhub.HealthCheck` module monitors target URLs with scheduled checks
- **Webhook Notifications**: Supports Feishu/Lark and generic webhook providers for failure alerts
- **Flexible Configuration**: Configure multiple targets with custom expected status codes, timeouts, and HTTP methods
- **Quantum Scheduler Integration**: Uses cron syntax for scheduling health check intervals
- **Provider Support**: Built-in support for Feishu bot webhooks and generic JSON webhooks

## Habit Management Feature
- **MCP-Based Storage**: New `Exhub.MCP.HabitServer` and `Exhub.MCP.HabitStore` modules provide MCP-compliant habit management
- **Persistent Storage**: Habits stored in `~/.config/exhub/habits.json` with atomic writes
- **Protected Keys**: Automatically protects sensitive keys (user_id, email, api_key, password, secret, token)
- **MCP Tools**: Two tools available — `read_habits` for querying and `update_habits` for modifications
- **Metadata Support**: Each habit includes modifiable status, description, category, and timestamps
- **HTTP Endpoint**: Exposed at `/mcp` for MCP protocol communication

## Dependency Updates
- **Hermes MCP**: Updated from git dependency to hex package `~> 0.14.1`
- **Hermes Client API**: Updated to use `Hermes.Client.Base` module for tool operations

## Mac Keep Alive Feature
- **Bluetooth Connection Maintenance**: New `Exhub.MacKeepAlive` module automatically maintains Bluetooth connections using Quantum scheduler
- **Scheduled Health Checks**: Runs periodic connection checks every 5 minutes (configurable via cron syntax)
- **Device Management**: Connects to configured Bluetooth devices by name to prevent disconnection
- **macOS Integration**: Uses `blueutil` for Bluetooth operations on macOS
- **Configuration**: Set `device_name` in config to enable automatic reconnection

## Dependencies Update
- **Quantum Scheduler**: Added `{:quantum, "~> 3.0"}` for job scheduling capabilities
- **Supporting Dependencies**: Added `crontab`, `gen_stage`, and `telemetry_registry` for quantum requirements

## Configuration Improvements
- **DRY Configuration Approach**: Common API base and key values are now stored in variables for easier maintenance
- **Enhanced LLM Support**: Added support for new models including:
  - `qwen3-next-80b-a3b-instruct`
  - `deepseek-v3_1-terminus`
  - `deepseek-v3.2-exp`
  - `glm-4.6`

## Advanced Configuration Management
- **Improved LLM Config Server**: Enhanced validation, error handling, and type specifications
- **Better State Management**: Robust configuration state handling with fallback mechanisms
- **Type Safety**: Added proper type specifications for better code reliability

## Router Enhancements
- **Extended Model Support**: Updated router to support the new `qwen3-next-80b-a3b-instruct` model
- **Consistent API Mapping**: Improved API base and key mapping for all supported models
