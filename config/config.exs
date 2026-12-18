import Config

config :elixir, :time_zone_database, Tzdata.TimeZoneDatabase

config :exhub, :shell, "zsh"

# Gitee AI (moark) token pool: two billing-mode access tokens plus the
# weighted cost model that selects between them. A request uses the token-based
# pool when `token * context_tokens < request`, and the request-based pool
# otherwise. Override in runtime.exs.
config :exhub,
  giteeai_token_api_key: "",
  giteeai_request_api_key: "",
  giteeai_pool_threshold: 64_000

# Optional pool weights (see Exhub.Router.TokenPool.weights/0). Defaults to
# `%{token: 1.0, request: giteeai_pool_threshold}` — the 64k break-even.
# Raise `:token` to prefer the token-based pool for smaller contexts, e.g.:
#   config :exhub, giteeai_pool_weights: %{token: 2.0, request: 64_000.0}

# Dedicated LLM for the exhub-translate module. Set to a name from the `llms`
# config map (e.g. "codestral/codestral-latest"); nil (default) → the default
# LLM model. Per-call override via opts[:llm] takes precedence.
# Override in runtime.exs or via the EXHUB_TRANSLATE_LLM env var.
config :exhub, :translate_llm, "openai/HY-MT3-7B"

# Obsidian vault path for the Brain MCP server.
# Override in runtime.exs or environment-specific config.
config :exhub, :obsidian_vault_path, "~/GTD/PKB"

# `probe` binary used by the Desktop `search_files` tool's semantic mode.
# Different probe builds rank results differently and run at noticeably
# different speeds — the npm-bundled build (~/.bun/bin/probe) is ~2.5x slower
# and returns ~2x the output tokens of the native build — so pin the binary
# instead of relying on PATH resolution order. Set to nil to fall back to the
# first `probe` on the system PATH.
config :exhub, :probe_binary, "/usr/local/bin/probe"

# Unified computer-use MCP server (nanocua only; axcli retired). The raw
# nanocua/mac-use servers are not registered in the hub; this server owns a
# private nanocua client. `command: nil` resolves ~/Applications/nanocua.app
# or $NANOCUA_BIN.
config :exhub, Exhub.MCP.ComputerUse.Nanocua,
  command: nil,
  args: ["mcp"]

# Lua code mode (the `lua` MCP server at `/lua/mcp`, tool `code_mode`): evaluate
# a Lua 5.3 snippet that calls visible MCP tools as functions, in a
# resource-bounded sandbox. Engine: `Exhub.Lua.Engine`. Set `enabled: false` to
# turn the tool into an error. See `docs/modules/lua.md`.
config :exhub, :lua,
  enabled: true,
  # Match the server's `request_timeout` (600s) so the sandbox times out
  # gracefully before the transport hard-kills the request.
  timeout_ms: 600_000,
  max_instructions: 5_000_000,
  max_call_depth: 200,
  max_heap_size: 268_435_456,
  max_string_bytes: 8_388_608,
  # When a result exceeds `max_output_chars`, the full output is written to a
  # temp file and its path returned alongside the truncated prefix, so the
  # caller can read it back later. Set `spill_truncated: false` to disable, or
  # `spill_dir` to choose the directory (nil → `System.tmp_dir!()`).
  max_output_chars: 100_000,
  spill_truncated: true,
  spill_dir: nil,
  max_concurrency: 8,
  raise_on_tool_error: true,
  # A snippet that fails to compile only because of a JSON-style table key
  # (`{key: value}`) or a backtick string is rewritten and retried once; the
  # result is prefixed with `note: auto-repaired …`. Set false to see the raw
  # SyntaxError instead.
  auto_repair: true,
  # How much of the tool catalog the MCP `code_mode` description inlines:
  # `:on_demand` (default) keeps the description short and routes discovery
  # through the `help` / `retrieve_tools` / `describe_tool` helpers, so the
  # catalog is pulled when needed instead of on every request; `:inline` embeds
  # the namespace catalog in the description.
  tool_docs: :on_demand,
  exclude_servers: ["mcp-hub", "lua"]

# LangChain chat surface (the `llm` MCP server at `/llm/mcp`: `models`, `chat`,
# `chat_json`). Reachable from Lua code mode as `llm.chat({...})`. Backed by
# `Exhub.Llm.Client`; model names resolve through `Exhub.Llm.LlmConfigServer`.
# `allowed_models: nil` permits every configured model; a list (full or bare
# names) turns `chat` into an allow-list. Set `enabled: false` to disable.
config :exhub, :llm_tool,
  enabled: true,
  allowed_models: nil,
  default_max_tokens: 4096,
  default_timeout_ms: 180_000,
  max_timeout_ms: 600_000

# Brain vault search ranking defaults. Tunable per-call via brain_search_vault
# `fusion`/`weights`/`min_score` params, which are merged over these defaults.
config :exhub, :brain_ranking, %{
  "fusion" => "weighted_sum",
  "weights" => %{
    "bm25" => 0.4,
    "title_match" => 0.25,
    "tag_match" => 0.15,
    "freshness" => 0.1,
    "link_authority" => 0.1,
    "semantic" => 0.3
  },
  "min_score" => 0.0
}

# Brain vault search policies. A policy bundles retrieval + ranking
# hyper-parameters; the default ("auto") picks a policy from query heuristics.
#   - "default_policy": "auto" | any built-in/custom policy name
#   - "semantic_autodetect": allow conversational queries to auto-enable vector
#     search (requires a configured embedding provider under :brain_rag)
#   - "policies": custom/overridden policies, deep-merged over built-ins of the
#     same name (built-ins: balanced, keyword, semantic, recency, filename)
config :exhub, :brain_search, %{
  "default_policy" => "auto",
  "semantic_autodetect" => true,
  "policies" => %{}
}

# Memory layer — a Beacon-style, review-gated memory loop built on the Brain
# vault (notes under `vault_folder`) and Smart Decide (System One).
#   - `vault_folder`/`skill_folder`: where memories and promoted skills live,
#     relative to the Obsidian vault.
#   - `kinds`/`statuses`: allowed lifecycle values.
#   - `evaluator`: System One question gate (never approves anything itself).
#   - `recall`: default recall limit and Smart Decide relevance pass.
config :exhub, :memory,
  vault_folder: "memory",
  skill_folder: "memory/skills",
  kinds: ~w(workflow correction debugging_pattern gotcha convention),
  statuses: ~w(candidate approved rejected superseded),
  evaluator: [
    enabled: true,
    model: "Intern-Decision-4B",
    task_success_min: 0.50,
    mean_min: 0.60,
    state_char_limit: 16_000
  ],
  recall: [
    limit: 5,
    filter: true
  ]

# Toonflow — native AI short-drama pipeline (novel → script → storyboard →
# image → video → export). Projects live under `root_dir` (default
# ~/.config/exhub/toonflow). See docs/modules/toonflow.md and
# docs/plans/2026-09-30-toonflow-design.md.
config :exhub, :toonflow, %{
  "root_dir" => nil,
  "agents" => %{
    "script" => "deepseek-v4.1-flash",
    "director" => "deepseek-v4.1-flash",
    "qa" => "deepseek-v4.1-flash"
  },
  "media" => %{
    # Multi-reference frames go through the multipart `/images/edits` endpoint,
    # which accepts the project's character sheets; the Qwen models inline
    # base64 into `/images/generations`, which MoArk's IP filter rejects for
    # anime character art. Slower (~1 min/frame) but on-model.
    "image_model" => "gpt-image-2",
    "video_model" => "MiniMax-H3",
    # Vision model behind the cast tab's 反推提示词 (`Exhub.Toonflow.Reverse`):
    # one MoArk chat request with the sheet as a data-URI image.
    "vision_model" => "deepseek-v4.1-flash",
    # TTS default: MoArk's streaming WebSocket endpoint (`Exhub.TTS.Realtime`).
    # Verified live 2026-10-25: `TeleTTS-Bidirectional-Mandarin` honours the full
    # voice catalogue; `TeleTTS-MultiDialect` answered `TELEAI_WS_CLOSED` (1002)
    # and `TeleTTS-Mandarin` rejects `voice`. The Gitee AI sync models
    # (`Step-Audio-TTS-3B`, ...) remain available via `Exhub.TTS.Sync`.
    "tts_model" => "TeleTTS-Bidirectional-Mandarin",
    "tts_voice" => "guangzhounv",
    # Per-character voices: a shot's `meta.speaker` (else its only character)
    # picks an entry here, so each character can sound different. MoArk's
    # TeleTTS catalogue has a single male voice (`lucas`; the rest are dialect
    # female voices), so the male speakers of `cross-naruto18-op` share it and
    # are told apart by `speech_rate`.
    "voice_map" => %{
      "漩涡鸣人" => %{"voice" => "lucas", "speech_rate" => 1.05},
      "老盐" => %{"voice" => "lucas", "speech_rate" => 0.75},
      "瞭望手" => %{"voice" => "lucas", "speech_rate" => 1.35},
      "人造人18号" => %{"voice" => "shanghainv", "speech_rate" => 0.95},
      "小铃" => %{"voice" => "dongbeinv", "speech_rate" => 1.15}
    },
    # No narration voiceover: only shots that have dialogue are voiced.
    "tts_narration" => false,
    # Start/end keyframes: when true the pipeline `keyframes` stage renders
    # per-shot first/last frames, and `videos` feeds the end frame to `fl2va`.
    "keyframes" => true,
    "last_frame" => true,
    # Default number of cells in a `toonflow_generate_shot_candidates` grid
    # (9 → a 3×3 grid). Candidate grids are opt-in per tool call.
    "candidates" => 9,
    # The `videos` stage polls the MoArk async task for a result; a MiniMax-H3
    # clip routinely takes 3–8 minutes, so widen the budget as needed.
    "video_poll_interval_ms" => 10_000,
    "video_poll_attempts" => 110
  },
  "prompts" => %{
    # Per-project prompt overrides win over the shipped priv/toonflow/prompts.
    "overrides" => true
  },
  "memory" => %{
    "enabled" => true,
    "index_path" => nil,
    "embedding_model" => "text-embedding-3-small",
    "dim" => 1536
  },
  "assembly" => %{
    "ffmpeg_path" => "ffmpeg",
    "subtitles" => true,
    # Cross-dissolve between clips, in seconds (0 = hard cuts only). A join is
    # shortened by this much and the subtitle/voice timeline follows it; keep the
    # value a whole number of frames (0.125 = 3 frames at 24 fps) so the joins do
    # not stretch the episode.
    "transition_seconds" => 0.125,
    # Gain applied to each clip's own audio before the voiceover is mixed over
    # it — the ambience bed that keeps a cut from dropping into silence.
    "ambience_gain" => 0.15
  },
  "ui" => %{
    "enabled" => true,
    "tick_ms" => 5000,
    # Mutating REST endpoints (create project / run pipeline / edit shot /
    # render / AI assist) are loopback-only by default — the app is also
    # reachable over the VPN. The host's own interface addresses always pass;
    # add IPv4 CIDRs (or bare addresses) for trusted remote devices here.
    "require_local" => true,
    "allowed_networks" => ["10.7.0.0/24"]
  }
}

# Brain RAG (semantic/vector search) configuration.
# Provider is "openai" (default) or "gitee_ai" (moark endpoint).
# - For "openai", the API key comes from :exhub -> :openai_api_key.
# - For "gitee_ai", the API key comes from :exhub -> :giteeai_api_key.
#
# Model: Qwen3-Embedding-4B (1024-dim) — recommended for this vault because
# ~48% of notes contain Chinese and Qwen3-Embedding is natively bilingual
# (中英双语) with a 32k token context window. Free to use on moark.
config :exhub, :brain_rag, %{
  "provider" => "gitee_ai",
  "embedding_model" => "Qwen3-Embedding-4B",
  "api_base" => "https://api.moark.com/v1",
  "dim" => 1024,
  # index_path defaults to ~/.config/exhub/brain_index.db if unset
  "batch_size" => 16,
  "max_chars" => 2000,
  "min_chars" => 32
}

config :exhub, :proxy_providers, ["openrouter"]

config :exhub, :secret_vault,
  default: [
    password: System.get_env("SECRET_VAULT_PASSWORD", "")
  ]

# secrets_dir: "priv/secrets"

# Brain index refresh — daily incremental rebuild of the vector index
# (Runs at 3:00 AM by default; change the cron expression as needed.)
config :exhub, Exhub.BrainIndexRefresh,
  jobs: [
    daily: [schedule: "0 3 * * *", task: {Exhub.BrainIndexRefresh, :run_refresh, []}]
  ]

# Brain vault search: Smart Decide (System One) relevance filter applied after
# the ranked candidate pool in `brain_search_vault`.
#   - `enabled`: master switch (per-call override via `brain_search_vault.filter`)
#   - `candidate_limit`: ranked pool judged when filtering (>= the policy's `top_n`)
#   - `max_concurrency`: concurrent System One requests (one note per request)
#   - `threshold`: minimum `noul` probability to keep a note
#   - `state_char_limit`/`query_char_limit`: truncation to fit the model's
#     input budget (~3 chars/token for code, ~4.3 for prose)
#   - `model`: System One model id (default Intern-Decision-4B; e.g.
#     laya-multilingual, APUS-OpenJev-v1-9B)
#   - `fallback`: return the ranked pool when nothing is judged relevant
# In-code defaults in `Exhub.MCP.Brain.Search.Relevance` apply for any missing key.
config :exhub, Exhub.MCP.Brain.Search.Relevance,
  enabled: true,
  candidate_limit: 20,
  max_concurrency: 20,
  threshold: 0.5,
  timeout: 30_000,
  state_char_limit: 18000,
  query_char_limit: 3200,
  fallback: true

# MCP Hub tool retrieval: Smart Decide (System One) relevance filter applied
# after the TF-IDF candidate search in `retrieve_tools`.
#   - `enabled`: master switch (per-call override via `retrieve_tools.filter`)
#   - `candidate_limit`: TF-IDF pool judged when filtering (>= the tool's `limit`)
#   - `max_concurrency`: concurrent System One requests (one tool per request)
#   - `threshold`: minimum `noul` probability to keep a tool
#   - `state_char_limit`/`query_char_limit`: truncation to fit the model's
#     input budget (~3 chars/token for code, ~4.3 for prose)
#   - `exclude_servers`: servers never offered as candidates (the hub's own
#     search tools); `smart-decide` is left in so it stays discoverable
#   - `model`: System One model id (default Intern-Decision-4B; e.g.
#     laya-multilingual, APUS-OpenJev-v1-9B)
#   - `fallback`: return the TF-IDF pool when nothing is judged relevant
# In-code defaults in `Exhub.MCP.Hub.ToolRelevance` apply for any missing key.
config :exhub, Exhub.MCP.Hub.ToolRelevance,
  enabled: true,
  candidate_limit: 30,
  max_concurrency: 20,
  threshold: 0.5,
  timeout: 30_000,
  state_char_limit: 18000,
  query_char_limit: 3200,
  exclude_servers: ["mcp-hub"],
  fallback: true

# Unified diffs: Smart Decide (System One) relevance filter applied to diff
# hunks when a review focus is supplied. Used by the Gitee dashboard's pull
# request diff (`f`/`F` in `exhub-gitee-dashboard-diff-mode`) and by the
# general `exhub-diff-filter` command for normal Magit diff buffers (which
# calls `POST /diff/filter`).
#   - `enabled`: master switch
#   - `model`: System One model id (default d3-flash)
#   - `threshold`: minimum `noul` probability to keep a hunk
#   - `max_concurrency`: concurrent System One requests (one hunk per request)
#   - `timeout`: per-request timeout in milliseconds
#   - `state_char_limit`: max characters of a hunk sent as the decision state
#   - `purpose_char_limit`: max characters of the review focus in `instructions`
#   - `max_hunks`: skip filtering (return the full diff) above this many hunks
#   - `fallback`: return the full diff when nothing is judged relevant
# In-code defaults in `Exhub.DiffFilter` apply for any missing key.
config :exhub, Exhub.DiffFilter,
  enabled: true,
  model: "d3-flash",
  threshold: 0.5,
  max_concurrency: 8,
  timeout: 30_000,
  state_char_limit: 6000,
  purpose_char_limit: 2000,
  max_hunks: 120,
  fallback: true

# Browser Agent — Jev-style loop over kuri (observation/interaction) and
# Smart Decide (operation + target policy).
#   - `backend`: `:http` drives the ExHub-managed kuri daemon, whose HTTP API
#     keeps accessibility refs server-side so CLICK/TYPE_TEXT resolve; `:cli`
#     shells out to `kuri-agent`, which assigns refs per process and therefore
#     cannot act on a ref printed by an earlier snapshot.
#   - `model`: System One decision model for the operation/target choice.
#     Defaults to `d3-turbo`, the only model with no error on ExHub's 32-case
#     labelled browser-agent sweep (bench/browser_agent_findings.md); the
#     `APUS-OpenJev` runners-up are ~1.7x faster and one case behind.
#   - `Exhub.BrowserAgent.TextHelper` `endpoint`/`model`: the OpenAI-compatible
#     chat model used to write TYPE_TEXT field values; uses the shared
#     :giteeai_api_key, and its in-code defaults apply for any missing key.
config :exhub, Exhub.BrowserAgent, backend: :http, model: "d3-turbo"

config :exhub, Exhub.BrowserAgent.TextHelper,
  endpoint: "https://api.moark.com/v1/chat/completions",
  model: "deepseek-v4.1-flash"

# Web tools: Smart Decide (System One) relevance filter applied to the web
# search result pages returned by `web_search`.
#   - `enabled`: master switch (per-call override via `web_search.filter`)
#   - `candidate_limit`: API pool judged when filtering (>= the tool's `count`)
#   - `max_concurrency`: concurrent System One requests (one result per request)
#   - `threshold`: minimum `noul` probability to keep a result. Measured
#     judgments are strongly bimodal (relevant >= 0.95, irrelevant <= 0.27),
#     so 0.7 sits inside that gap and discards the instruction's "unsure -> yes"
#     borderline band without dropping on-topic results.
#   - `state_char_limit`/`query_char_limit`: truncation to fit the model's
#     input budget (~3 chars/token for code, ~4.3 for prose)
#   - `model`: System One model id (default Intern-Decision-4B; e.g. APUS-OpenJev-v1-9B for 128K)
#   - `fallback`: return the raw search results when nothing is judged relevant
# In-code defaults in `Exhub.MCP.WebTools.Relevance` apply for any missing key.
config :exhub, Exhub.MCP.WebTools.Relevance,
  enabled: true,
  candidate_limit: 20,
  max_concurrency: 20,
  threshold: 0.7,
  timeout: 30_000,
  state_char_limit: 18000,
  query_char_limit: 3200,
  fallback: true

# Desktop `search_files`: Smart Decide (System One) relevance filter applied to
# the probe semantic-search code blocks. The judged task is the call's
# `purpose` (falling back to `query`).
#   - `enabled`: master switch (per-call override via `search_files.filter`)
#   - `candidate_limit`: probe result pool judged when filtering (>= `max_results`)
#   - `max_concurrency`: concurrent System One requests (one code block per request)
#   - `threshold`: minimum `noul` probability to keep a code block
#   - `state_char_limit`: max characters of code sent as `state` when judging
#   - `max_judgeable_chars`: a candidate whose state exceeds this is kept unjudged
#     rather than judged on truncated code
#   - `query_char_limit`: max characters of the task embedded in the question
#   - `model`: System One model id (default Intern-Decision-4B; e.g. APUS-OpenJev-v1-9B for 128K)
#   - `fallback`: return the ranked pool when nothing is judged relevant
# In-code defaults in `Exhub.MCP.Desktop.Search.Relevance` apply for any missing key.
config :exhub, Exhub.MCP.Desktop.Search.Relevance,
  enabled: true,
  candidate_limit: 20,
  max_concurrency: 20,
  threshold: 0.5,
  timeout: 30_000,
  state_char_limit: 18000,
  max_judgeable_chars: 24000,
  query_char_limit: 3200,
  fallback: true

# Desktop shell tool (`execute_command`): decide whether a command requires a
# `working_dir` before running it in the server's cwd.
# Commands that specify their own location (absolute/~ paths, or `cd`) are
# resolved locally; every other command is judged by a Smart Decide (System One)
# `noul` question, with the deterministic `Exhub.MCP.Desktop.Helpers` heuristic
# as the failure fallback (fail closed).
#   - `enabled`: master switch (falls back to the pure heuristic when false)
#   - `threshold`: minimum `noul` probability to require a `working_dir`
#   - `timeout`: per-request timeout in milliseconds
#   - `cache_ttl_ms`: how long a verdict is cached per command string
#   - `cache_limit`: clear the cache when it grows past this many entries
# In-code defaults in `Exhub.MCP.Desktop.WorkingDir` apply for any missing key.
config :exhub, Exhub.MCP.Desktop.WorkingDir,
  enabled: true,
  threshold: 0.5,
  timeout: 30_000,
  cache_ttl_ms: 60_000,
  cache_limit: 2000

# Desktop cost gate (`search_files`, `list_directory`, `execute_command`):
# refuse a call before it runs when it looks set to scan the
# whole home directory or disk (a `~`/`/`/`/Users` path, or a `find ~` /
# `grep -r /` command). Blatant cases are refused deterministically; the rest
# are judged by a Smart Decide (System One) `noul` question, and a failed/disabled
# judgment falls back to allowing the call (fail open).
#   - `enabled`: master switch (off ⇒ only the deterministic fast path refuses)
#   - `model`: System One model id. Defaults to `d3-turbo`, picked by a labeled
#     accuracy sweep over the whole decision family (17/18 on the tuning set,
#     11/11 on a held-out set, 0 missed expensive scans — the only model with no
#     error on either), over the Smart Decide default
#   - `threshold`: minimum `noul` probability to refuse (`0.5`; `d3-turbo`
#     separates cleanly, cheap ≤ 0.29 / expensive ≥ 0.82, so no tuning needed)
#   - `timeout`: per-request timeout in milliseconds
#   - `cache_ttl_ms`/`cache_limit`: per-`{tool, arguments}` verdict cache
#   - `guarded_tools`: tool names the gate applies to
#   - `always_allow`: tool names never gated (broad scans the operator wants)
# In-code defaults in `Exhub.MCP.Desktop.CostGuard` apply for any missing key.
config :exhub, Exhub.MCP.Desktop.CostGuard,
  enabled: true,
  model: "d3-turbo",
  threshold: 0.5,
  timeout: 30_000,
  cache_ttl_ms: 60_000,
  cache_limit: 2000,
  guarded_tools: ~w(search_files list_directory execute_command),
  always_allow: []

# Desktop secret gate (`read_file`, `read_multiple_files`, `search_files`,
# `execute_command`): refuse a call before it runs when it looks
# set to expose a secret — a credential, private key, envless vault value, or a
# production/release config — into the tool result. Blatant cases (the `envless`
# value-printing CLI, an environment dump, a `.env`/key/`secrets/` path,
# `config/runtime.exs`) are refused deterministically; the rest are judged by a
# Smart Decide (System One) `noul` question, and a failed/disabled judgment falls
# back to allowing the call (fail open).
#   - `enabled`: master switch (off ⇒ only the deterministic fast path refuses)
#   - `model`: System One model id. Defaults to `d3-turbo` — the only model with
#     no error on this task across the tuning and held-out sweeps (18/18 and
#     12/12), where the previous pick `SemIf-OpenJev-4B` scored 16/18 and 7/12.
#     The ranking is task-specific: do not copy the cost gate's tuning blindly.
#   - `threshold`: minimum `noul` probability to refuse (`0.45`, tuned to the
#     model: its worst non-secret case is 0.36, its weakest secret 0.55)
#   - `timeout`: per-request timeout in milliseconds
#   - `cache_ttl_ms`/`cache_limit`: per-`{tool, arguments}` verdict cache
#   - `guarded_tools`: tool names the gate applies to
#   - `always_allow`: tool names never gated
#   - `vault_roots`: envless vault roots whose `.envless/`/`secrets/` subtrees are
#     refused (default: `$ENVLESS_ROOT`, else `~/GTD`)
# In-code defaults in `Exhub.MCP.Desktop.SecretGuard` apply for any missing key.
config :exhub, Exhub.MCP.Desktop.SecretGuard,
  enabled: true,
  model: "d3-turbo",
  threshold: 0.45,
  timeout: 30_000,
  cache_ttl_ms: 60_000,
  cache_limit: 2000,
  guarded_tools: ~w(read_file read_multiple_files execute_command search_files),
  always_allow: []

# In-band PII redaction for LLM-bound text (`Exhub.Redaction`). Every model
# request that leaves the machine — through `Exhub.ProxyPlug` or the direct
# LangChain paths (`Exhub.Llm.Client`, `Exhub.Llm.Chain`, `/v1/messages`) — has
# emails, phones, Luhn-valid card numbers, anchored IDs, and secret-shaped
# tokens replaced with stable numbered placeholders (`[EMAIL_1]`) before it is
# forwarded. Placeholders are interned by HMAC fingerprint in
# `Exhub.Redaction.Store`; plaintext is never stored. Code (FIM) is exempt.
#   - `enabled`: master switch (off ⇒ bodies are forwarded untouched)
#   - `email`/`phone`/`card`/`id`/`tokens`: per-detector switches
#   - `max_identity_entries`: cap on interned identities per VM boot; beyond it
#     new values redact to `KIND_0` without growing the table
#   - `email_allowlist`: domains never redacted. Defaults cover RFC 2606 dev
#     domains plus `github.com`, because `git@github.com` is a remote URL in
#     code and diffs, not personal data
#   - `drop_credentialed_image_urls`: drop remote image/file parts whose URL
#     carries userinfo or a credential-ish query parameter
# Per-request escape hatch: `x-exhub-pii-redaction: off` on a proxied request.
# In-code defaults in `Exhub.Redaction` apply for any missing key.
config :exhub, Exhub.Redaction,
  enabled: true,
  email: true,
  phone: true,
  card: true,
  id: true,
  tokens: true,
  max_identity_entries: 1024,
  drop_credentialed_image_urls: true,
  # Preview page on its own loopback listener: `http://127.0.0.1:9070/`.
  # It runs the real `redact/1`/`redact_body/1` path, so what it shows is what
  # the proxy forwards. Never bind it to 0.0.0.0 — the page echoes back whatever
  # is pasted into it. Off ⇒ no listener is started.
  ui_enabled: true,
  ui_port: 9070

# Network counterpart of the working-dir gate: after a failed outbound command,
# `Exhub.MCP.Desktop.ProxyEnv` decides whether to retry it with HTTP(S) proxy
# variables in the child's environment only (never persisted).
#   - `enabled`: master switch (off ⇒ the tool never retries or touches env)
#   - `mode`: `:on_fail` (default; judge only after a proxy-shaped failure) or
#     `:pre` (also pre-inject for the non-blocking path, which cannot observe output)
#   - `proxy_url`: the candidate proxy; when unset, an exported HTTPS_PROXY is
#     used, then `fallback_proxies` (a live local proxy such as Clash)
#   - `fallback_proxies`: loopback candidates, each TCP-probed before use
#   - `no_proxy`: extra always-direct domains, merged with existing NO_PROXY
#   - `min_confidence`: below this `needs_proxy` probability the model is
#     treated as abstaining and nothing is injected
#   - `max_leak_risk`: `leak_risk` score (0–3) above which injection is refused
#   - `probe_timeout_ms`: TCP reachability probe budget per candidate
# In-code defaults in `Exhub.MCP.Desktop.ProxyEnv` apply for any missing key.
config :exhub, Exhub.MCP.Desktop.ProxyEnv,
  enabled: true,
  mode: :on_fail,
  proxy_url: nil,
  # Mechanical bypass only: a proxy env with no loopback exemption breaks local
  # sockets (Docker, dev servers, health checks). Domain-specific bypass is NOT
  # configured here — the operator's proxy inventory is passed to the model as
  # advisory notes below, because a `no_proxy` list is reference information,
  # not a policy the judge has to obey.
  no_proxy: [],
  # Default premise in every question: mainland-China egress, overseas blocked
  # directly, a local proxy is the intended path. Measured: without it a genuine
  # `curl https://www.google.com` timeout scored needs_proxy 0.033; with it, 0.992.
  # The sentence lives in `@mainland_premise` (proxy_env.ex) so it stays the
  # default; set `network_premise:` here to reword it, or to nil on a host with
  # unrestricted egress.
  # network_premise: nil,
  # knowledge-base/ci-proxy-usage-guide.md + preferences/network-proxy.md, as
  # facts the model may weigh (HTTPS_PROXY/HTTP_PROXY are set to the chosen
  # candidate anyway).
  network_notes:
    "Clash listens on 127.0.0.1:7890 (personal overseas egress); the CI box has an " <>
      "HTTPS CONNECT proxy at hj.runjs.cn:31443 (port 31443, not 443). Historically a " <>
      "proxy broke TLS to *.runjs.cn and api.moark.com/ai.gitee.com were reachable " <>
      "directly, so those were previously bypassed — treat that as history, judge from " <>
      "the measured probe.",
  target_probe: true,
  target_probe_timeout_ms: 1_500,
  min_confidence: 0.6,
  max_leak_risk: 2.0,
  timeout: 30_000,
  probe_timeout_ms: 50,
  cache_ttl_ms: 600_000,
  cache_limit: 2000

# HTTP counterpart of the proxy-environment gate. `web_fetch` no longer attaches
# `:exhub, :proxy` to every request: it starts direct, and `Exhub.MCP.WebTools.Proxy`
# escalates a failure that looks like a blocked route (timeout, refused/reset,
# DNS or TLS breakage) to one Smart Decide call that may approve a single retry
# through a proxy it judged reachable. An HTTP status or a rejected certificate
# is never a proxy candidate.
#   - `enabled`: off ⇒ the legacy behaviour — the static `:exhub, :proxy` on
#     every request, with no model call and no direct fallback
#   - `shared_proxy_candidate`: offer `:exhub, :proxy` (the egress proxy the
#     router's LLM routes use) as the first candidate to the decision. ProxyEnv
#     does not read that key itself.
# Mode (`:on_fail`/`:pre`), thresholds, the network premise and notes, probe
# budgets and the shared verdict cache are inherited from ProxyEnv above.
config :exhub, Exhub.MCP.WebTools.Proxy,
  enabled: true,
  shared_proxy_candidate: true

# Mask values stored in SecretVault inside MCP tool responses (see
# Exhub.Redaction.Vault). `min_secret_len` keeps short values (a username, an
# URL) from rewriting ordinary output; `exclude_keys` opts a key out entirely.
config :exhub, Exhub.Redaction.Vault,
  enabled: true,
  min_secret_len: 12,
  exclude_keys: []

import_config "#{config_env()}.exs"
