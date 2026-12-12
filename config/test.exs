import Config

# Use a random available port during tests to avoid conflicts with a running dev instance.
config :exhub, :port, 0

# Keep tool-response secret masking deterministic. The repo ships a
# priv/secret_vault, so a shell that exports SECRET_VAULT_PASSWORD would let a
# test decrypt real values and mask them. The feature is exercised directly with
# injected entries in test/exhub/redaction/vault_test.exs and end-to-end in the
# dispatcher test, which re-enables it for the duration of one test.
config :exhub, Exhub.Redaction.Vault, enabled: false

# Keep Brain vault search deterministic and offline in tests: the Smart Decide
# relevance filter is exercised directly (with an injected decider) in
# test/exhub/mcp/brain/search/relevance_test.exs.
config :exhub, Exhub.MCP.Brain.Search.Relevance, enabled: false

# Keep the diff purpose filter offline and deterministic: it calls Smart
# Decide only when a review purpose is supplied, and is exercised directly with
# an injected decider in test/exhub/diff_filter_test.exs.
config :exhub, Exhub.DiffFilter, enabled: false

# Likewise for Desktop `search_files` semantic mode: disable the Smart Decide
# relevance filter by default so the probe-backed tool tests stay offline. The
# filter is exercised directly (with an injected decider) in
# test/exhub/mcp/desktop/search/relevance_test.exs and
# test/exhub/mcp/tools/desktop/search_files_filter_test.exs.
config :exhub, Exhub.MCP.Desktop.Search.Relevance, enabled: false

# Likewise for the Desktop shell tools' working-dir gate: disable the Smart
# Decide decision by default so `execute_command` tests stay
# offline and deterministic. The gate is exercised directly (with an injected
# decider) in test/exhub/mcp/tools/desktop/working_dir_test.exs.
config :exhub, Exhub.MCP.Desktop.WorkingDir, enabled: false

# Likewise for the Desktop cost gate (`search_files`, `list_directory`,
# `execute_command`): disable the Smart Decide layer by default
# so tool tests stay offline and deterministic; only the deterministic fast path
# refuses. The gate is exercised directly (with an injected decider) in
# test/exhub/mcp/tools/desktop/cost_guard_test.exs.
config :exhub, Exhub.MCP.Desktop.CostGuard, enabled: false

# Likewise for the Desktop secret gate (`read_file`, `read_multiple_files`,
# `search_files`, `execute_command`): disable the Smart Decide
# layer by default so tool tests stay offline and deterministic; only the
# deterministic fast path refuses. The gate is exercised directly (with an
# injected decider) in test/exhub/mcp/tools/desktop/secret_guard_test.exs.
config :exhub, Exhub.MCP.Desktop.SecretGuard, enabled: false

# Same reasoning for the proxy-env gate: `execute_command` tests
# must stay offline and deterministic, so no retry and no TCP probe happen by
# default. Exercised directly (with injected decider/probe) in
# test/exhub/mcp/tools/desktop/proxy_env_test.exs.
config :exhub, Exhub.MCP.Desktop.ProxyEnv, enabled: false, target_probe: false

# The HTTP counterpart (`web_fetch`) inherits that disablement rather than
# needing its own switch: with `ProxyEnv` off, `Exhub.MCP.WebTools.Proxy` sends
# the request direct and never escalates a transport failure to the model, so
# tool tests stay offline and deterministic (and `:exhub, :proxy` is unset here,
# which keeps the disabled-legacy branch direct too). The gate is exercised
# directly, with an injected decider/probe, in
# test/exhub/mcp/web_tools/proxy_test.exs.
