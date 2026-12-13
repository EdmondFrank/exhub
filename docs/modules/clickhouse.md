# exhub-clickhouse

`exhub-clickhouse` runs ClickHouse SQL through a **Chrome tab's own ClickVisual
session** — one call per query, structured rows, no screenshots.

Endpoint: `POST /clickhouse/mcp` · Tool: `clickhouse`.

## Why it exists

ClickVisual's query console is React + antd + CodeMirror. Driving it like a
human is expensive:

- finding the editor and the run button needs `snapshot -i` (3.5 KB of text on
  this page) and element refs that die on every re-render;
- the result table is text laid out for a person, not typed values;
- every step is its own MCP round trip: select → snapshot → click → wait →
  read, so one query costs 4–6 calls before any reasoning happens.

The tab, however, is **already authenticated** and talks to a JSON API. Running
`fetch` *inside the page* is the analogue of what `webterm` does with the xterm
buffer: use the data channel the page itself uses, and skip the UI.

    POST /api/v1/instances/{id}/complete   {"query": "<sql>"}
      → {code: 0, msg: "succ", data: {logs: [{col: value}], isNeedSort, sortRule}}

    GET  /api/v1/tables/{tid}/logs?…       the console's own filter builder
      → {data: {logs, count, cost, query, limited, keys}}

    GET  /api/v2/base/instances            instance ids + database/table catalog
    GET  /api/v1/sys/instances             instance ids + clusters

The session cookie never leaves the browser — the BEAM holds no credentials.

## Reading: exact rows, no vision

`run` returns the rows the API returned, rendered as TSV:

- values keep their JSON types (numbers are numbers, `NULL` is `\N`);
- the server echoes the SQL it actually ran (`data.query`), which the reply
  prints, so a template-generated query can be verified;
- no screenshot, no OCR, no per-step snapshot: **0 vision calls per query**;
- columns arrive in ClickVisual's order, which is alphabetical (its Go backend
  serializes row maps, so the SELECT order is not preserved) — the TSV header
  names every column, so read by name rather than by position.

## Parameters

| Parameter | Type | Default | Description |
|-----------|------|---------|-------------|
| `action` | string | — | `tabs`, `attach`, `instances`, `tables`, `run`, `batch`, `logs`, `editor`, `read` |
| `sql` | string | — | `run` / `editor`: the statement (may contain anything) |
| `queries` | string[] | — | `batch`: statements run sequentially in one call |
| `instance` | string | first | instance name (`clickhouse-prod`) or id |
| `tab` | string | — | `attach`: tab id or title substring |
| `tid` | integer | — | `logs`: ClickVisual table id (`tables` finds it) |
| `kw` | string | — | `logs`: filter expression |
| `start` / `end` | integer | — | `logs`: window, unix seconds |
| `page` / `size` | integer | `1` / `max_rows` | `logs`: pagination |
| `query_type` | string | `statisticalTable` | `logs`: `statisticalTable` \| `rawLog` |
| `max_rows` | integer | `100` (max 5000) | cap on rows returned |
| `max_cols` | integer | `40` | cap on columns returned |
| `max_bytes` | integer | `12000` | cap on the TSV size |
| `timeout_ms` | integer | `30000` | per-query abort budget |
| `cache_s` | integer | `60` | page-side result cache TTL (`0` disables) |
| `limit` | boolean | `true` | append `LIMIT` to a LIMIT-less read |
| `allow_writes` | boolean | `false` | permit `INSERT`/`ALTER`/`DROP`/… |
| `show` | boolean | `false` | `run`: also write the SQL into the editor and click run |
| `run_ui` | boolean | `false` | `editor`: click the console's run button |
| `filter` | string | — | `tables`: substring on `database.table` |

## Actions

### `attach`, `instances`, `tables`

```json
{ "action": "attach", "tab": "ClickVisual" }
{ "action": "instances" }
{ "action": "tables", "filter": "nginx_access" }
```

`attach` selects the tab and reports the page mode (`clickvisual`, `terminal`,
`textarea`, `unknown`). `instances` and `tables` answer the two questions that
used to need clicking through a tree: which cluster, and what `tid` a table has
(the id `logs` needs).

### `run`

```json
{ "action": "run", "sql": "SELECT count() FROM default.t_dist_nginx_access_latest WHERE timestamp > now() - INTERVAL 1 HOUR", "instance": "clickhouse-prod" }
```

```
status: ok
ms: 145
rows: 1
instance: clickhouse-prod
sql: SELECT count() FROM default.t_dist_nginx_access_latest WHERE timestamp > now() - INTERVAL 1 HOUR LIMIT 101
limit: 101 (enforced — the query had no LIMIT)
--- tsv ---
count()
42
```

A server-side error comes back as the ClickHouse message, not a stack trace:

```
ClickHouse error: SELECT * FROM nope.nothing: code: 81, message: Database nope does not exist
```

### `batch`

```json
{ "queries": ["SELECT count() FROM t WHERE x = 1", "SELECT count() FROM t WHERE x = 2"] }
```

Both run inside **one** `eval`, sequentially, and each block carries its own
`ms`. A whole investigation (schema → counts → sample rows) is one round trip.

### `logs`

```json
{ "action": "logs", "tid": 209, "kw": "`request` ilike '%access_token=%'", "start": 1797080400, "end": 1797112800, "size": 20 }
```

Uses ClickVisual's own query builder (the server writes the SQL, echoed back in
`sql:`), plus `count` and `cost` in the reply — the same numbers the console
shows.

### `editor` / `read`

The fallback pair for when the API is not available (`editor` also writes the
statement into the page so a human can watch):

- `editor` sets CodeMirror / Monaco / `<textarea>` content in one call —
  quote-safe, no typing — and `run_ui: true` clicks the console's run button;
- `read` scrapes the rendered result table as TSV (no API, no vision).

## Benchmark (ClickVisual on `clickhouse.autom.studio`, 2026-12-13)

Same query through both paths, `clickhouse-prod`, instance id 1:

| | `run` (API in the tab) | console path (`snapshot -i` → click → `get text`) |
|---|---|---|
| round trips | **1** | 4–6 |
| `SELECT 1` | **145 ms** | — |
| 3-row result | **90 ms** | — |
| 5 000-row result | **453 ms / 133 KB** (tool caps it) | unbounded rendered text |
| 12-row log aggregation (10-min window) | 6.1 s server time, 1.6 KB JSON → **704 B TSV** | same server time + 3.5 KB snapshot + 1.4 KB text |
| vision calls | **0** | 0 (OCR only on canvas pages) |
| element refs to re-resolve | **0** | one snapshot per step |

The 5 000-row probe is why the tool caps: the endpoint has no row limit of its
own, and JSON repeats every column name per row, so TSV is ~2–3× smaller for
the same data.

## Failure modes

| Symptom | Cause | Fix |
|---------|-------|-----|
| `chrome upstream server is not configured/enabled` | Browser MCP not enabled in `~/.config/exhub/mcp_servers.json` | enable the `chrome` server |
| `no tab matching …` | wrong tab substring / page closed | `tabs`, then `attach` |
| `not signed in in this tab (log in, then re-attach)` | session expired | log in in that tab, `attach` again |
| `ClickHouse error: … code: 81 …` | the SQL is wrong | fix the SQL; `tables` lists real names |
| `no instance named X (available: …)` | typo in `instance` | use one of the listed names or drop the param |
| `timed out after Nms` | query longer than `timeout_ms` | raise it, or narrow the window / add a filter |
| `refusing to run a mutating statement` | write without `allow_writes` | pass `allow_writes: true` only if intended |
| `…(truncated: showing 100 of 900 rows)` | `max_rows` cap | raise `max_rows`, or aggregate server-side (`count()`) |
| `cached: yes` on a reply | page-side cache still fresh | `cache_s: 0` for a fresh read |

## Related

- `docs/modules/webterm.md` — the same philosophy for browser-hosted xterm
  terminals (JumpServer/Luna), with the exact-buffer readback.
- `docs/modules/browser-use.md`, `docs/modules/browser-agent.md` — the general
  Chrome drivers this tool deliberately bypasses for ClickHouse work.
