defmodule Exhub.MCP.Tools.ClickHouse do
  @moduledoc """
  Run ClickHouse SQL through a Chrome tab's own ClickVisual session.

  ## Why not drive the UI

  ClickVisual's query console is React + antd + CodeMirror: finding the editor,
  clicking the run button and scraping the result table costs several MCP round
  trips, a large `snapshot -i` payload and a table read that is already
  formatted for a human. The page, however, holds a signed-in session and calls
  a JSON API — and that API is reachable from the page itself.

  So the read path is `fetch`, not clicking:

    * `POST /api/v1/instances/{id}/complete` with `{"query": "<sql>"}` returns
      `{code, msg, data: {logs: [ {col: value} ]}}` in 90-450 ms;
    * `GET /api/v1/tables/{tid}/logs?...` is the log-library query the console's
      own filter builder uses (server-written SQL, echoed back in `data.query`);
    * `GET /api/v2/base/instances` gives the instance ids *and* the table
      catalog, so `tid`s are discoverable without clicking a tree.

  One tool call = one query: no polling, no screenshot, no vision call, no
  element refs to re-resolve. The session cookie never leaves the browser,
  which is why the fetch runs in the page instead of from the BEAM.

  ## Cost control

  The endpoint has no row cap of its own (5 000 rows measured at 133 KB), so the
  tool caps three ways: a LIMIT is appended to a LIMIT-less `SELECT`/`WITH`
  (`limit: false` opts out), the page slices rows before they cross the wire,
  and the rendered TSV is bounded by `max_rows`/`max_cols`/`max_bytes` with an
  explicit truncation note. The per-query budget stays under Chrome's 30 s
  `eval` ceiling so a slow query reports its own timeout rather than the
  extension's ("Timed out after 30 s; the step was abandoned").
  """

  alias Anubis.Server.Response
  alias Exhub.ChromeTab

  use Anubis.Server.Component, type: :tool

  @default_max_rows 100
  @max_rows 5_000
  @default_max_cols 40
  @max_cols 200
  @default_max_bytes 12_000
  # Chrome abandons a tab `eval` after 30 s ("Timed out after 30 s; the step was
  # abandoned"), which reads as a browser fault. Keeping the page-side budget
  # below that ceiling means the tool always reports its own, actionable
  # timeout instead of the extension's.
  @chrome_eval_ceiling_ms 30_000
  @default_timeout_ms 20_000
  @max_timeout_ms 25_000
  @default_cache_s 60
  @max_cache_s 900

  # Statements that cannot change data. Anything else needs `allow_writes: true`
  # because the ClickVisual endpoint runs as the shared prod user.
  @read_only ~w(select with show describe desc explain exists)

  # A tab whose URL mentions either name is the console this tool drives.
  @clickvisual_tab ~r/(clickvisual|clickhouse)/i

  @page_js ~S"""
  (function () {
    var cm = !!document.querySelector('.CodeMirror');
    var term = !!document.querySelector('.xterm-helper-textarea');
    var monaco = !!(window.monaco && window.monaco.editor);
    var mode = 'unknown';
    if (term) { mode = 'terminal'; }
    else if (cm || monaco) { mode = 'clickvisual'; }
    else if (document.querySelector('textarea')) { mode = 'textarea'; }
    return JSON.stringify({
      host: String(location.host),
      path: String(location.pathname),
      mode: mode,
      table: !!document.querySelector('table')
    });
  })()
  """

  @instances_js ~S"""
  (async function () {
    try {
      var r = await fetch('/api/v1/sys/instances', {credentials: 'include'});
      if (r.status === 401 || r.status === 403) {
        return JSON.stringify({error: 'not signed in in this tab (log in, then re-attach)'});
      }
      var j = await r.json();
      var list = (j && j.data) || [];
      return JSON.stringify({
        cols: ['id', 'name', 'clusters', 'mode'],
        rows: list.map(function (e) {
          return {id: e.id, name: e.name, clusters: (e.clusters || []).join(','), mode: e.mode};
        })
      });
    } catch (e) { return JSON.stringify({error: String(e)}); }
  })()
  """

  @run_js ~S"""
  (function () {
    var b = document.querySelector('[class*=searchBtn]') || document.querySelector('.ant-btn-primary');
    if (!b) {
      var bs = document.querySelectorAll('button');
      for (var i = 0; i < bs.length; i++) {
        if (/查询|运行|Search|Run|Play/i.test((bs[i].innerText || '').trim())) { b = bs[i]; break; }
      }
    }
    if (!b) { return JSON.stringify({error: 'no run button found on this page'}); }
    b.click();
    return JSON.stringify({clicked: String(b.className || '')});
  })()
  """

  # One page-side client for every read/write of data. It resolves the instance
  # once per tab (`window.__exhub_ch`), then runs the queued statements
  # sequentially with a per-query AbortController timeout, and slices rows to
  # `maxRows` before they cross the wire.
  @client_js ~S"""
  async function (C) {
    var out = {ok: true, id: null, instance: null, queries: []};

    function nowMs(t0) { return Math.round(performance.now() - t0); }

    function fromApi(sql, j, elapsed, cap) {
      if (!j || j.code !== 0) {
        return {sql: sql, ms: elapsed, error: String((j && j.msg) || 'query failed')};
      }
      var d = j.data || {};
      var rows = d.logs || [];
      var r = {sql: sql, ms: elapsed, n: rows.length, cols: [], rows: []};
      r.truncated = rows.length > cap;
      var sliced = rows.slice(0, cap), seen = {}, i, k;
      for (i = 0; i < sliced.length; i++) {
        var rw = sliced[i] || {};
        r.rows.push(rw);
        var ks = Object.keys(rw);
        for (k = 0; k < ks.length; k++) {
          if (!seen[ks[k]]) { seen[ks[k]] = 1; r.cols.push(ks[k]); }
        }
      }
      if (d.count !== undefined) { r.count = d.count; }
      if (d.cost !== undefined) { r.cost = d.cost; }
      if (d.query) { r.query = d.query; }
      if (d.limited !== undefined) { r.limited = d.limited; }
      return r;
    }

    try {
      var cache = window.__exhub_ch || (window.__exhub_ch = {});
      var id = C.id || null, name = C.instance || null;

      if (!id || name) {
        var list = cache.inst;
        if (!list) {
          var ir = await fetch('/api/v2/base/instances', {credentials: 'include'});
          if (!ir.ok) {
            out.ok = false;
            out.error = 'instance list http ' + ir.status;
            return JSON.stringify(out);
          }
          var ij = await ir.json();
          list = cache.inst = (ij && ij.data) || [];
        }
        var pick = null, i;
        for (i = 0; i < list.length; i++) {
          var e = list[i];
          if (name && (String(e.id) === String(name) ||
              String(e.instanceName || '').toLowerCase() === String(name).toLowerCase())) {
            pick = e;
            break;
          }
        }
        if (!pick && name) {
          out.ok = false;
          out.error = 'no instance named ' + name + ' (available: ' +
            list.map(function (x) { return x.instanceName; }).join(', ') + ')';
          return JSON.stringify(out);
        }
        if (!pick) { pick = list[0]; }
        if (!pick) {
          out.ok = false;
          out.error = 'no ClickVisual instance available';
          return JSON.stringify(out);
        }
        id = pick.id;
        name = pick.instanceName;
      }

      out.id = id;
      out.instance = name;
      out.sameInstance = (cache.lastInst === name);
      cache.lastInst = name;

      if (C.mode === 'logs') {
        var p = new URLSearchParams(C.params || {});
        var t1 = performance.now();
        var lr = await fetch('/api/v1/tables/' + C.tid + '/logs?' + p.toString(),
                             {credentials: 'include'});
        if (lr.status === 401 || lr.status === 403) {
          out.ok = false;
          out.auth = lr.status;
          out.error = 'not signed in in this tab (log in, then re-attach)';
          return JSON.stringify(out);
        }
        out.queries.push(fromApi('tid=' + C.tid, await lr.json(), nowMs(t1), C.maxRows));
        return JSON.stringify(out);
      }

      for (var q = 0; q < C.queries.length; q++) {
        var item = C.queries[q], key = 'r:' + id + ':' + item.sql, hit = null;
        if (C.cacheS > 0 && cache.r && cache.r[key] &&
            (Date.now() - cache.r[key].t) < C.cacheS * 1000) {
          hit = Object.assign({}, cache.r[key].v, {cached: true});
          out.queries.push(hit);
          continue;
        }
        var t0 = performance.now();
        var ctl = new AbortController();
        var to = setTimeout(function () { ctl.abort(); }, C.timeoutMs);
        var res = null;
        try {
          var r = await fetch('/api/v1/instances/' + id + '/complete', {
            method: 'POST',
            credentials: 'include',
            headers: {'Content-Type': 'application/json'},
            body: JSON.stringify({query: item.sql}),
            signal: ctl.signal
          });
          clearTimeout(to);
          if (r.status === 401 || r.status === 403) {
            out.ok = false;
            out.auth = r.status;
            out.error = 'not signed in in this tab (log in, then re-attach)';
            return JSON.stringify(out);
          }
          res = fromApi(item.sql, await r.json(), nowMs(t0), C.maxRows);
        } catch (e) {
          clearTimeout(to);
          res = {
            sql: item.sql,
            ms: nowMs(t0),
            error: (e && e.name === 'AbortError')
              ? ('timed out after ' + C.timeoutMs + 'ms')
              : String(e)
          };
        }
        if (C.cacheS > 0 && !res.error) {
          cache.r = cache.r || {};
          cache.r[key] = {t: Date.now(), v: res};
        }
        out.queries.push(res);
      }

      return JSON.stringify(out);
    } catch (e) {
      return JSON.stringify({ok: false, error: String(e)});
    }
  }
  """

  def name, do: "clickhouse"

  @impl true
  def description do
    """
    Query ClickHouse through a Chrome tab's own ClickVisual console — one call
    per query, exact rows, no screenshots and no vision. A task that mentions a
    "ClickHouse studio" tab, ClickVisual, or log analysis on a clickhouse host
    belongs here: it beats `chrome eval` + `snapshot` on the same tab.

    **Start here:**
    1. `run` your SQL — no `attach` needed; when the current tab is not
       ClickVisual the tool selects the ClickVisual/ClickHouse tab and retries.
    2. Unsure of a column? `columns` with `table: "db.table"` (page-cached).
    3. Several cuts of one window? `batch` runs them in one round trip.

    The attached tab holds the signed-in session, so this tool calls
    ClickVisual's JSON API from inside the page (`POST /api/v1/instances/{id}/complete`)
    instead of clicking through the console: ~100-450 ms per query, structured
    rows, and nothing to re-snapshot between steps.

    **Actions:**
    - `tabs` — list browser tabs (id, title, url).
    - `attach` — select a tab by `tab` (id or title substring) and report the
      page mode (`clickvisual` | `terminal` | `textarea` | `unknown`).
    - `instances` — ClickVisual instances (id, name, clusters, mode).
    - `tables` — database/table catalog with the ClickVisual `tid` each table
      needs for `logs` (`filter` is a substring match).
    - `columns` — column names and types for `table: "db.table"` (comma-separated
      names, or `db.t_*` globs): the answer to an "unknown column" error, cached
      in the page for 10 minutes.
    - `run` — execute `sql` and return compact TSV. This is the main action.
    - `batch` — `queries: [...]`, executed sequentially, all in one round trip.
    - `logs` — the console's log-library query by `tid`, with `kw` (filter),
      `start`/`end` (unix seconds), `page`, `size`.
    - `editor` — write `sql` into the page's editor (CodeMirror/Monaco/textarea);
      `run_ui: true` also clicks the console's run button.
    - `read` — read the rendered result table out of the DOM (no API; fallback
      when the API is unavailable, e.g. a different ClickHouse UI).

    **Speed:** keep queries cheap. Bound `timestamp` first, aggregate with
    `toDate`/`toStartOfHour` rather than returning raw rows, prefer `uniq()` to
    `uniqExact()` on wide columns, and avoid `groupUniqArray` over a wide
    window. Above ~20 s a query cannot finish — Chrome abandons any tab `eval`
    after 30 s — so narrow the window or split it with `batch`.

    **Notes:**
    - Read-only by default: `SELECT/WITH/SHOW/DESCRIBE/EXPLAIN` only. Anything
      else is refused because the endpoint runs as the shared prod user — pass
      `allow_writes: true` to override.
    - A `SELECT`/`WITH` with no LIMIT gets `LIMIT max_rows+1` appended and the
      reply says `limit: N (enforced)`; `limit: false` runs the SQL verbatim.
    - `max_rows` (default 100, max 5000), `max_cols` (40) and `max_bytes`
      (12000) bound the reply; it states what was dropped.
    - Results are cached in the page for `cache_s` seconds (default 60,
      `0` disables) — re-reading the same query is free.
    - The reply echoes `sql:` only when the tool rewrote the statement, and
      repeats `instance:` only when it changed since the previous call.
    - Not signed in shows up as an explicit error; log in in that tab, then
      retry.
    - Columns come back in ClickVisual's serialization order (alphabetical), not
      the SELECT order — the TSV header names them, so read by name.
    """
  end

  schema do
    field(:action, {:required, :string},
      description:
        "\"tabs\" | \"attach\" | \"instances\" | \"tables\" | \"columns\" | \"run\" | \"batch\" | \"logs\" | \"editor\" | \"read\""
    )

    field(:sql, :string,
      description:
        "action \"run\" / \"editor\": the ClickHouse SQL statement (may contain anything)"
    )

    field(:queries, {:list, :string},
      description: "action \"batch\": SQL statements, executed sequentially in one call"
    )

    field(:instance, :string,
      description:
        "ClickVisual instance name (e.g. \"clickhouse-main\") or id; resolves by name, defaults to the first instance"
    )

    field(:tab, :string,
      description:
        "action \"attach\": tab id (e.g. 931816012) or a substring of the tab title; omit to pick the ClickVisual/ClickHouse tab"
    )

    field(:table, :string,
      description: "action \"columns\": \"db.table\", comma-separated names, or a \"db.t_*\" glob"
    )

    field(:tid, :integer,
      description: "action \"logs\": ClickVisual table id (see action \"tables\")"
    )

    field(:kw, :string,
      description: "action \"logs\": the filter expression the console would send"
    )

    field(:start, :integer, description: "action \"logs\": window start, unix seconds")

    field(:end, :integer, description: "action \"logs\": window end, unix seconds")

    field(:page, :integer, description: "action \"logs\": page number (default 1)")

    field(:size, :integer, description: "action \"logs\": rows per page (default max_rows)")

    field(:query_type, :string,
      description: "action \"logs\": \"statisticalTable\" (default) | \"rawLog\""
    )

    field(:max_rows, :integer, description: "cap on returned rows (default 100, max 5000)")

    field(:max_cols, :integer, description: "cap on returned columns (default 40)")

    field(:max_bytes, :integer,
      description: "cap on the returned TSV size in bytes (default 12000)"
    )

    field(:timeout_ms, :integer,
      description: "per-query budget before the fetch is aborted (default 30000, max 600000)"
    )

    field(:cache_s, :integer,
      description: "page-side result cache TTL in seconds (default 60, 0 disables)"
    )

    field(:limit, :boolean,
      description:
        "append LIMIT to a LIMIT-less SELECT (default true); set false to run the SQL verbatim"
    )

    field(:allow_writes, :boolean,
      description: "allow mutating statements (INSERT/ALTER/DROP/…); default false"
    )

    field(:show, :boolean,
      description:
        "action \"run\": also write the SQL into the page editor and click run so the user sees it"
    )

    field(:run_ui, :boolean,
      description: "action \"editor\": click the console's run button after writing the SQL"
    )

    field(:filter, :string,
      description: "action \"tables\": substring to match against database.table"
    )
  end

  @impl true
  def execute(params, frame) do
    case dispatch(params) do
      {:ok, text} -> {:reply, Response.tool() |> Response.text(text), frame}
      {:error, reason} -> {:reply, Response.tool() |> Response.error(to_string(reason)), frame}
    end
  end

  # --- Actions ---

  defp dispatch(%{action: "tabs"}), do: ChromeTab.text("tab list")

  defp dispatch(%{action: "attach"} = params), do: attach(Map.get(params, :tab))

  defp dispatch(%{action: "instances"}), do: simple_payload(@instances_js, "instances")

  defp dispatch(%{action: "tables"} = params) do
    simple_payload(tables_js(Map.get(params, :filter)), "tables")
  end

  defp dispatch(%{action: "columns"} = params), do: columns_action(params)
  defp dispatch(%{action: "run"} = params), do: run_action(params)
  defp dispatch(%{action: "batch"} = params), do: batch_action(params)
  defp dispatch(%{action: "logs"} = params), do: logs_action(params)
  defp dispatch(%{action: "editor"} = params), do: editor_action(params)
  defp dispatch(%{action: "read"} = params), do: read_action(params)
  defp dispatch(%{action: action}), do: {:error, "unknown action: #{inspect(action)}"}
  defp dispatch(_), do: {:error, "`action` is required"}

  # `tab` may be an id, a title substring, or nil — nil means "the ClickVisual
  # tab", so a fresh session needs no `tab list` of its own.
  defp attach(tab) do
    needle = String.trim(tab || "")

    with {:ok, listing} <- ChromeTab.text("tab list"),
         {:ok, id} <- pick_tab(listing, needle),
         {:ok, _} <- ChromeTab.select_tab(id),
         {:ok, page} <- eval_page(@page_js) do
      {:ok, "attached to tab #{id} (#{page["host"]}#{page["path"]}, mode: #{page["mode"]})"}
    else
      {:error, reason} -> {:error, reason}
      _ -> {:error, no_tab(needle)}
    end
  end

  defp pick_tab(listing, "") do
    case auto_tab_id(listing) do
      nil -> {:error, no_tab("")}
      id -> {:ok, id}
    end
  end

  defp pick_tab(listing, needle) do
    case ChromeTab.find_tab(listing, needle) do
      nil -> {:error, no_tab(needle)}
      id -> {:ok, id}
    end
  end

  defp auto_tab_id(listing) do
    listing
    |> String.split("\n")
    |> Enum.find_value(fn line ->
      if Regex.match?(@clickvisual_tab, line) do
        case Regex.run(~r/^\s*\*?\s*(\d{5,})\b/, line) do
          [_, id] -> id
          _ -> nil
        end
      end
    end)
  end

  defp no_tab(""),
    do:
      "no ClickVisual/ClickHouse tab found — pass tab: \"<id or title>\" (action \"tabs\" lists them)"

  defp no_tab(needle), do: "no tab matching #{inspect(needle)} (action \"tabs\" lists them)"

  defp run_action(params) do
    with {:ok, sql} <- require_sql(params),
         {:ok, sql} <- guard_sql(sql, allow_writes?(params)) do
      {final, limit} = apply_limit(sql, clamp_rows(Map.get(params, :max_rows)), limit?(params))

      with {:ok, text} <- exec_queries([final], params, [entry_meta(final, sql, limit)]) do
        {:ok, maybe_show(text, final, params)}
      end
    end
  end

  # What the reply needs to know about one statement: whether the input was
  # rewritten (only then is echoing `sql:` worth its tokens) and the applied cap.
  defp entry_meta(final, original, limit), do: %{limit: limit, changed: final != original}

  defp batch_action(params) do
    queries = Map.get(params, :queries) || []

    if queries == [] do
      {:error, "`queries` is required (a list of SQL statements)"}
    else
      with {:ok, prepared} <- prepare_all(queries, params) do
        {sqls, metas} = Enum.unzip(prepared)
        exec_queries(sqls, params, metas)
      end
    end
  end

  defp logs_action(params) do
    tid = Map.get(params, :tid)

    if is_nil(tid) do
      {:error, "`tid` is required — find it with action \"tables\" (filter by table name)"}
    else
      cfg = %{
        "mode" => "logs",
        "instance" => Map.get(params, :instance),
        "id" => Map.get(params, :instance_id),
        "maxRows" => clamp_rows(Map.get(params, :max_rows)) + 1,
        "timeoutMs" => clamp_timeout(Map.get(params, :timeout_ms)),
        "cacheS" => 0,
        "tid" => tid,
        "params" => log_query(tid, params)
      }

      render_payload(eval_page(client_js(cfg)), [%{limit: nil, changed: false}], params)
    end
  end

  # Column names and types come straight from `system.columns`, so an "unknown
  # column" answer costs one query and is cached in the page for 10 minutes.
  defp columns_action(params) do
    target = Map.get(params, :table) || Map.get(params, :filter) || ""

    with {:ok, sql} <- columns_sql(target) do
      params =
        params
        |> Map.put(:max_rows, max(clamp_rows(Map.get(params, :max_rows)), 1_000))
        |> Map.put(:cache_s, max(clamp_cache(Map.get(params, :cache_s)), 600))

      exec_queries([sql], params, [%{limit: nil, changed: false}])
    end
  end

  defp editor_action(params) do
    with {:ok, sql} <- require_sql(params),
         {:ok, payload} <- eval_page(editor_js(sql)) do
      head = "editor: #{payload["editor"]} (#{payload["chars"]} chars)"

      if Map.get(params, :run_ui) == true do
        with {:ok, clicked} <- eval_page(@run_js) do
          {:ok, head <> "\nrun: clicked #{clicked["clicked"] || "?"}"}
        end
      else
        {:ok, head <> "\nsql: " <> short(sql)}
      end
    end
  end

  defp read_action(params) do
    js = read_js(clamp_rows(Map.get(params, :max_rows)))

    with {:ok, payload} <- eval_page(js) do
      {tsv, meta} = render_tsv(payload["cols"] || [], payload["rows"] || [], render_opts(params))
      {:ok, "rows: #{meta[:total]}\n--- tsv ---\n" <> blank_or(tsv)}
    end
  end

  defp simple_payload(js, label) do
    with {:ok, payload} <- eval_page(js) do
      {tsv, meta} = render_tsv(payload["cols"] || [], payload["rows"] || [], [])
      {:ok, "#{label}: #{meta[:total]}\n--- tsv ---\n" <> blank_or(tsv)}
    end
  end

  # --- Query execution ---

  defp exec_queries(queries, params, metas) do
    cfg = %{
      "mode" => "complete",
      "instance" => Map.get(params, :instance),
      "id" => Map.get(params, :instance_id),
      "maxRows" => clamp_rows(Map.get(params, :max_rows)) + 1,
      "timeoutMs" => clamp_timeout(Map.get(params, :timeout_ms)),
      "cacheS" => clamp_cache(Map.get(params, :cache_s)),
      "queries" => Enum.map(queries, &%{"sql" => &1})
    }

    case eval_page(client_js(cfg)) do
      {:error, reason} = error ->
        # A tab that is not ClickVisual fails the instance lookup (`http 404`);
        # select the console tab and retry once instead of making the caller
        # discover that it had to.
        if needs_attach?(reason) do
          with {:ok, _} <- attach(nil) do
            render_payload(eval_page(client_js(cfg)), metas, params)
          end
        else
          error
        end

      payload ->
        render_payload(payload, metas, params)
    end
  end

  defp needs_attach?(reason) when is_binary(reason) do
    String.contains?(reason, "instance list http 404") or
      String.contains?(reason, "instance list http 400")
  end

  defp needs_attach?(_), do: false

  defp render_payload({:error, reason}, _metas, _params), do: {:error, reason}

  defp render_payload({:ok, payload}, metas, params) do
    entries = Map.get(payload, "queries") || []
    instance = Map.get(payload, "instance") || "unknown"
    instance_line = unless Map.get(payload, "sameInstance") == true, do: "instance: " <> instance

    case entries do
      [entry] when is_map(entry) ->
        case Map.get(entry, "error") do
          nil ->
            {:ok,
             join_lines([instance_line, entry_block(entry, Enum.at(metas, 0), params, :single)])}

          err ->
            {:error, join_lines(["ClickHouse error: " <> compact_error(err), error_hint(err)])}
        end

      list when is_list(list) and list != [] ->
        blocks =
          list
          |> Enum.with_index(1)
          |> Enum.map(fn {entry, index} ->
            entry_block(entry, Enum.at(metas, index - 1), params, {:batch, index})
          end)

        {:ok, join_lines([instance_line | blocks], "\n\n")}

      _ ->
        {:error, "the attached tab returned no query results"}
    end
  end

  defp eval_page(js) do
    case ChromeTab.eval_js(js) do
      {:ok, %{"error" => error}} when is_binary(error) -> {:error, normalize_error(error)}
      {:ok, payload} -> {:ok, payload}
      {:error, reason} -> {:error, normalize_error(reason)}
    end
  end

  defp client_js(cfg), do: "(" <> @client_js <> ")(" <> Jason.encode!(cfg) <> ")"

  defp prepare_all(queries, params) do
    writes? = allow_writes?(params)
    max_rows = clamp_rows(Map.get(params, :max_rows))
    enforce? = limit?(params)

    queries
    |> Enum.reduce_while({:ok, []}, fn sql, {:ok, acc} ->
      case guard_sql(sql, writes?) do
        {:ok, guarded} ->
          {final, limit} = apply_limit(guarded, max_rows, enforce?)
          {:cont, {:ok, [{final, entry_meta(final, guarded, limit)} | acc]}}

        {:error, reason} ->
          {:halt, {:error, reason}}
      end
    end)
    |> case do
      {:ok, acc} -> {:ok, Enum.reverse(acc)}
      error -> error
    end
  end

  defp maybe_show(text, sql, params) do
    if Map.get(params, :show) == true do
      with {:ok, payload} <- eval_page(editor_js(sql)),
           {:ok, _clicked} <- eval_page(@run_js) do
        text <> "\nui: wrote the query into the editor and clicked run (#{payload["editor"]})"
      else
        _ -> text <> "\nui: could not update the page editor"
      end
    else
      text
    end
  end

  # --- Reply formatting ---

  # One block per statement. `:single` keeps the readable header; `{:batch, n}`
  # collapses it to one line so a 5-query batch does not spend 10 lines on
  # metadata. The `sql:` echo appears only when the tool rewrote the statement.
  defp entry_block(entry, meta, params, mode) do
    sql = entry["query"] || entry["sql"] || ""
    meta = meta || %{}
    sql_line = if meta[:changed], do: "sql: " <> short(sql), else: nil

    case Map.get(entry, "error") do
      nil ->
        {tsv, rmeta} = render_tsv(entry["cols"] || [], entry["rows"] || [], render_opts(params))

        head =
          case mode do
            {:batch, index} ->
              "--- query #{index}: ok, #{entry["ms"]} ms, #{rmeta[:total]} rows ---"

            :single ->
              ["status: ok", "ms: #{entry["ms"]}", "rows: #{rmeta[:total]}"]
          end

        join_lines([
          head,
          sql_line,
          line_if(meta[:limit], "limit: #{meta[:limit]} (enforced — the query had no LIMIT)"),
          line_if(entry["cached"] == true, "cached: yes (page-side result cache)"),
          line_if(entry["count"] != nil, "count: #{entry["count"]}"),
          line_if(entry["cost"] != nil, "cost: #{entry["cost"]}"),
          "--- tsv ---",
          blank_or(tsv)
        ])

      err ->
        head =
          case mode do
            {:batch, index} -> "--- query #{index}: error ---"
            :single -> "status: error"
          end

        join_lines([head, sql_line, "--- error ---", compact_error(err), error_hint(err)])
    end
  end

  @doc """
  Renders rows as TSV under `max_rows` / `max_cols` / `max_bytes` caps.

  Returns `{text, meta}`; `meta.total` is how many rows the reply carried and
  `meta.shown` how many made it into the text.
  """
  @spec render_tsv([term()], [map()], keyword()) :: {String.t(), map()}
  def render_tsv(cols, rows, opts \\ []) do
    max_rows = Keyword.get(opts, :max_rows) || @default_max_rows
    max_cols = Keyword.get(opts, :max_cols) || @default_max_cols
    max_bytes = Keyword.get(opts, :max_bytes) || @default_max_bytes

    cols = Enum.map(cols, &to_string/1)
    {shown_cols, hidden_cols} = Enum.split(cols, max_cols)

    lines =
      rows
      |> Enum.take(max_rows)
      |> Enum.map(fn row -> Enum.map_join(shown_cols, "\t", &cell(get(row, &1))) end)

    {kept, _bytes} = take_bytes(lines, max_bytes)

    body =
      case kept do
        [] -> if shown_cols == [], do: "", else: Enum.join(shown_cols, "\t")
        _ -> Enum.join([Enum.join(shown_cols, "\t") | kept], "\n")
      end

    notes =
      []
      |> prepend_if(
        length(rows) > length(kept),
        "…(truncated: showing #{length(kept)} of #{length(rows)} rows)"
      )
      |> prepend_if(
        hidden_cols != [],
        "…(#{length(hidden_cols)} more columns not shown: " <>
          Enum.join(Enum.take(hidden_cols, 5), ", ") <> ")"
      )

    text = Enum.join(notes ++ [body], "\n") |> String.trim_trailing()
    {text, %{total: length(rows), shown: length(kept), cols: length(shown_cols)}}
  end

  # --- Diagnostics ---

  @doc "The page-side per-query budget in ms (kept under Chrome's eval ceiling)."
  @spec timeout_default() :: pos_integer()
  def timeout_default, do: @default_timeout_ms

  @doc "The largest accepted per-query budget in ms."
  @spec timeout_max() :: pos_integer()
  def timeout_max, do: @max_timeout_ms

  @doc """
  Turns a browser-layer failure into something an agent can act on.

  Chrome abandons a tab `eval` after 30 s and the extension reports it as a bare
  `Timed out after 30 s; the step was abandoned` — indistinguishable from a
  broken tab, and it says nothing about the query. Naming the ceiling and the
  way out is the whole point.
  """
  @spec normalize_error(term()) :: String.t()
  def normalize_error(reason) do
    text = to_string(reason)

    if Regex.match?(~r/timed out after/i, text) or String.contains?(text, "TimeoutExceeded") do
      "the tab did not answer within Chrome's #{div(@chrome_eval_ceiling_ms, 1000)} s eval ceiling — " <>
        timeout_hint()
    else
      text
    end
  end

  @doc "Advice for a query that exceeded its time budget."
  @spec timeout_hint() :: String.t()
  def timeout_hint do
    "hint: narrow the timestamp window, aggregate with toStartOfHour/toDate, " <>
      "use uniq() instead of uniqExact(), or split the window with action \"batch\""
  end

  @doc """
  Trimmed error text.

  ClickVisual echoes the whole failing statement inside
  `while processing query: '…'`, which costs a kilobyte and says nothing the
  caller did not just write.
  """
  @spec compact_error(term()) :: String.t()
  def compact_error(err) do
    text = err |> to_string() |> String.replace(~r/\s+/, " ") |> String.trim()

    text =
      case String.split(text, "while processing query", parts: 2) do
        [head, _] -> String.trim(head)
        [head] -> head
      end

    if String.length(text) > 300, do: String.slice(text, 0, 300) <> "…", else: text
  end

  @doc """
  A one-line next step for a ClickHouse error, or `nil` when there is none.

  Keeps a failed call self-correcting instead of costing a round trip to find
  out which column or table actually exists.
  """
  @spec error_hint(term()) :: String.t() | nil
  def error_hint(err) do
    text = to_string(err)

    cond do
      String.contains?(text, "Missing columns") or String.contains?(text, "UNKNOWN_IDENTIFIER") ->
        "hint: action \"columns\" with table \"db.table\" lists the real column names"

      String.contains?(text, "Unknown table") or String.contains?(text, "doesn't exist") ->
        "hint: action \"tables\" (filter) lists the database.table names"

      String.contains?(text, "timed out") or String.contains?(text, "TIMEOUT_EXCEEDED") ->
        timeout_hint()

      String.contains?(text, "Memory limit") or String.contains?(text, "TOO_MANY_ROWS") ->
        "hint: aggregate earlier (toDate/toStartOfHour), drop wide columns, or narrow the window"

      true ->
        nil
    end
  end

  @doc """
  Builds the `system.columns` lookup behind action `columns`.

  Accepts `db.table`, a bare `table`, comma-separated names and `*` wildcards;
  anything else is refused because the value is interpolated into SQL.
  """
  @spec columns_sql(term()) :: {:ok, String.t()} | {:error, String.t()}
  def columns_sql(target) do
    target = String.trim(to_string(target || ""))

    cond do
      target == "" ->
        {:error,
         "`table` is required — e.g. table: \"default.t_dist_access_logs_latest\" " <>
           "(action \"tables\" lists names)"}

      not Regex.match?(~r/^[A-Za-z0-9_.,* ]+$/, target) ->
        {:error, "`table` may only contain letters, digits, _ . * , and spaces"}

      true ->
        conds =
          target
          |> String.split(",")
          |> Enum.map(&String.trim/1)
          |> Enum.reject(&(&1 == ""))
          |> Enum.map(&column_cond/1)

        {:ok,
         "SELECT database, table, name, type FROM system.columns WHERE " <>
           Enum.join(conds, " OR ") <> " ORDER BY database, table, name"}
    end
  end

  defp column_cond(name) do
    case String.split(name, ".", parts: 2) do
      [db, table] -> "(" <> column_match(db, table) <> ")"
      [table] -> column_match(nil, table)
    end
  end

  defp column_match(db, table) do
    table_cond =
      if String.contains?(table, "*") do
        "table LIKE '" <> String.replace(table, "*", "%") <> "'"
      else
        "table = '" <> table <> "'"
      end

    case db do
      nil -> table_cond
      db -> "database = '" <> db <> "' AND " <> table_cond
    end
  end

  # --- SQL guards ---

  @doc """
  Refuses statements that are not read-only unless writes are explicitly allowed.
  """
  @spec guard_sql(String.t(), boolean()) :: {:ok, String.t()} | {:error, String.t()}
  def guard_sql(sql, allow_writes \\ false) do
    trimmed = sql |> to_string() |> String.trim() |> String.trim_trailing(";")

    cond do
      trimmed == "" ->
        {:error, "`sql` is empty"}

      allow_writes ->
        {:ok, trimmed}

      true ->
        case trimmed |> statements() |> Enum.reject(&read_only?/1) do
          [] ->
            {:ok, trimmed}

          [bad | _] ->
            {:error,
             "refusing to run a mutating statement (" <>
               short(bad) <>
               "): this endpoint runs as the shared prod user. " <>
               "Pass allow_writes: true if that is really intended."}
        end
    end
  end

  @doc """
  Appends `LIMIT n` to a single LIMIT-less read statement.

  Returns `{sql, limit}` where `limit` is the applied cap, or `nil` when nothing
  was changed (`limit: false`, a non-read statement, multiple statements, or a
  SQL that already has a LIMIT).
  """
  @spec apply_limit(String.t(), integer(), boolean()) :: {String.t(), integer() | nil}
  def apply_limit(sql, max_rows, enabled \\ true)

  def apply_limit(sql, _max_rows, false), do: {sql, nil}

  def apply_limit(sql, max_rows, true) do
    stmt = sql |> String.trim() |> String.trim_trailing(";")
    bare = strip_literals(stmt)
    limit = max_rows + 1

    cond do
      not single_read?(stmt) ->
        {sql, nil}

      Regex.match?(~r/\blimit\b/i, bare) ->
        {sql, nil}

      Regex.match?(~r/\bsettings\b/i, bare) ->
        {Regex.replace(~r/\bSETTINGS\b/i, stmt, "LIMIT #{limit} SETTINGS", global: false), limit}

      true ->
        {stmt <> " LIMIT #{limit}", limit}
    end
  end

  @doc """
  Splits SQL into statements on `;`, ignoring separators inside quotes.
  """
  @spec statements(String.t()) :: [String.t()]
  def statements(sql) when is_binary(sql) do
    {reversed, current, _quote} =
      sql
      |> String.to_charlist()
      |> Enum.reduce({[], [], nil}, fn char, {done, current, quote} ->
        cond do
          is_nil(quote) and char in [?', ?", ?`] ->
            {done, [char | current], char}

          not is_nil(quote) and char == quote ->
            {done, [char | current], nil}

          is_nil(quote) and char == ?; ->
            {[List.to_string(:lists.reverse(current)) | done], [], nil}

          true ->
            {done, [char | current], quote}
        end
      end)

    [List.to_string(:lists.reverse(current)) | reversed]
    |> Enum.reverse()
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
  end

  @doc """
  True when the statement starts with a keyword that cannot change data.
  """
  @spec read_only?(String.t()) :: boolean()
  def read_only?(statement) when is_binary(statement) do
    statement
    |> strip_leading_comments()
    |> String.trim_leading()
    |> String.trim_leading("(")
    |> String.trim_leading()
    |> String.split(~r/\s+/, parts: 2)
    |> List.first("")
    |> String.downcase()
    |> then(&(&1 in @read_only))
  end

  @doc """
  Blanks out quoted literals so keyword matching cannot trip on SQL text.
  """
  @spec strip_literals(String.t()) :: String.t()
  def strip_literals(sql) do
    Regex.replace(~r/'(?:[^'\\]|\\.)*'|"(?:[^"\\]|\\.)*"|`[^`]*`/s, sql, "''")
  end

  defp single_read?(sql) do
    case statements(sql) do
      [one] -> read_only?(one)
      _ -> false
    end
  end

  defp strip_leading_comments(sql) do
    cond do
      Regex.match?(~r/^\s*--/, sql) ->
        sql |> String.replace(~r/^\s*--[^\n]*(\n|$)/, "") |> strip_leading_comments()

      Regex.match?(~r/^\s*\/\*/, sql) ->
        sql |> String.replace(~r/^\s*\/\*.*?\*\//s, "") |> strip_leading_comments()

      true ->
        sql
    end
  end

  # --- Page-side JS builders ---

  defp editor_js(sql) do
    ~S"""
    (function (S) {
      var kind = 'none';
      try {
        var cm = document.querySelector('.CodeMirror');
        if (cm && cm.CodeMirror) {
          cm.CodeMirror.setValue(S);
          kind = 'codemirror';
        } else if (window.monaco && window.monaco.editor && window.monaco.editor.getModels().length) {
          window.monaco.editor.getModels()[0].setValue(S);
          kind = 'monaco';
        } else {
          var ta = document.querySelector('textarea');
          if (!ta) { return JSON.stringify({error: 'no SQL editor found on this page'}); }
          var desc = Object.getOwnPropertyDescriptor(window.HTMLTextAreaElement.prototype, 'value');
          if (desc && desc.set) { desc.set.call(ta, S); } else { ta.value = S; }
          ta.dispatchEvent(new Event('input', {bubbles: true}));
          kind = 'textarea';
        }
      } catch (e) { return JSON.stringify({error: String(e)}); }
      return JSON.stringify({editor: kind, chars: S.length});
    })(SQL_TEXT)
    """
    |> String.replace("SQL_TEXT", Jason.encode!(sql))
  end

  defp tables_js(filter) do
    ~S"""
    (async function (needle) {
      try {
        var r = await fetch('/api/v2/base/instances', {credentials: 'include'});
        if (r.status === 401 || r.status === 403) {
          return JSON.stringify({error: 'not signed in in this tab (log in, then re-attach)'});
        }
        var j = await r.json();
        var list = (j && j.data) || [], rows = [];
        needle = (needle || '').toLowerCase();
        for (var i = 0; i < list.length; i++) {
          var inst = list[i], dbs = inst.databases || [];
          for (var d = 0; d < dbs.length; d++) {
            var db = dbs[d], tbs = db.tables || [];
            for (var t = 0; t < tbs.length; t++) {
              var tb = tbs[t];
              var name = (db.databaseName || '') + '.' + (tb.tableName || '');
              if (needle && name.toLowerCase().indexOf(needle) < 0) { continue; }
              rows.push({instance: inst.instanceName, database: db.databaseName, table: tb.tableName, tid: tb.id});
            }
          }
        }
        return JSON.stringify({cols: ['instance', 'database', 'table', 'tid'], rows: rows});
      } catch (e) { return JSON.stringify({error: String(e)}); }
    })(FILTER_TEXT)
    """
    |> String.replace("FILTER_TEXT", Jason.encode!(filter || ""))
  end

  defp read_js(max_rows) do
    ~S"""
    (function (CAP) {
      var t = document.querySelector('.ant-table table') || document.querySelector('table');
      if (!t) { return JSON.stringify({error: 'no result table on this page'}); }
      var th = [], ths = t.querySelectorAll('thead th'), i;
      for (i = 0; i < ths.length; i++) { th.push((ths[i].innerText || '').trim()); }
      var trs = t.querySelectorAll('tbody tr'), rows = [];
      for (i = 0; i < trs.length && rows.length < CAP; i++) {
        var tds = trs[i].querySelectorAll('td'), row = {};
        for (var k = 0; k < tds.length; k++) {
          row[th[k] || ('c' + k)] = (tds[k].innerText || '').trim();
        }
        rows.push(row);
      }
      return JSON.stringify({cols: th, rows: rows, n: trs.length});
    })(ROW_CAP)
    """
    |> String.replace("ROW_CAP", Integer.to_string(max_rows))
  end

  defp log_query(tid, params) do
    %{
      "tid" => tid,
      "page" => Map.get(params, :page) || 1,
      "size" => Map.get(params, :size) || clamp_rows(Map.get(params, :max_rows)),
      "queryType" => Map.get(params, :query_type) || "statisticalTable",
      "tab" => "custom"
    }
    |> put_if("kw", Map.get(params, :kw))
    |> put_if("start", Map.get(params, :start))
    |> put_if("end", Map.get(params, :end))
  end

  # --- small helpers ---

  defp require_sql(params) do
    case Map.get(params, :sql) do
      sql when is_binary(sql) and sql != "" -> {:ok, sql}
      _ -> {:error, "`sql` is required for this action"}
    end
  end

  defp allow_writes?(params), do: Map.get(params, :allow_writes) == true
  defp limit?(params), do: Map.get(params, :limit) != false

  defp render_opts(params) do
    [
      max_rows: clamp_rows(Map.get(params, :max_rows)),
      max_cols: clamp_cols(Map.get(params, :max_cols)),
      max_bytes: clamp_bytes(Map.get(params, :max_bytes))
    ]
  end

  defp clamp_rows(n) when is_integer(n) and n > 0, do: min(n, @max_rows)
  defp clamp_rows(_), do: @default_max_rows

  defp clamp_cols(n) when is_integer(n) and n > 0, do: min(n, @max_cols)
  defp clamp_cols(_), do: @default_max_cols

  defp clamp_bytes(n) when is_integer(n) and n > 0, do: n
  defp clamp_bytes(_), do: @default_max_bytes

  defp clamp_timeout(n) when is_integer(n) and n > 0, do: min(n, @max_timeout_ms)
  defp clamp_timeout(_), do: @default_timeout_ms

  defp clamp_cache(n) when is_integer(n) and n >= 0, do: min(n, @max_cache_s)
  defp clamp_cache(_), do: @default_cache_s

  defp take_bytes(lines, max_bytes) do
    {kept, bytes} =
      Enum.reduce_while(lines, {[], 0}, fn line, {acc, bytes} ->
        size = byte_size(line) + 1

        if acc != [] and bytes + size > max_bytes do
          {:halt, {acc, bytes}}
        else
          {:cont, {[line | acc], bytes + size}}
        end
      end)

    {Enum.reverse(kept), bytes}
  end

  defp cell(nil), do: "\\N"

  defp cell(value) when is_binary(value) do
    value
    |> String.replace("\\", "\\\\")
    |> String.replace("\t", "\\t")
    |> String.replace("\n", "\\n")
    |> String.replace("\r", "\\r")
  end

  defp cell(value) when is_map(value) or is_list(value), do: value |> Jason.encode!() |> cell()
  defp cell(value), do: to_string(value)

  defp get(row, key) when is_map(row), do: Map.get(row, key)
  defp get(_row, _key), do: nil

  defp prepend_if(notes, true, note), do: [note | notes]
  defp prepend_if(notes, _cond, _note), do: notes

  defp put_if(map, _key, nil), do: map
  defp put_if(map, key, value), do: Map.put(map, key, value)

  defp line_if(condition, line), do: if(condition, do: line, else: nil)

  defp join_lines(parts, sep \\ "\n") do
    parts
    |> List.flatten()
    |> Enum.reject(&is_nil/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.join(sep)
  end

  defp blank_or(""), do: "(no rows)"
  defp blank_or(text), do: text

  defp short(text) when is_binary(text) do
    flat = text |> String.replace(~r/\s+/, " ") |> String.trim()
    if String.length(flat) > 200, do: String.slice(flat, 0, 200) <> "…", else: flat
  end

  defp short(_), do: ""
end
