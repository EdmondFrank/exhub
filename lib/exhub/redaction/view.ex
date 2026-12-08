defmodule Exhub.Redaction.View do
  @moduledoc """
  Preview page for `Exhub.Redaction`.

  Serves two things:

    * `render/0` — a self-contained HTML page (`GET /`) with a text
      area, a request-body text area, and a live preview.
    * `preview/1` — the JSON behind it (`POST /preview`).

  The preview runs the *real* code path: `Redaction.analyze/1` returns the same
  match list `redact/1` applies, and the body panel calls `redact_body/1`, the
  function `ProxyPlug` uses. Nothing here re-implements detection, so what the
  page shows is what the proxy forwards.

  There is no authentication: the page exposes whatever is pasted into it and
  the effective config, which is why it lives on the loopback-only HTTP port
  alongside the token dashboard.
  """

  alias Exhub.Redaction
  alias Exhub.Redaction.Scrub
  alias Exhub.Redaction.Store

  @sample_text """
  Hi, this is Alice (alice@corp.com, +1 (415) 555-2671).
  Card 4111 1111 1111 1111 on file, SSN 123-45-6789, passport number: AB1234567.
  Use api_key = sk-abcdefghijklmnopqrst for the call.
  Allowlisted on purpose: git@github.com:acme/repo.git and noreply@example.com.
  """

  @sample_body """
  {
    "model": "kimi-k2.6",
    "messages": [
      {"role": "system", "content": "You are helping alice@corp.com"},
      {"role": "user", "content": "call +1 (415) 555-2671", "tool_calls": [{"id": "c1", "type": "function", "function": {"name": "send", "arguments": "{\\"to\\":\\"alice@corp.com\\"}"}}]}
    ],
    "temperature": 0.2
  }
  """

  @doc "Builds the preview payload from posted form/JSON params."
  @spec preview(term()) :: map()
  def preview(params) when is_map(params) do
    text = text_param(params["text"])
    mode = if params["mode"] == "scrub", do: "scrub", else: "redact"

    %{
      "mode" => mode,
      "text" => text_preview(text, mode),
      "body" => body_preview(decode_body(params["body"])),
      "stats" => stats(),
      "config" => config()
    }
  end

  def preview(_params), do: %{"error" => "params must be an object"}

  defp text_param(value) when is_binary(value), do: value
  defp text_param(_value), do: ""

  defp text_preview(text, "scrub") do
    %{"redacted" => Scrub.scrub_secrets(text), "matches" => [], "segments" => nil}
  end

  defp text_preview(text, _redact) do
    %{redacted: redacted, matches: matches} = Redaction.analyze(text)

    %{
      "redacted" => redacted,
      "matches" => Enum.map(matches, &match_json/1),
      "segments" => segments(text, matches)
    }
  end

  defp match_json(match) do
    %{
      "kind" => Atom.to_string(match.kind),
      "value" => match.value,
      "placeholder" => match.placeholder,
      "start" => match.start,
      "end" => match.end
    }
  end

  # Alternating `%{"text" => …}` and `%{"placeholder" => …, "kind" => …}` runs,
  # so the browser can highlight spans without recomputing offsets.
  defp segments(text, matches) do
    {segments, last} =
      Enum.reduce(matches, {[], 0}, fn match, {acc, position} ->
        before = %{"text" => binary_part(text, position, match.start - position)}

        badge = %{
          "kind" => Atom.to_string(match.kind),
          "value" => match.value,
          "placeholder" => match.placeholder
        }

        {[badge, before | acc], match.end}
      end)

    tail = %{"text" => binary_part(text, last, byte_size(text) - last)}
    Enum.reverse([tail | segments])
  end

  defp decode_body(nil), do: nil
  defp decode_body(""), do: nil

  defp decode_body(body) when is_binary(body) do
    case Jason.decode(body) do
      {:ok, decoded} when is_map(decoded) -> decoded
      {:ok, _other} -> {:invalid, "top-level JSON must be an object"}
      {:error, error} -> {:invalid, Exception.message(error)}
    end
  end

  defp decode_body(_body), do: nil

  defp body_preview(nil), do: nil

  defp body_preview({:invalid, message}), do: %{"valid" => false, "error" => message}

  defp body_preview(%{} = body) do
    redacted = Redaction.redact_body(body)
    %{"valid" => true, "redacted" => redacted, "changed" => redacted != body}
  end

  defp stats do
    case Store.stats() do
      %{entries: entries} -> %{"entries" => entries}
    end
  end

  defp config do
    Redaction.config()
    |> Enum.into(%{}, fn {key, value} -> {to_string(key), value} end)
  end

  @doc "The preview page."
  @spec render() :: String.t()
  def render do
    """
    <!DOCTYPE html>
    <html lang="en">
    <head>
      <meta charset="UTF-8">
      <meta name="viewport" content="width=device-width, initial-scale=1.0">
      <title>Exhub PII Redaction Preview</title>
      <style>
        * { box-sizing: border-box; margin: 0; padding: 0; }
        body {
          font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
          background: #0d1117; color: #c9d1d9; line-height: 1.5; font-size: 14px;
        }
        header {
          background: #161b22; border-bottom: 1px solid #30363d;
          padding: 14px 20px; display: flex; align-items: baseline; gap: 16px;
          position: sticky; top: 0; z-index: 5;
        }
        header h1 { font-size: 16px; font-weight: 600; }
        header .muted { color: #8b949e; font-size: 12px; }
        #stats { margin-left: auto; font-size: 12px; color: #8b949e; }
        #stats b { color: #58a6ff; font-weight: 600; }
        main {
          display: grid; gap: 16px; padding: 16px;
          grid-template-columns: minmax(0, 1fr) minmax(0, 1fr) 260px;
          align-items: start;
        }
        @media (max-width: 1100px) { main { grid-template-columns: minmax(0, 1fr); } }
        section, aside {
          background: #161b22; border: 1px solid #30363d; border-radius: 8px; padding: 14px;
        }
        h2 {
          font-size: 12px; text-transform: uppercase; letter-spacing: .06em;
          color: #8b949e; margin-bottom: 10px; font-weight: 600;
        }
        textarea {
          width: 100%; min-height: 150px; resize: vertical; padding: 10px;
          background: #0d1117; color: #c9d1d9; border: 1px solid #30363d;
          border-radius: 6px; font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
          font-size: 12.5px; line-height: 1.5;
        }
        textarea:focus { outline: none; border-color: #388bfd; }
        .row { display: flex; align-items: center; gap: 14px; margin: 10px 0; }
        .row label { display: flex; align-items: center; gap: 5px; color: #c9d1d9; cursor: pointer; }
        .hint { color: #8b949e; font-size: 12px; }
        pre, .out {
          background: #0d1117; border: 1px solid #30363d; border-radius: 6px;
          padding: 10px; overflow: auto; font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
          font-size: 12.5px; line-height: 1.55; white-space: pre-wrap; word-break: break-word;
        }
        .out { margin-top: 10px; min-height: 44px; }
        #highlight { margin-top: 10px; }
        .badge {
          border-radius: 4px; padding: 0 3px; font-weight: 600;
          border-bottom: 2px solid currentColor; cursor: help;
        }
        .badge[data-kind="EMAIL"] { color: #d2a8ff; background: rgba(188,140,255,.12); }
        .badge[data-kind="PHONE"] { color: #7ee787; background: rgba(126,231,135,.12); }
        .badge[data-kind="CARD"] { color: #ffa657; background: rgba(255,166,87,.12); }
        .badge[data-kind="ID"] { color: #79c0ff; background: rgba(121,192,255,.12); }
        .badge[data-kind="TOKEN"] { color: #ff7b72; background: rgba(255,123,114,.12); }
        table { width: 100%; border-collapse: collapse; margin-top: 10px; font-size: 12px; }
        th, td { text-align: left; padding: 5px 6px; border-bottom: 1px solid #21262d; }
        th { color: #8b949e; font-weight: 600; }
        td.mono, .mono { font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
        td.kind { font-weight: 600; }
        .ok { color: #7ee787; } .bad { color: #ff7b72; } .dim { color: #8b949e; }
        dl { display: grid; grid-template-columns: auto 1fr; gap: 4px 10px; font-size: 12px; }
        dt { color: #8b949e; } dd { word-break: break-word; }
        footer { padding: 0 20px 24px; color: #8b949e; font-size: 12px; }
        code { font-family: ui-monospace, SFMono-Regular, Menlo, monospace; color: #79c0ff; }
      </style>
    </head>
    <body>
      <header>
        <h1>PII Redaction Preview</h1>
        <span class="muted">the exact code path the proxy uses — not a simulation</span>
        <span id="stats">store: <b id="entries">–</b> identities</span>
      </header>

      <main>
        <section>
          <h2>Text</h2>
          <textarea id="text" spellcheck="false"></textarea>
          <div class="row">
            <label><input type="radio" name="mode" value="redact" checked> placeholders</label>
            <label><input type="radio" name="mode" value="scrub"> boundary scrub</label>
            <span class="hint" id="modeHint">numbered, stable per VM</span>
          </div>
          <div id="highlight" class="out"></div>
          <pre id="redacted" style="margin-top:10px"></pre>
          <table id="matches">
            <thead><tr><th>kind</th><th>original</th><th>placeholder</th><th>bytes</th></tr></thead>
            <tbody></tbody>
          </table>
        </section>

        <section>
          <h2>Request body (<code>redact_body/1</code>)</h2>
          <textarea id="body" spellcheck="false"></textarea>
          <div class="row"><span class="hint" id="bodyState">–</span></div>
          <pre id="bodyOut"></pre>
        </section>

        <aside>
          <h2>Effective config</h2>
          <dl id="config"></dl>
          <p class="hint" style="margin-top:12px">
            Escape hatch: send <code>x-exhub-pii-redaction: off</code> on a proxied request.
            <code>tool_calls</code> arguments are never redacted.
          </p>
        </aside>
      </main>

      <footer>
        Fed by <code>POST /preview</code> · detectors: TOKEN &gt; EMAIL &gt; CARD (Luhn) &gt; PHONE &gt; ID
      </footer>

      <script>
        const textEl = document.getElementById('text');
        const bodyEl = document.getElementById('body');
        const highlightEl = document.getElementById('highlight');
        const redactedEl = document.getElementById('redacted');
        const matchesBody = document.querySelector('#matches tbody');
        const bodyOut = document.getElementById('bodyOut');
        const bodyState = document.getElementById('bodyState');
        const configEl = document.getElementById('config');
        const entriesEl = document.getElementById('entries');
        const modeHint = document.getElementById('modeHint');

        textEl.value = __SAMPLE_TEXT__;
        bodyEl.value = __SAMPLE_BODY__;

        let timer = null;

        function mode() {
          const checked = document.querySelector('input[name="mode"]:checked');
          return checked ? checked.value : 'redact';
        }

        function schedule() {
          clearTimeout(timer);
          timer = setTimeout(run, 250);
        }

        function textNode(value) {
          return document.createTextNode(value);
        }

        function renderSegments(segments) {
          highlightEl.replaceChildren();
          (segments || []).forEach(function (segment) {
            if (segment.text !== undefined) {
              highlightEl.appendChild(textNode(segment.text));
            } else {
              const span = document.createElement('span');
              span.className = 'badge';
              span.dataset.kind = segment.kind;
              span.textContent = segment.placeholder;
              span.title = segment.kind + ': ' + segment.value;
              highlightEl.appendChild(span);
            }
          });
        }

        function renderMatches(matches) {
          matchesBody.replaceChildren();
          (matches || []).forEach(function (m) {
            const tr = document.createElement('tr');
            [['kind', m.kind], ['mono', m.value], ['mono', m.placeholder], ['dim', m.start + '–' + m.end]]
              .forEach(function (cell) {
                const td = document.createElement('td');
                td.className = cell[0];
                td.textContent = cell[1];
                tr.appendChild(td);
              });
            matchesBody.appendChild(tr);
          });
        }

        function renderConfig(config) {
          configEl.replaceChildren();
          Object.keys(config).sort().forEach(function (key) {
            const dt = document.createElement('dt');
            dt.textContent = key;
            const dd = document.createElement('dd');
            dd.textContent = Array.isArray(config[key]) ? config[key].join(', ') : String(config[key]);
            configEl.append(dt, dd);
          });
        }

        async function run() {
          const payload = { text: textEl.value, body: bodyEl.value, mode: mode() };
          let result;
          try {
            const response = await fetch('/preview', {
              method: 'POST',
              headers: { 'content-type': 'application/json' },
              body: JSON.stringify(payload)
            });
            result = await response.json();
          } catch (error) {
            redactedEl.textContent = 'preview failed: ' + error;
            return;
          }

          entriesEl.textContent = result.stats.entries;
          renderConfig(result.config);

          const text = result.text || {};
          if (text.segments) {
            renderSegments(text.segments);
          } else {
            highlightEl.replaceChildren();
          }
          redactedEl.textContent = text.redacted || '';
          renderMatches(text.matches);
          modeHint.textContent = result.mode === 'scrub'
            ? '[REDACTED:xxxx] for logs and errors'
            : 'numbered, stable per VM';

          const body = result.body;
          if (!body) {
            bodyState.textContent = 'empty';
            bodyOut.textContent = '';
          } else if (!body.valid) {
            bodyState.textContent = 'invalid JSON: ' + body.error;
            bodyState.className = 'hint bad';
            bodyOut.textContent = '';
          } else {
            bodyState.textContent = body.changed ? 'redacted' : 'nothing to redact';
            bodyState.className = 'hint ' + (body.changed ? 'ok' : 'dim');
            bodyOut.textContent = JSON.stringify(body.redacted, null, 2);
          }
        }

        textEl.addEventListener('input', schedule);
        bodyEl.addEventListener('input', schedule);
        document.querySelectorAll('input[name="mode"]').forEach(function (el) {
          el.addEventListener('change', schedule);
        });

        run();
      </script>
    </body>
    </html>
    """
    |> String.replace("__SAMPLE_TEXT__", Jason.encode!(@sample_text))
    |> String.replace("__SAMPLE_BODY__", Jason.encode!(@sample_body))
  end
end
