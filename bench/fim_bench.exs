Code.require_file("fim_cases.exs", __DIR__)

defmodule Exhub.Fim.Bench do
  @moduledoc """
  Benchmark for the MoArk FIM provider (and its prompt/sanitization).

  Runs every case from `bench/fim_cases.exs` through the provider and scores
  each completion for:

    * `expected?` — a case's expect regex matches the completion
    * `echo-after?` — the completion repeats text that follows the cursor
    * `double-indent?` — completion starts with indentation after an existing
      indentation-only cursor line
    * `dedent-leak?` — a later completion line falls below the cursor's block
      indentation (e.g. a copied closing `end` or a new top-level `def`)
    * `fence?` — markdown fence / prompt artefact leaked
    * `useful?` — non-empty and none of the defects above and `expected?`

  Two configurations are compared:

    * `raw` — the request body from `Exhub.Fim.Client.request_body/2`, with the
      streamed answer parsed but not sanitized
    * `complete` — `Exhub.Fim.Client.complete/3` (prompt + sanitize)

  Run locally against the running ExHub router (no secret needed):

      FIM_BENCH_ENDPOINT=http://127.0.0.1:9069/openai/v1/chat/completions \\
      FIM_BENCH_API_KEY=local \\
      MIX_ENV=test mix run --no-start bench/fim_bench.exs

  Or inside the running release VM (uses the server-side key):

      _build/prod/rel/exhub/bin/exhub rpc \\
        'Code.eval_file("/Users/edmondfrank/.emacs.d/site-lisp/exhub/bench/fim_bench.exs")'

  Writes `bench/results/fim-moark-<stamp>.md` and `.jsonl`.
  """

  alias Exhub.Fim.BenchCases
  alias Exhub.Fim.Client

  @timeout_ms 30_000

  def run do
    {:ok, _} = Application.ensure_all_started(:httpoison)
    {:ok, _} = Application.ensure_all_started(:jason)

    endpoint = System.get_env("FIM_BENCH_ENDPOINT")
    api_key = System.get_env("FIM_BENCH_API_KEY")
    model = System.get_env("FIM_BENCH_MODEL")
    extra_opts = opts_for(endpoint, api_key, model)

    cases = BenchCases.cases()
    configs = ["complete", "raw"]

    results =
      for config <- configs, c <- cases do
        run_case(config, c, extra_opts)
      end

    stamp = Calendar.strftime(DateTime.utc_now(), "%Y%m%d-%H%M%S")
    base = Path.expand("..", __DIR__)
    results_dir = Path.join([base, "bench", "results"])
    File.mkdir_p!(results_dir)
    slug = model_slug(model)
    md_path = Path.join(results_dir, "fim-moark#{slug}-#{stamp}.md")
    jsonl_path = Path.join(results_dir, "fim-moark#{slug}-#{stamp}.jsonl")

    File.write!(md_path, render_markdown(results, endpoint, model))
    File.write!(jsonl_path, Enum.map_join(results, "", &(Jason.encode!(&1) <> "\n")))

    IO.puts("wrote #{md_path}")
    IO.puts(summary(results))
    results
  end

  defp opts_for(endpoint, api_key, model) do
    %{"timeout_ms" => @timeout_ms}
    |> maybe_put("endpoint", endpoint)
    |> maybe_put("api_key", api_key)
    |> maybe_put("model", model)
  end

  defp model_slug(nil), do: ""
  defp model_slug(""), do: ""

  defp model_slug(model) do
    "-" <> (model |> String.downcase() |> String.replace(~r/[^a-z0-9]+/, "-") |> String.trim("-"))
  end

  defp maybe_put(opts, _key, nil), do: opts
  defp maybe_put(opts, _key, ""), do: opts
  defp maybe_put(opts, key, value), do: Map.put(opts, key, value)

  defp run_case(config, c, extra_opts) do
    context = %{
      "before-cursor" => c.before,
      "after-cursor" => c.after,
      "language-and-tab" => c.language_comment
    }

    started = System.monotonic_time(:millisecond)
    completion = complete(config, context, extra_opts)
    latency = System.monotonic_time(:millisecond) - started

    metrics = score(completion, c)

    %{
      config: config,
      id: c.id,
      kind: c.kind,
      completion: completion,
      latency_ms: latency,
      metrics: metrics
    }
  end

  defp complete("complete", context, extra_opts) do
    case Client.complete("moark", context, extra_opts) do
      {:ok, text} -> text
      {:error, reason} -> "__ERROR__ #{inspect(reason)}"
    end
  end

  defp complete("raw", context, extra_opts) do
    config = Client.provider_config("moark", extra_opts)
    body = Client.request_body(config, context)

    headers = [
      {"Content-Type", "application/json"},
      {"Authorization", "Bearer #{config.api_key}"}
    ]

    http_opts =
      [recv_timeout: @timeout_ms]
      |> then(fn o ->
        proxy = Application.get_env(:exhub, :proxy, "")

        if is_binary(proxy) and proxy != "" and not Client.local_endpoint?(config.endpoint),
          do: Keyword.put(o, :proxy, proxy),
          else: o
      end)

    case HTTPoison.post(config.endpoint, Jason.encode!(body), headers, http_opts) do
      {:ok, %{status_code: status, body: resp}} when status in 200..299 ->
        Client.parse_sse(resp)

      {:ok, %{status_code: status, body: resp}} ->
        "__HTTP_#{status}__ #{String.slice(to_string(resp), 0, 200)}"

      {:error, reason} ->
        "__ERROR__ #{inspect(reason)}"
    end
  end

  # ---------------------------------------------------------------------------
  # Scoring
  # ---------------------------------------------------------------------------

  defp score(completion, c) do
    trimmed = completion |> String.trim_trailing() |> String.trim_leading("\n")
    lines = String.split(trimmed, "\n")

    %{
      empty?: String.trim(completion) == "",
      error?:
        String.starts_with?(completion, "__ERROR__") or String.starts_with?(completion, "__HTTP_"),
      chars: String.length(completion),
      lines: length(lines),
      expected?: Enum.any?(c.expect, &Regex.match?(&1, completion)),
      echo_after?: echo_after?(completion, c.after),
      double_indent?: double_indent?(completion, c.before),
      dedent_leak?: dedent_leak?(completion, c.before),
      fence?: fence?(completion),
      useful?: useful?(completion, c)
    }
  end

  defp useful?(completion, c) do
    m = %{
      expected?: Enum.any?(c.expect, &Regex.match?(&1, completion)),
      echo_after?: echo_after?(completion, c.after),
      double_indent?: double_indent?(completion, c.before),
      dedent_leak?: dedent_leak?(completion, c.before),
      fence?: fence?(completion)
    }

    String.trim(completion) != "" and
      not String.starts_with?(completion, "__") and
      m.expected? and not m.echo_after? and not m.double_indent? and
      not m.dedent_leak? and not m.fence?
  end

  defp echo_after?(completion, after_text) do
    after_lines =
      after_text
      |> String.split("\n")
      |> Enum.map(&String.trim/1)
      |> Enum.reject(&(String.length(&1) < 3))
      |> Enum.uniq()

    completion_lines =
      completion
      |> String.split("\n")
      |> Enum.map(&String.trim/1)
      |> Enum.reject(&(&1 == ""))

    Enum.any?(completion_lines, fn line ->
      line in after_lines or
        Enum.any?(after_lines, fn al -> String.length(al) >= 6 and String.contains?(line, al) end)
    end)
  end

  defp double_indent?(completion, before) do
    last_line = before |> String.split("\n") |> List.last()
    at_indent_only? = String.length(last_line) > 0 and String.trim(last_line) == ""
    at_indent_only? and Regex.match?(~r/\A[ \t]/, completion)
  end

  defp dedent_leak?(completion, before) do
    base_indent = leading_indent(before |> String.split("\n") |> List.last())

    completion
    |> String.split("\n")
    |> Enum.drop(1)
    |> Enum.reject(&(String.trim(&1) == ""))
    |> Enum.any?(fn line -> leading_indent(line) < base_indent end)
  end

  defp leading_indent(line) do
    case Regex.run(~r/\A[ \t]*/, line) do
      [ws] -> String.length(ws)
      _ -> 0
    end
  end

  defp fence?(completion) do
    String.contains?(completion, "```") or
      String.contains?(completion, "<contextBeforeCursor>") or
      String.contains?(completion, "<contextAfterCursor>") or
      String.contains?(completion, "<cursorPosition>") or
      String.contains?(completion, "<endCompletion>")
  end

  # ---------------------------------------------------------------------------
  # Report
  # ---------------------------------------------------------------------------

  defp summary(results) do
    results
    |> Enum.group_by(& &1.config)
    |> Enum.map(fn {config, rows} ->
      useful = Enum.count(rows, & &1.metrics.useful?)
      echo = Enum.count(rows, & &1.metrics.echo_after?)
      indent = Enum.count(rows, & &1.metrics.double_indent?)
      dedent = Enum.count(rows, & &1.metrics.dedent_leak?)
      fences = Enum.count(rows, & &1.metrics.fence?)
      avg = avg_latency(rows)

      "#{config}: useful #{useful}/#{length(rows)}, echo #{echo}, double-indent #{indent}, dedent-leak #{dedent}, fence #{fences}, avg #{avg}ms"
    end)
    |> Enum.join("\n")
  end

  defp avg_latency(rows) do
    if rows == [] do
      0
    else
      div(Enum.sum(Enum.map(rows, & &1.latency_ms)), length(rows))
    end
  end

  defp render_markdown(results, endpoint, model) do
    endpoint = endpoint || "provider default"

    lines = [
      "# FIM MoArk benchmark",
      "",
      "- endpoint: `#{endpoint}`",
      "- model: `#{model || "provider default"}`",
      "- time: #{DateTime.utc_now() |> DateTime.truncate(:second) |> DateTime.to_iso8601()}",
      "",
      "```",
      summary(results),
      "```",
      ""
    ]

    by_id = Enum.group_by(results, & &1.id)

    case_lines =
      Enum.flat_map(by_id, fn {id, rows} ->
        ["## #{id}"]
        |> Enum.concat(
          Enum.map(rows, fn r ->
            m = r.metrics

            flags =
              [
                m.error? && "error",
                m.empty? && "empty",
                not m.expected? && "unexpected",
                m.echo_after? && "echo-after",
                m.double_indent? && "double-indent",
                m.dedent_leak? && "dedent-leak",
                m.fence? && "fence"
              ]
              |> Enum.filter(& &1)
              |> Enum.join(", ")

            """
            - **#{r.config}** (#{r.latency_ms}ms, #{m.lines} lines, flags: #{if flags == "", do: "none", else: flags})
              ```
              #{r.completion |> String.replace("```", "'''")}
              ```
            """
          end)
        )
      end)

    Enum.join(lines ++ case_lines, "\n")
  end
end

Exhub.Fim.Bench.run()
