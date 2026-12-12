defmodule Exhub.Redaction.Bench do
  @moduledoc """
  Microbenchmark for `Exhub.Redaction.Vault`, the secret-value masker that runs
  on every MCP `tools/call` response.

  Run with:

      MIX_ENV=dev mix run --no-start bench/secret_mask_bench.exs

  The entry set mirrors the live vault's shape (61 values, lengths 16–1482).
  Values are synthetic, so the numbers describe the algorithm, not any secret.
  Writes `bench/results/secret-mask-<stamp>.md`.
  """

  alias Exhub.Redaction.Vault

  # Value lengths drawn from `priv/secret_vault` (>= 12, the default minimum).
  @lengths [
    16,
    16,
    19,
    23,
    32,
    32,
    35,
    36,
    36,
    39,
    40,
    40,
    40,
    40,
    43,
    51,
    51,
    51,
    51,
    51,
    51,
    56,
    70,
    73,
    100,
    108,
    115,
    125,
    1482
  ]

  @alnum ~c"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"

  def run do
    :rand.seed(:exsss, {11, 22, 33})

    pairs =
      for i <- 1..61 do
        {"SECRET_#{i}", rand_value(Enum.at(@lengths, rem(i - 1, length(@lengths))))}
      end

    Vault.load_entries(pairs)
    entries = Vault.matcher()
    entry_count = length(Vault.entries())

    small = text(1_024)
    ten_k = text(10_000)
    medium = text(50_000)
    large = text(1_024_000)
    hit = with_secret(ten_k, Enum.take(Enum.map(pairs, &elem(&1, 1)), 3))
    structured = structured_response()
    nested = nested_response()

    rows = [
      run_case("1 KB text", small, entries, 20_000, :mask, "1 KB Jason.encode!"),
      run_case("10 KB text", ten_k, entries, 4_000, :mask, "10 KB Jason.encode!"),
      run_case("50 KB text", medium, entries, 800, :mask, "50 KB Jason.encode!"),
      run_case("1 MB text", large, entries, 40, :mask, "1 MB Jason.encode!"),
      run_case("10 KB, 3 secret hits", hit, entries, 2_000, :mask, "10 KB Jason.encode!"),
      run_case(
        "structured 200x180B strings",
        structured,
        entries,
        300,
        :mask,
        "structured Jason.encode!"
      ),
      run_case(
        "nested: 8 KB text + 200 KB image",
        nested,
        entries,
        200,
        :mask,
        "nested Jason.encode!"
      ),
      run_case("1 KB, no entries (disabled)", small, [], 50_000, :mask, "1 KB Jason.encode!"),
      run_case("1 KB end-to-end mask_term/1", small, entries, 20_000, :e2e, "1 KB Jason.encode!"),
      run_case("50 KB end-to-end mask_term/1", medium, entries, 800, :e2e, "50 KB Jason.encode!"),
      run_case("1 KB Jason.encode!", small, entries, 20_000, :json, nil),
      run_case("10 KB Jason.encode!", ten_k, entries, 4_000, :json, nil),
      run_case("50 KB Jason.encode!", medium, entries, 800, :json, nil),
      run_case("1 MB Jason.encode!", large, entries, 40, :json, nil),
      run_case("structured Jason.encode!", structured, entries, 300, :json, nil),
      run_case("nested Jason.encode!", nested, entries, 200, :json, nil)
    ]

    report(rows, entry_count)
  end

  # --- cases ---

  defp run_case(name, term, entries, iters, mode, baseline) do
    fun =
      case mode do
        :mask -> fn -> Vault.mask_term(term, entries) end
        :e2e -> fn -> Vault.mask_term(term) end
        :json -> fn -> Jason.encode!(term) end
      end

    us = measure(fun, iters)

    # JSON rows pay for the whole payload; mask rows skip image/audio parts.
    bytes = if mode == :json, do: byte_size(Jason.encode!(term)), else: scanned_bytes(term)

    %{
      name: name,
      iters: iters,
      us: us,
      mbps: bytes / max(us, 0.001),
      kind: mode,
      baseline: baseline
    }
  end

  # --- measurement ---

  defp measure(fun, iters) do
    loop(max(div(iters, 10), 1), fun)
    {us, :ok} = :timer.tc(fn -> loop(iters, fun) end)
    us / iters
  end

  defp loop(0, _fun), do: :ok

  defp loop(n, fun) do
    fun.()
    loop(n - 1, fun)
  end

  # --- payloads ---

  defp text(bytes) do
    base = "The quick brown fox jumps over the lazy dog; upstream response handled cleanly. "

    (base <> String.duplicate(base, div(bytes, byte_size(base)) + 1))
    |> binary_part(0, bytes)
  end

  defp with_secret(body, values) do
    Enum.reduce(values, body, fn value, acc ->
      String.replace(acc, "cleanly", "cleanly " <> value, global: false)
    end)
  end

  defp structured_response do
    %{
      "structuredContent" => %{
        "items" => for(i <- 1..200, do: %{"id" => i, "note" => text(180)})
      },
      "isError" => false
    }
  end

  defp nested_response do
    %{
      "content" => [
        %{"type" => "text", "text" => text(8_000)},
        %{
          "type" => "image",
          "data" => Base.encode64(:crypto.strong_rand_bytes(150_000)),
          "mimeType" => "image/png"
        }
      ],
      "structuredContent" => %{
        "items" => for(i <- 1..200, do: %{"id" => i, "note" => text(180)})
      },
      "isError" => false
    }
  end

  defp rand_value(len) do
    for _ <- 1..len, into: "", do: <<Enum.random(@alnum)>>
  end

  # Bytes the masker actually visits: every string except image/audio payloads.
  defp scanned_bytes(term) when is_binary(term), do: byte_size(term)
  defp scanned_bytes(%{"type" => type}) when type in ["image", "audio"], do: 0

  defp scanned_bytes(%{} = map),
    do: map |> Map.values() |> Enum.map(&scanned_bytes/1) |> Enum.sum()

  defp scanned_bytes(list) when is_list(list), do: Enum.map(list, &scanned_bytes/1) |> Enum.sum()
  defp scanned_bytes(_), do: 0

  # --- report ---

  defp report(rows, entry_count) do
    by_name = Map.new(rows, fn r -> {r.name, r.us} end)

    bodies =
      Enum.map(rows, fn row ->
        ratio =
          case row.baseline && Map.get(by_name, row.baseline) do
            nil -> "—"
            json -> "#{Float.round(row.us / max(json, 0.001), 2)}x"
          end

        mbps = if row.name =~ "no entries", do: "—", else: fmt_mb(row.mbps)
        "| #{row.name} | #{row.iters} | #{fmt_us(row.us)} | #{mbps} | #{ratio} |"
      end)

    md =
      [
        "# Secret-mask benchmark",
        "",
        "Entries: #{entry_count} synthetic vault values (mirrors the live set).",
        "Elixir #{System.version()} / OTP #{System.otp_release()}, single run, warm loops.",
        "`vs JSON` = mask time ÷ `Jason.encode!` time for the same payload.",
        "",
        "| Case | Iters | µs/op | MB/s* | vs JSON |",
        "|------|------:|------:|------:|--------:|",
        bodies,
        "",
        "\\* MB/s for mask rows uses the bytes the masker visits (image/audio skipped);",
        "JSON rows use the full encoded size.",
        ""
      ]
      |> List.flatten()
      |> Enum.join("\n")

    IO.puts(md)
    write(md)
  end

  defp fmt_us(us) when us >= 1000, do: "#{Float.round(us / 1000, 2)} ms"
  defp fmt_us(us), do: "#{Float.round(us, 1)} µs"

  defp fmt_mb(mbps) when mbps >= 1, do: "#{Float.round(mbps, 1)}"
  defp fmt_mb(mbps), do: "#{Float.round(mbps, 3)}"

  defp write(md) do
    root = Path.expand("..", __DIR__)
    dir = Path.join([root, "bench", "results"])
    File.mkdir_p!(dir)
    stamp = Calendar.strftime(DateTime.utc_now(), "%Y%m%d-%H%M%S")
    path = Path.join(dir, "secret-mask-#{stamp}.md")
    File.write!(path, md)
    IO.puts("wrote #{path}")
  end
end

Exhub.Redaction.Bench.run()
