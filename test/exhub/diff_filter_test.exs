defmodule Exhub.DiffFilterTest do
  use ExUnit.Case, async: true

  alias Exhub.DiffFilter

  @two_file_diff """
  diff --git a/lib/a.ex b/lib/a.ex
  --- a/lib/a.ex
  +++ b/lib/a.ex
  @@ -1,3 +1,3 @@
   defmodule A do
  -  def a, do: 1
  +  def a, do: 2
   end
  diff --git a/lib/b.ex b/lib/b.ex
  --- a/lib/b.ex
  +++ b/lib/b.ex
  @@ -1,2 +1,2 @@
   defmodule B do
  -  def b, do: 1
  +  def b, do: 2
   end
  """

  @two_hunk_diff """
  diff --git a/lib/a.ex b/lib/a.ex
  --- a/lib/a.ex
  +++ b/lib/a.ex
  @@ -1,2 +1,2 @@
   defmodule A do
  -  def a, do: 1
  +  def a, do: 2
  @@ -10,2 +10,2 @@
   defmodule A do
  -  def b, do: 1
  +  def b, do: 2
  """

  @non_git_diff """
  --- a/notes.txt
  +++ b/notes.txt
  @@ -1 +1 @@
  -old
  +new
  """

  @binary_diff """
  diff --git a/logo.png b/logo.png
  index 123..456 100644
  Binary files a/logo.png and b/logo.png differ
  """

  defp noul(probability) do
    {:ok, %{"answers" => %{"relevant" => %{"type" => "noul", "noul" => probability}}}}
  end

  defp keep_files(states) do
    fn state, _questions, _opts ->
      if Enum.any?(states, &String.contains?(state, &1)), do: noul(0.9), else: noul(0.1)
    end
  end

  describe "parse/1" do
    test "splits a git diff into file blocks with their hunks" do
      parsed = DiffFilter.parse(@two_file_diff)

      assert Enum.map(parsed.files, & &1.path) == ["lib/a.ex", "lib/b.ex"]
      assert Enum.map(parsed.files, &length(&1.hunks)) == [1, 1]

      first = hd(parsed.files)
      assert hd(first.hunks).header == "@@ -1,3 +1,3 @@"

      assert hd(first.hunks).body == [
               " defmodule A do",
               "-  def a, do: 1",
               "+  def a, do: 2",
               " end"
             ]
    end

    test "round-trips the diff unchanged" do
      assert DiffFilter.render(DiffFilter.parse(@two_file_diff)) == @two_file_diff
    end

    test "handles a non-git unified diff" do
      parsed = DiffFilter.parse(@non_git_diff)

      assert length(parsed.files) == 1
      assert hd(parsed.files).path == "notes.txt"
      assert length(hd(parsed.files).hunks) == 1
      assert DiffFilter.render(parsed) == @non_git_diff
    end

    test "keeps a binary file block that has no hunks" do
      parsed = DiffFilter.parse(@binary_diff)

      assert length(parsed.files) == 1
      assert hd(parsed.files).hunks == []
      assert DiffFilter.render(parsed) == @binary_diff
    end

    test "separates several hunks of one file" do
      parsed = DiffFilter.parse(@two_hunk_diff)

      assert length(parsed.files) == 1
      assert length(hd(parsed.files).hunks) == 2
    end

    test "treats plain text as a preamble, not a diff" do
      parsed = DiffFilter.parse("not a diff\n")

      assert parsed.files == []
      assert parsed.preamble == ["not a diff", ""]
    end
  end

  describe "filter/3" do
    test "keeps only the hunks relevant to the purpose" do
      {:ok, result} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          decider: keep_files(["lib/a.ex"])
        )

      assert result["diff"] =~ "lib/a.ex"
      refute result["diff"] =~ "lib/b.ex"

      assert result["filter"] == %{
               "applied" => true,
               "enabled" => true,
               "purpose" => "fix A",
               "model" => "d3-flash",
               "hunks_total" => 2,
               "hunks_judged" => 2,
               "hunks_relevant" => 1,
               "hunks_dropped" => 1,
               "hunks_failed" => 0,
               "hunks_kept" => 1,
               "files_total" => 2,
               "files_kept" => 1,
               "fallback" => false,
               "reason" => nil
             }
    end

    test "judges each hunk with the purpose in the instructions and the hunk in the state" do
      {:ok, agent} = Agent.start_link(fn -> [] end)

      decider = fn state, questions, opts ->
        Agent.update(agent, &[{state, questions, opts} | &1])
        noul(0.9)
      end

      {:ok, _result} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          decider: decider
        )

      calls = Agent.get(agent, & &1)
      assert length(calls) == 2
      assert Enum.all?(calls, fn {state, _questions, _opts} -> state =~ "Hunk: @@ -1," end)

      {state, questions, opts} =
        Enum.find(calls, fn {state, _questions, _opts} -> state =~ "lib/a.ex" end)

      assert state =~ "File: lib/a.ex"
      assert state =~ " defmodule A do"
      assert questions["relevant"]["type"] == "noul"
      assert questions["relevant"]["instructions"] =~ "fix A"
      assert questions["relevant"]["instructions"] =~ "When unsure"
      assert opts[:model] == "d3-flash"
      assert opts[:compact] == true
    end

    test "fails open when a decision errors" do
      decider = fn state, _questions, _opts ->
        if String.contains?(state, "lib/a.ex"), do: noul(0.9), else: {:error, "boom"}
      end

      {:ok, result} =
        DiffFilter.filter(@two_file_diff, "fix A", enabled: true, decider: decider)

      assert result["diff"] =~ "lib/a.ex"
      assert result["diff"] =~ "lib/b.ex"
      assert result["filter"]["hunks_failed"] == 1
      assert result["filter"]["hunks_kept"] == 2
    end

    test "fails open when the decider raises" do
      decider = fn _state, _questions, _opts -> raise "kaboom" end

      {:ok, result} =
        DiffFilter.filter(@two_file_diff, "fix A", enabled: true, decider: decider)

      assert result["filter"]["hunks_failed"] == 2
      assert result["filter"]["hunks_kept"] == 2
    end

    test "falls back to the full diff when nothing is relevant" do
      {:ok, result} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          decider: fn _state, _questions, _opts -> noul(0.01) end
        )

      assert result["diff"] == @two_file_diff
      assert result["filter"]["fallback"] == true
      assert result["filter"]["hunks_kept"] == 2
      assert result["filter"]["hunks_dropped"] == 2
    end

    test "respects a custom threshold" do
      decider = fn _state, _questions, _opts -> noul(0.6) end

      {:ok, dropped} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          decider: decider,
          threshold: 0.9
        )

      assert dropped["filter"]["hunks_dropped"] == 2

      {:ok, kept} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          decider: decider,
          threshold: 0.5
        )

      assert kept["filter"]["hunks_kept"] == 2
    end

    test "passes through when disabled" do
      {:ok, result} = DiffFilter.filter(@two_file_diff, "fix A", enabled: false)

      assert result["diff"] == @two_file_diff
      assert result["filter"]["enabled"] == false
      assert result["filter"]["applied"] == false
      assert result["filter"]["reason"] == "disabled"
    end

    test "passes through without a purpose" do
      {:ok, result} = DiffFilter.filter(@two_file_diff, "   ", enabled: true)

      assert result["diff"] == @two_file_diff
      assert result["filter"]["applied"] == false
      assert result["filter"]["reason"] == "no purpose"
    end

    test "passes through a body that is not a diff" do
      {:ok, result} = DiffFilter.filter("not a diff\n", "fix A", enabled: true)

      assert result["diff"] == "not a diff\n"
      assert result["filter"]["applied"] == false
      assert result["filter"]["reason"] == "not a unified diff"
    end

    test "passes through a diff with no hunks" do
      {:ok, result} = DiffFilter.filter(@binary_diff, "fix A", enabled: true)

      assert result["diff"] == @binary_diff
      assert result["filter"]["applied"] == false
      assert result["filter"]["reason"] == "no hunks"
    end

    test "skips filtering above the hunk cap" do
      {:ok, result} =
        DiffFilter.filter(@two_hunk_diff, "fix A",
          enabled: true,
          max_hunks: 1,
          decider: fn _state, _questions, _opts -> noul(0.9) end
        )

      assert result["diff"] == @two_hunk_diff
      assert result["filter"]["applied"] == false
      assert result["filter"]["reason"] == "too many hunks"
      assert result["filter"]["hunks_total"] == 2
    end

    test "truncates a hunk that exceeds the state budget" do
      body = Enum.map_join(1..1500, "\n", &"+line #{&1}")

      diff = """
      diff --git a/a.txt b/a.txt
      --- a/a.txt
      +++ b/a.txt
      @@ -0,0 +1,1500 @@
      #{body}
      """

      {:ok, agent} = Agent.start_link(fn -> nil end)

      {:ok, _result} =
        DiffFilter.filter(diff, "focus",
          enabled: true,
          state_char_limit: 6000,
          decider: fn state, _questions, _opts ->
            Agent.update(agent, fn _ -> state end)
            noul(0.9)
          end
        )

      state = Agent.get(agent, & &1)
      assert String.length(state) <= 6000
      assert state =~ "…"
    end

    test "lets the caller override the model" do
      {:ok, agent} = Agent.start_link(fn -> nil end)

      {:ok, _result} =
        DiffFilter.filter(@two_file_diff, "fix A",
          enabled: true,
          model: "APUS-OpenJev-v1-9B",
          decider: fn _state, _questions, opts ->
            Agent.update(agent, fn _ -> opts end)
            noul(0.9)
          end
        )

      assert Agent.get(agent, & &1)[:model] == "APUS-OpenJev-v1-9B"
    end
  end
end
