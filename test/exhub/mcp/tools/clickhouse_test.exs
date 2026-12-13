defmodule Exhub.MCP.Tools.ClickHouseTest do
  use ExUnit.Case, async: true

  alias Exhub.MCP.Tools.ClickHouse

  describe "statements/1" do
    test "splits on semicolons" do
      assert ClickHouse.statements("SELECT 1; SELECT 2") == ["SELECT 1", "SELECT 2"]
    end

    test "keeps semicolons inside literals and identifiers" do
      assert ClickHouse.statements("SELECT 'a;b' AS x") == ["SELECT 'a;b' AS x"]
      assert ClickHouse.statements("SELECT \"a;b\" FROM t") == ["SELECT \"a;b\" FROM t"]
      assert ClickHouse.statements("SELECT `a;b` FROM t") == ["SELECT `a;b` FROM t"]
    end

    test "drops empty statements and a trailing semicolon" do
      assert ClickHouse.statements(" SELECT 1 ;\n; ") == ["SELECT 1"]
      assert ClickHouse.statements("") == []
    end
  end

  describe "read_only?/1" do
    test "accepts the read statements" do
      for sql <- [
            "SELECT 1",
            "select 1",
            "WITH t AS (SELECT 1) SELECT * FROM t",
            "SHOW TABLES",
            "DESCRIBE TABLE t",
            "EXPLAIN SELECT 1",
            "EXISTS TABLE t"
          ] do
        assert ClickHouse.read_only?(sql), "expected #{sql} to be read-only"
      end
    end

    test "sees through leading comments and a wrapping parenthesis" do
      assert ClickHouse.read_only?("-- explain\nSELECT 1")
      assert ClickHouse.read_only?("/* note */ SHOW TABLES")
      assert ClickHouse.read_only?("(SELECT 1)")
    end

    test "rejects anything that can change data" do
      for sql <- [
            "INSERT INTO t VALUES (1)",
            "ALTER TABLE t DELETE WHERE 1",
            "DROP TABLE t",
            "TRUNCATE TABLE t",
            "OPTIMIZE TABLE t",
            "SYSTEM RELOAD CONFIG"
          ] do
        refute ClickHouse.read_only?(sql), "expected #{sql} to be refused"
      end
    end
  end

  describe "guard_sql/2" do
    test "passes a read statement through" do
      assert ClickHouse.guard_sql("  SELECT 1 ") == {:ok, "SELECT 1"}
      assert ClickHouse.guard_sql("SHOW TABLES;") == {:ok, "SHOW TABLES"}
    end

    test "refuses a mutating statement with an actionable message" do
      assert {:error, message} = ClickHouse.guard_sql("INSERT INTO t VALUES (1)")
      assert message =~ "mutating statement"
      assert message =~ "allow_writes: true"
    end

    test "refuses a read statement with a mutating tail" do
      assert {:error, _} = ClickHouse.guard_sql("SELECT 1; DROP TABLE t")
    end

    test "allows writes only when explicitly requested" do
      assert {:ok, "INSERT INTO t VALUES (1)"} =
               ClickHouse.guard_sql("INSERT INTO t VALUES (1)", true)
    end

    test "rejects empty SQL" do
      assert {:error, "`sql` is empty"} = ClickHouse.guard_sql("   ")
    end
  end

  describe "apply_limit/3" do
    test "appends a LIMIT one row past the cap" do
      assert ClickHouse.apply_limit("SELECT 1", 10) == {"SELECT 1 LIMIT 11", 11}
      assert ClickHouse.apply_limit("SELECT 1;", 10) == {"SELECT 1 LIMIT 11", 11}
    end

    test "leaves an explicit LIMIT alone" do
      assert ClickHouse.apply_limit("SELECT 1 LIMIT 5", 10) == {"SELECT 1 LIMIT 5", nil}
      assert ClickHouse.apply_limit("SELECT 1 limit 5", 10) == {"SELECT 1 limit 5", nil}
    end

    test "ignores LIMIT inside literals and quoted identifiers" do
      assert {"SELECT 'limit' AS x LIMIT 11", 11} =
               ClickHouse.apply_limit("SELECT 'limit' AS x", 10)

      assert {"SELECT `limit` FROM t LIMIT 11", 11} =
               ClickHouse.apply_limit("SELECT `limit` FROM t", 10)
    end

    test "inserts before a trailing SETTINGS clause" do
      assert {"SELECT 1 LIMIT 11 SETTINGS max_execution_time = 1", 11} =
               ClickHouse.apply_limit("SELECT 1 SETTINGS max_execution_time = 1", 10)
    end

    test "does not touch non-read or multi-statement SQL" do
      assert {"INSERT INTO t VALUES (1)", nil} =
               ClickHouse.apply_limit("INSERT INTO t VALUES (1)", 10)

      assert {"SELECT 1; SELECT 2", nil} = ClickHouse.apply_limit("SELECT 1; SELECT 2", 10)
    end

    test "can be switched off" do
      assert {"SELECT 1", nil} = ClickHouse.apply_limit("SELECT 1", 10, false)
    end
  end

  describe "strip_literals/1" do
    test "blanks single, double and backtick quoted text" do
      assert ClickHouse.strip_literals("SELECT 'a b', \"c d\", `e f`") == "SELECT '', '', ''"
    end
  end

  describe "render_tsv/3" do
    test "renders a header row, escaping tabs, newlines and nulls" do
      cols = ["a", "b"]
      rows = [%{"a" => "x\ty", "b" => nil}, %{"a" => 2, "b" => true}]

      assert {text, meta} = ClickHouse.render_tsv(cols, rows)
      assert text == "a\tb\nx\\ty\t\\N\n2\ttrue"
      assert meta == %{total: 2, shown: 2, cols: 2}
    end

    test "keeps one row per line by escaping newlines and backslashes" do
      {text, _meta} = ClickHouse.render_tsv(["a"], [%{"a" => "x\ny\\z"}])

      assert text == "a\nx\\ny\\\\z"
      assert length(String.split(text, "\n")) == 2
    end

    test "caps rows and says how much was dropped" do
      rows = for i <- 1..6, do: %{"a" => i}
      {text, meta} = ClickHouse.render_tsv(["a"], rows, max_rows: 2)

      assert text =~ "…(truncated: showing 2 of 6 rows)"
      assert text =~ "1\n2"
      assert meta.shown == 2
      assert meta.total == 6
    end

    test "caps columns and names the first few dropped ones" do
      cols = ["a", "b", "c", "d"]

      {text, meta} =
        ClickHouse.render_tsv(cols, [%{"a" => 1, "b" => 2, "c" => 3, "d" => 4}], max_cols: 2)

      assert text =~ "…(2 more columns not shown: c, d)"
      assert text =~ "a\tb\n1\t2"
      assert meta.cols == 2
    end

    test "caps the byte size" do
      rows = for _i <- 1..5, do: %{"a" => String.duplicate("x", 40)}
      {text, meta} = ClickHouse.render_tsv(["a"], rows, max_bytes: 50)

      assert meta.shown == 1
      assert text =~ "showing 1 of 5 rows"
    end

    test "encodes nested values as JSON" do
      {text, _meta} = ClickHouse.render_tsv(["a"], [%{"a" => %{"k" => 1}}])

      assert text == "a\n{\"k\":1}"
    end

    test "still prints the header when there are no rows" do
      assert {text, meta} = ClickHouse.render_tsv(["a", "b"], [])
      assert text == "a\tb"
      assert meta.total == 0
    end

    test "ignores a column the rows do not carry" do
      {text, _meta} = ClickHouse.render_tsv(["a", "b"], [%{"a" => 1}])

      assert text == "a\tb\n1\t\\N"
    end
  end
end
