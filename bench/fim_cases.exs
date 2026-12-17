defmodule Exhub.Fim.BenchCases do
  @moduledoc """
  Cursor contexts with expected completions for `bench/fim_bench.exs`.

  Each case is a map:

    * `:id` — stable case name
    * `:language_comment` — the `language-and-tab` text the Emacs side sends
    * `:before` — buffer text before the cursor (the cursor sits at its end)
    * `:after` — buffer text after the cursor
    * `:expect` — regexes of which at least one must match the completion
    * `:kind` — `:block` (cursor in a fresh indented line) or `:inline`
  """

  def cases do
    [
      %{
        id: "elixir-add-body",
        kind: :block,
        language_comment: elixir(),
        before: "defmodule Demo do\n  def add(a, b) do\n    ",
        after: "\n  end\nend\n",
        expect: [~r/a\s*\+\s*b/]
      },
      %{
        id: "python-fib-body",
        kind: :block,
        language_comment: python(),
        before: "def fibonacci(n):\n    \"\"\"Return the nth Fibonacci number.\"\"\"\n    ",
        after: "\n\nfib(5)\n",
        expect: [~r/(n\s*[<]=?\s*[012]|return\s+fibonacci|for\s+_?\s*in\s+range)/]
      },
      %{
        id: "elixir-case-clause",
        kind: :block,
        language_comment: elixir(),
        before:
          "defmodule Demo do\n  def handle(msg, state) do\n    case msg do\n      :ping ->\n        ",
        after: "\n      _ -> {:noreply, state}\n    end\n  end\nend\n",
        expect: [~r/(:pong|:reply|send\(|:ok|IO\.puts|state)/]
      },
      %{
        id: "js-greet-return",
        kind: :block,
        language_comment: "# language: javascript\n# indentation: use 2 spaces for a tab",
        before: "function greet(name) {\n  ",
        after: "\n}\n",
        expect: [~r/return/i]
      },
      %{
        id: "go-add-return",
        kind: :block,
        language_comment: "# language: go\n# indentation: use \\t for a tab",
        before: "func add(a int, b int) int {\n\t",
        after: "\n}\n",
        expect: [~r/return\s+a\s*\+\s*b/]
      },
      %{
        id: "elixir-map-update",
        kind: :block,
        language_comment: elixir(),
        before: "defmodule Demo do\n  def bump(acc) do\n    ",
        after: "\n  end\nend\n",
        expect: [~r/(Map\.update|%\{\s*acc\s*\|)/]
      },
      %{
        id: "elixir-pipe-continue",
        kind: :block,
        language_comment: elixir(),
        before: "defmodule Demo do\n  def names(users) do\n    users\n    |> ",
        after: "\n  end\nend\n",
        expect: [~r/Enum\.(map|filter|sort)/]
      },
      %{
        id: "python-return-expr",
        kind: :inline,
        language_comment: python(),
        before: "def squares(nums):\n    return ",
        after: "\n",
        expect: [~r/\[.*for.*in.*\]/]
      },
      %{
        id: "shell-if-body",
        kind: :block,
        language_comment: "# language: shell-script\n# indentation: use 2 spaces for a tab",
        before: "if [ -f \"$file\" ]; then\n  ",
        after: "\nfi\n",
        expect: [~r/(echo|cat|printf|source|\.)/]
      },
      %{
        id: "typescript-sum-body",
        kind: :block,
        language_comment: "# language: typescript\n# indentation: use 2 spaces for a tab",
        before: "function sum(items: number[]): number {\n  ",
        after: "\n}\n",
        expect: [~r/(reduce|return|for\s*\()/]
      },
      %{
        id: "elixir-midline-string",
        kind: :inline,
        language_comment: elixir(),
        before: "defmodule Demo do\n  def greet(name) do\n    IO.puts(\"Hello, ",
        after: "\")\n  end\nend\n",
        expect: [~r/(name|#\{|")/]
      },
      %{
        id: "c-square-body",
        kind: :block,
        language_comment: "# language: c\n# indentation: use 4 spaces for a tab",
        before: "int square(int x) {\n    ",
        after: "\n}\n",
        expect: [~r/return\s+x\s*\*\s*x/]
      },
      %{
        id: "elixir-map-field",
        kind: :block,
        language_comment: elixir(),
        before: "defmodule Demo do\n  defp config do\n    %{\n      ",
        after: "\n    }\n  end\nend\n",
        expect: [~r/\w+:\s*\S/]
      },
      %{
        id: "python-dict-update",
        kind: :inline,
        language_comment: python(),
        before: "def make_user(name):\n    return {\"name\": name, ",
        after: "}\n",
        expect: [~r/["']\w+["']\s*:/]
      }
    ]
  end

  def elixir do
    "# language: elixir\n# indentation: use 2 spaces for a tab"
  end

  def python do
    "# language: python\n# indentation: use 4 spaces for a tab"
  end
end
