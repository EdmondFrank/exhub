defmodule Exhub.ChromeTab do
  @moduledoc """
  Shared plumbing for driving the user's own Chrome through the `chrome`
  upstream MCP server (Browser MCP extension).

  `Exhub.MCP.Tools.WebTerm` and `Exhub.MCP.Tools.ClickHouse` both need the same
  three primitives, and the same workarounds around the `browser` tool's
  command DSL:

    * run a DSL command and collect its text blocks;
    * run JavaScript in the attached tab and decode the JSON it returns;
    * find and select a tab by id or by a title substring.

  ## Why the JS is base64-wrapped

  The DSL is newline-separated and delimits text with double quotes, so a
  multi-line payload is read as several commands and any `"` inside it ends the
  string early. `eval_js/1` therefore base64-encodes the whole script and sends
  `eval --max all "eval(atob('…'))"`: one command, one line, no quoting rules.
  `--max all` also lifts the DSL's 10 000-character reply cap, which a read of a
  large screen or table would otherwise hit.
  """

  alias Exhub.MCP.Hub.ClientManager

  @chrome_server "chrome"
  @chrome_tool "browser"

  @type blocks :: {:ok, [map()]} | {:error, String.t()}

  @doc """
  Runs one or more `browser` DSL command lines and returns the raw blocks.

  Multiple lines are separated by `\\n`; the extension stops at the first
  error, so a batch call reports the failure instead of silently skipping it.
  """
  @spec command(String.t()) :: blocks()
  def command(command) when is_binary(command) do
    case ClientManager.call_tool(@chrome_server, @chrome_tool, %{"commands" => command}) do
      {:ok, %{"content" => blocks}} when is_list(blocks) ->
        {:ok, blocks}

      {:ok, %{content: blocks}} when is_list(blocks) ->
        {:ok, blocks}

      {:ok, other} when is_list(other) ->
        {:ok, other}

      {:ok, other} ->
        {:error, "unexpected chrome reply: #{inspect(other, limit: 20)}"}

      {:error, :server_not_found} ->
        {:error, "chrome upstream server is not configured/enabled"}

      {:error, :server_not_running} ->
        {:error, "chrome upstream server is not running (extension paired?)"}

      {:error, reason} ->
        {:error, "chrome upstream error: #{inspect(reason)}"}
    end
  end

  @doc """
  Like `command/1`, but joins the text blocks into one string.
  """
  @spec text(String.t()) :: {:ok, String.t()} | {:error, String.t()}
  def text(command) do
    case command(command) do
      {:ok, blocks} ->
        text =
          blocks
          |> Enum.map(&block_text/1)
          |> Enum.reject(&is_nil/1)
          |> Enum.join("\n")

        if text == "", do: {:ok, "(no text reply)"}, else: {:ok, text}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Runs JavaScript in the attached tab and decodes the JSON object it returns.

  The script may be an async IIFE that awaits `fetch`: the extension resolves
  the promise before printing the result, which is what lets a tool do a whole
  request/response round trip in one call.
  """
  @spec eval_js(String.t()) :: {:ok, map()} | {:error, String.t()}
  def eval_js(js) when is_binary(js) do
    command = "eval --max all \"eval(atob('" <> Base.encode64(js) <> "'))\""

    with {:ok, reply} <- text(command) do
      decode_payload(reply)
    end
  end

  @doc """
  Decodes the chrome `eval` reply.

  The DSL echoes the command and prints `JSON.stringify(result)` on the last
  line, so the payload is double-encoded: JSON string, then the actual object.
  """
  @spec decode_payload(String.t() | nil) :: {:ok, map()} | {:error, String.t()}
  def decode_payload(reply) when is_binary(reply) do
    line =
      reply
      |> String.split("\n")
      |> Enum.reject(&(String.trim(&1) == ""))
      |> List.last()

    cond do
      is_nil(line) ->
        {:error, "empty eval reply"}

      String.starts_with?(String.trim(line), "…") and String.contains?(line, "cut at ") ->
        {:error,
         "eval reply was truncated by the browser extension: " <> String.slice(line, 0, 120)}

      true ->
        decode_json_line(line)
    end
  end

  def decode_payload(_), do: {:error, "empty eval reply"}

  defp decode_json_line(line) do
    case Jason.decode(line) do
      {:ok, inner} when is_binary(inner) ->
        case Jason.decode(inner) do
          {:ok, map} when is_map(map) -> {:ok, map}
          _ -> {:error, "eval payload is not a JSON object: " <> String.slice(inner, 0, 120)}
        end

      {:ok, map} when is_map(map) ->
        {:ok, map}

      _ ->
        {:error, "eval reply is not JSON: " <> String.slice(line, 0, 120)}
    end
  end

  @doc """
  Extracts the value returned by an `eval` command.

  The DSL echoes the command first and prints the JSON-encoded result on the
  following line, so the echoed JS must never be inspected.
  """
  @spec eval_result(String.t() | nil) :: String.t()
  def eval_result(reply) when is_binary(reply) do
    reply
    |> String.split("\n")
    |> Enum.reject(&(String.trim(&1) == ""))
    |> List.last()
    |> Kernel.||("")
    |> String.trim()
    |> String.trim("\"")
  end

  def eval_result(_), do: ""

  @doc """
  Finds a tab id in a `tab list` reply by id or title substring.
  """
  @spec find_tab(String.t(), String.t() | nil) :: String.t() | nil
  def find_tab(listing, needle) do
    needle = String.trim(needle || "")

    listing
    |> String.split("\n")
    |> Enum.find_value(fn line ->
      if needle != "" and String.contains?(line, needle) do
        case Regex.run(~r/^\s*\*?\s*(\d{5,})\b/, line) do
          [_, id] -> id
          _ -> nil
        end
      end
    end)
  end

  @doc """
  Selects the tab with the given id.
  """
  @spec select_tab(String.t()) :: {:ok, String.t()} | {:error, String.t()}
  def select_tab(id) when is_binary(id), do: text("tab select " <> id)

  @doc """
  Takes a screenshot of the attached tab and writes the JPEG to `path`.
  """
  @spec screenshot(String.t()) :: {:ok, String.t()} | {:error, String.t()}
  def screenshot(path) when is_binary(path) do
    with {:ok, blocks} <- command("screenshot"),
         {:ok, data} <- image_data(blocks),
         {:ok, jpeg} <- Base.decode64(data) do
      File.write!(path, jpeg)
      {:ok, path}
    end
  end

  defp image_data(blocks) do
    case Enum.find_value(blocks, &block_image/1) do
      nil -> {:error, "chrome upstream returned no image data for `screenshot`"}
      data -> {:ok, data}
    end
  end

  defp block_image(%{"data" => data}) when is_binary(data), do: data
  defp block_image(%{data: data}) when is_binary(data), do: data
  defp block_image(_), do: nil

  defp block_text(%{"type" => "text", "text" => t}), do: t
  defp block_text(%{type: "text", text: t}), do: t
  defp block_text(%{"text" => t}) when is_binary(t), do: t
  defp block_text(_), do: nil
end
