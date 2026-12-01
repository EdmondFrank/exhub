defmodule Exhub.MCP.Tools.Desktop.ReadProcessOutput do
  @moduledoc """
  MCP Tool: read_process_output

  Read output from a previously started process.
  """

  alias Anubis.Server.Response
  alias Exhub.MCP.Desktop.Helpers
  alias Exhub.MCP.Desktop.ProcessStore

  use Anubis.Server.Component, type: :tool

  def name, do: "read_process_output"

  @impl true
  def description do
    """
    Read output from a previously started process.

    Returns the output from a process started by execute_command. Use the offset
    parameter to read incrementally (for polling long-running commands).

    The reply is plain text: `key: value` lines (`status`, `exit_code`, `offset`,
    `lines_returned`, `has_more`, …), a blank line, then the output verbatim.

    Each process buffers at most `Exhub.MCP.Desktop.ProcessStore.max_output_bytes/0`
    (1 MB); beyond that the oldest lines are dropped and the reply reports
    `truncated`, `dropped_bytes` and `dropped_lines`. `offset` indexes the
    retained transcript, so offset 0 is not the first line of output once
    truncation has happened.

    Processes are automatically cleaned up after 1 hour of inactivity.
    """
  end

  schema do
    field(:process_id, {:required, :string},
      description: "The process ID returned by execute_command"
    )

    field(:offset, :integer,
      description: "Line offset to start reading from (default 0)",
      default: 0
    )

    field(:length, :integer,
      description: "Maximum number of lines to return (default 1000)",
      default: 1000
    )
  end

  @impl true
  def execute(params, frame) do
    process_id = Map.get(params, :process_id)
    offset = Map.get(params, :offset, 0)
    length = Map.get(params, :length, 1000)

    case ProcessStore.get_output(process_id, offset) do
      {:ok, result} ->
        # Touch the process to reset its TTL
        ProcessStore.touch(process_id)

        # Slice to requested length - handle empty output correctly
        lines = if result.output == "", do: [], else: String.split(result.output, "\n")
        sliced_lines = Enum.take(lines, length)
        sliced = Enum.join(sliced_lines, "\n")
        lines_returned = length(sliced_lines)

        # `result.output` is already offset-sliced by ProcessStore, so `lines`
        # holds only the remaining lines: has_more is simply "more lines remain
        # than we returned". (Adding `offset` here — as this used to — double
        # counted it and under-reported has_more for any offset > 0.)
        has_more =
          length(lines) > lines_returned or
            (result.status == :running and lines_returned == length)

        resp =
          Response.tool()
          |> Helpers.text_response(
            [
              {"status", to_string(result.status)},
              {"exit_code", result.exit_code},
              {"offset", offset},
              {"lines_returned", lines_returned},
              {"total_lines", result.total_lines},
              {"has_more", has_more},
              {"truncated", result.truncated},
              {"dropped_bytes", positive(result.dropped_bytes)},
              {"dropped_lines", positive(result.dropped_lines)}
            ],
            sliced
          )

        {:reply, resp, frame}

      {:error, :not_found} ->
        resp =
          Response.tool()
          |> Response.error(
            "Process not found: #{process_id}. Process may have expired (1 hour TTL)."
          )

        {:reply, resp, frame}
    end
  end

  # Zero means "nothing was dropped", which is the normal case: leaving the line
  # out keeps the header to what the caller has to act on.
  defp positive(nil), do: nil
  defp positive(0), do: nil
  defp positive(count), do: count
end
