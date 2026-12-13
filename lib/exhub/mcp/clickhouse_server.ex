defmodule Exhub.MCP.ClickHouseServer do
  @moduledoc """
  MCP Server for running ClickHouse SQL through a Chrome tab's ClickVisual
  session.

  Exposes the `clickhouse` tool, which talks to the `chrome` upstream MCP server
  (Browser MCP extension) to run `fetch` calls inside the attached tab — the
  session cookie stays in the browser — and returns compact TSV instead of a
  screenshot or a scraped table.

  The server uses HTTP transport and can be accessed at the /clickhouse/mcp
  endpoint.
  """

  use Anubis.Server,
    name: "exhub-clickhouse-server",
    version: "1.0.0",
    capabilities: [:tools]

  component(Exhub.MCP.Tools.ClickHouse)

  @impl true
  def init(client_info, frame) do
    _ = client_info
    {:ok, frame}
  end

  @impl true
  def handle_request(request, frame) do
    Exhub.MCP.ServerHelpers.handle_request_with_filtered_tools(__MODULE__, request, frame)
  end
end
