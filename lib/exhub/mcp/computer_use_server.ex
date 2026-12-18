defmodule Exhub.MCP.ComputerUseServer do
  @moduledoc """
  Unified macOS computer-use MCP server (route `/computer-use/mcp`).

  Single tool surface over nanocua: background AX tree with integer refs, JPEG
  screenshots with pixel→point mapping, local selector resolution over the
  tree, local macOS Vision OCR, and nanocua policy gates. The raw `nanocua` and
  `mac-use` servers are no longer registered in the MCP Hub; axcli/mac-use has
  been retired.
  """

  use Anubis.Server,
    name: "exhub-computer-use-server",
    version: "1.0.0",
    capabilities: [:tools]

  component(Exhub.MCP.Tools.ComputerUse.ListApps)
  component(Exhub.MCP.Tools.ComputerUse.GetUiTree)
  component(Exhub.MCP.Tools.ComputerUse.Screenshot)
  component(Exhub.MCP.Tools.ComputerUse.Click)
  component(Exhub.MCP.Tools.ComputerUse.TypeText)
  component(Exhub.MCP.Tools.ComputerUse.PressKey)
  component(Exhub.MCP.Tools.ComputerUse.Scroll)
  component(Exhub.MCP.Tools.ComputerUse.MoveMouse)
  component(Exhub.MCP.Tools.ComputerUse.SetValue)
  component(Exhub.MCP.Tools.ComputerUse.OpenApp)
  component(Exhub.MCP.Tools.ComputerUse.Focus)
  component(Exhub.MCP.Tools.ComputerUse.ScrollTo)
  component(Exhub.MCP.Tools.ComputerUse.GetAttribute)
  component(Exhub.MCP.Tools.ComputerUse.Wait)
  component(Exhub.MCP.Tools.ComputerUse.Activate)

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
