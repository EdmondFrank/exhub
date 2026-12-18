defmodule Exhub.MCP.Tools.ComputerUse.Activate do
  @moduledoc "MCP Tool: activate"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers}
  use Anubis.Server.Component, type: :tool

  def name, do: "activate"

  @impl true
  def description do
    "Bring an app to the foreground via open -a (or open -b with the bundle id). Use before coordinate clicks; open_app also activates."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
  end

  @impl true
  def execute(params, frame) do
    {:reply, Helpers.to_response(Backend.activate(params)), frame}
  end
end
