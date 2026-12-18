defmodule Exhub.MCP.Tools.ComputerUse.ListApps do
  @moduledoc "MCP Tool: list_apps"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers}
  use Anubis.Server.Component, type: :tool

  def name, do: "list_apps"

  @impl true
  def description do
    "List running macOS apps with windows (name, bundle id, pid, frontmost)."
  end

  schema do
  end

  @impl true
  def execute(_params, frame) do
    {:reply, Helpers.to_response(Backend.nanocua("list_apps", %{})), frame}
  end
end
