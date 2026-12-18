defmodule Exhub.MCP.Tools.ComputerUse.SetValue do
  @moduledoc "MCP Tool: set_value"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers}
  use Anubis.Server.Component, type: :tool

  def name, do: "set_value"

  @impl true
  def description do
    "Set an element's value via accessibility (e.g. a text field's text), exact and without typing. Requires a ref from get_ui_tree."
  end

  schema do
    field(:ref, :integer, description: "nanocua element ref", required: true)
    field(:value, :string, description: "Value to set", required: true)
  end

  @impl true
  def execute(params, frame) do
    res = Backend.nanocua("set_value", %{"ref" => params[:ref], "value" => params[:value]})
    {:reply, Helpers.to_response(res), frame}
  end
end
