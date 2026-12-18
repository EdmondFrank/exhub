defmodule Exhub.MCP.Tools.ComputerUse.PressKey do
  @moduledoc "MCP Tool: press_key"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers}
  use Anubis.Server.Component, type: :tool

  def name, do: "press_key"

  @impl true
  def description do
    "Press a key combo via nanocua, e.g. cmd+s, shift+tab, enter, escape. \"cmd\" and \"Command\" are equivalent."
  end

  schema do
    field(:keys, :string, description: "Key combination, e.g. cmd+s", required: true)
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")

    field(:whole_screen, :boolean,
      description: "nanocua: allow whole-screen input",
      default: false
    )
  end

  @impl true
  def execute(params, frame) do
    args =
      Helpers.compact(%{
        "keys" => Helpers.keys_to_nanocua(params[:keys]),
        "app" => params[:app],
        "pid" => params[:pid],
        "whole_screen" => params[:whole_screen]
      })

    {:reply, Helpers.to_response(Backend.nanocua("press_key", args)), frame}
  end
end
