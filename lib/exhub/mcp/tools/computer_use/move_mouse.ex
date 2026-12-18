defmodule Exhub.MCP.Tools.ComputerUse.MoveMouse do
  @moduledoc "MCP Tool: move_mouse"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "move_mouse"

  @impl true
  def description do
    "Move/hover the mouse via nanocua. Target selector (element center) or x,y. The user's pointer stays put unless whole_screen."
  end

  schema do
    field(:x, :any, description: "nanocua: x screen point")
    field(:y, :any, description: "nanocua: y screen point")
    field(:selector, :string, description: "selector resolved locally against the nanocua tree")
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")

    field(:whole_screen, :boolean,
      description: "nanocua: allow whole-screen coordinates",
      default: false
    )
  end

  @impl true
  def execute(params, frame) do
    res =
      cond do
        is_binary(params[:selector]) and params[:selector] != "" ->
          with {:ok, el} <- Selectors.first(params, params[:selector]) do
            case Selectors.center(el) do
              nil ->
                {:error, "matched element has no frame: #{Selectors.describe(el)}"}

              {x, y} ->
                Backend.nanocua("move_mouse", move_args(params, x, y))
            end
          end

        is_number(params[:x]) and is_number(params[:y]) ->
          Backend.nanocua("move_mouse", move_args(params, params[:x], params[:y]))

        true ->
          {:error, "provide x,y or selector"}
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp move_args(params, x, y) do
    Helpers.compact(%{
      "x" => x,
      "y" => y,
      "app" => params[:app],
      "pid" => params[:pid],
      "whole_screen" => params[:whole_screen]
    })
  end
end
