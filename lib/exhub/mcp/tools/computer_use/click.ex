defmodule Exhub.MCP.Tools.ComputerUse.Click do
  @moduledoc "MCP Tool: click"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "click"

  @impl true
  def description do
    "Click via nanocua. Target selector (resolved locally), ref (from get_ui_tree), or x,y. count=2 double-clicks. Verify with get_ui_tree or screenshot; coordinate clicks need the app frontmost."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:ref, :integer, description: "nanocua element ref from get_ui_tree")

    field(:selector, :string,
      description:
        "selector resolved locally against the nanocua tree, e.g. button[title=\"Send\"] or 周报-51"
    )

    field(:x, :any, description: "nanocua: x screen point")
    field(:y, :any, description: "nanocua: y screen point")
    field(:button, :string, description: "nanocua: left or right")
    field(:count, :integer, description: "Number of clicks (2 = double click)")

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
            Backend.nanocua("click", click_args(params, %{"ref" => el.ref}))
          end

        params[:ref] != nil ->
          Backend.nanocua("click", click_args(params, %{"ref" => params[:ref]}))

        is_number(params[:x]) and is_number(params[:y]) ->
          Backend.nanocua("click", click_args(params, %{"x" => params[:x], "y" => params[:y]}))

        true ->
          {:error, "provide selector, ref, or x,y"}
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp click_args(params, target) do
    Helpers.compact(
      Map.merge(target, %{
        "app" => params[:app],
        "pid" => params[:pid],
        "button" => params[:button],
        "count" => params[:count],
        "whole_screen" => params[:whole_screen]
      })
    )
  end
end
