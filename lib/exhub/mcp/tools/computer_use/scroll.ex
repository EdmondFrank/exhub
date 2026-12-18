defmodule Exhub.MCP.Tools.ComputerUse.Scroll do
  @moduledoc "MCP Tool: scroll"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "scroll"

  @impl true
  def description do
    "Scroll via nanocua. Target selector + direction (up/down/left/right) + amount (lines), or ref, or x,y with dx/dy (positive = down/right). dy is coarse: start at ±10–30."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:ref, :integer, description: "nanocua: element ref to scroll over (alternative to x,y)")

    field(:x, :any,
      description:
        "nanocua: screen point x to scroll over (required unless ref or selector is given)"
    )

    field(:y, :any,
      description:
        "nanocua: screen point y to scroll over (required unless ref or selector is given)"
    )

    field(:dx, :integer,
      description: "nanocua: horizontal scroll in lines (positive scrolls right); prefer ±10–30"
    )

    field(:dy, :integer,
      description:
        "nanocua: vertical scroll in lines (positive scrolls down); coarse — prefer ±10–30, ±100 jumps screens"
    )

    field(:selector, :string,
      description:
        "selector resolved locally against the nanocua tree; requires direction (up/down/left/right) + amount (lines)"
    )

    field(:direction, :string, description: "up, down, left, right (with selector only)")
    field(:amount, :integer, description: "scroll amount in lines (with selector only)")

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
          scroll_selector(params)

        is_nil(params[:ref]) and (is_nil(params[:x]) or is_nil(params[:y])) ->
          {:error, "scroll needs selector + direction + amount, or ref, or x,y (screen points)"}

        true ->
          args =
            Helpers.compact(%{
              "app" => params[:app],
              "pid" => params[:pid],
              "ref" => params[:ref],
              "x" => params[:x],
              "y" => params[:y],
              "dx" => params[:dx],
              "dy" => params[:dy],
              "whole_screen" => params[:whole_screen]
            })

          Backend.nanocua("scroll", args)
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp scroll_selector(params) do
    cond do
      params[:direction] not in ["up", "down", "left", "right"] ->
        {:error, "selector scroll requires direction (up/down/left/right) and amount (lines)"}

      not is_integer(params[:amount]) or params[:amount] <= 0 ->
        {:error, "selector scroll requires a positive integer amount (lines)"}

      true ->
        with {:ok, el} <- Selectors.first(params, params[:selector]) do
          {dx, dy} = scroll_deltas(params[:direction], params[:amount])

          args =
            Helpers.compact(%{
              "app" => params[:app],
              "pid" => params[:pid],
              "ref" => el.ref,
              "dx" => dx,
              "dy" => dy,
              "whole_screen" => params[:whole_screen]
            })

          Backend.nanocua("scroll", args)
        end
    end
  end

  defp scroll_deltas("up", amount), do: {0, -amount}
  defp scroll_deltas("down", amount), do: {0, amount}
  defp scroll_deltas("left", amount), do: {-amount, 0}
  defp scroll_deltas("right", amount), do: {amount, 0}
end
