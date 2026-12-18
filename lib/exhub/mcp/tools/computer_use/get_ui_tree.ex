defmodule Exhub.MCP.Tools.ComputerUse.GetUiTree do
  @moduledoc "MCP Tool: get_ui_tree"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "get_ui_tree"

  @impl true
  def description do
    "Read the app's accessibility tree via nanocua: one line per element with refs [12] (valid until the next get_ui_tree). selector filters returned lines locally. Slice large trees in Lua instead of returning them whole."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:max_nodes, :integer, description: "nanocua: max AX nodes to read")
    field(:selector, :string, description: "filter returned lines locally with a selector")
  end

  @impl true
  def execute(params, frame) do
    args =
      Helpers.compact(%{
        "app" => params[:app],
        "pid" => params[:pid],
        "max_nodes" => params[:max_nodes]
      })

    res =
      case Backend.nanocua("get_ui_tree", args) do
        {:ok, r} ->
          if is_binary(params[:selector]) and params[:selector] != "" do
            matches = Selectors.find(r.text || "", params[:selector])

            text =
              if matches == [] do
                "no elements match selector: #{params[:selector]}"
              else
                Enum.map_join(matches, "\n", & &1.raw)
              end

            {:ok, %{r | text: text}}
          else
            {:ok, r}
          end

        err ->
          err
      end

    {:reply, Helpers.to_response(res), frame}
  end
end
