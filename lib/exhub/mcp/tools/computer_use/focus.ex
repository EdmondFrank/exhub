defmodule Exhub.MCP.Tools.ComputerUse.Focus do
  @moduledoc "MCP Tool: focus"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "focus"

  @impl true
  def description do
    "Focus an element via nanocua: resolve selector to a ref, then click it. Verify with get_ui_tree."
  end

  schema do
    field(:selector, :string,
      description: "selector resolved locally against the nanocua tree",
      required: true
    )

    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
  end

  @impl true
  def execute(params, frame) do
    res =
      with {:ok, el} <- Selectors.first(params, params[:selector]) do
        args =
          Helpers.compact(%{
            "app" => params[:app],
            "pid" => params[:pid],
            "ref" => el.ref
          })

        case Backend.nanocua("click", args) do
          {:ok, r} ->
            {:ok, %{r | text: "focused #{Selectors.describe(el)} via click\n" <> (r.text || "")}}

          err ->
            err
        end
      end

    {:reply, Helpers.to_response(res), frame}
  end
end
