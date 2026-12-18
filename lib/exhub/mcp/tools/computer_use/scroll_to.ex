defmodule Exhub.MCP.Tools.ComputerUse.ScrollTo do
  @moduledoc "MCP Tool: scroll_to"
  alias Exhub.MCP.ComputerUse.{Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "scroll_to"

  @impl true
  def description do
    "Check whether selector is visible in the current nanocua tree (on-screen only). Errors if not found; use scroll to bring off-screen items into view."
  end

  schema do
    field(:selector, :string,
      description: "selector resolved locally against the nanocua tree (required)",
      required: true
    )

    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
  end

  @impl true
  def execute(params, frame) do
    res =
      with {:ok, el} <- Selectors.first(params, params[:selector]) do
        Helpers.ok_text("element is visible in the current tree: #{Selectors.describe(el)}")
      end

    {:reply, Helpers.to_response(res), frame}
  end
end
