defmodule Exhub.MCP.Tools.ComputerUse.GetAttribute do
  @moduledoc "MCP Tool: get_attribute"
  alias Exhub.MCP.ComputerUse.{Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "get_attribute"

  @impl true
  def description do
    "Read an attribute of the first element matching selector from the nanocua tree: role, title, desc, value, text, ref, frame, position, x, y, width, height, disabled, focused, selected."
  end

  schema do
    field(:selector, :string,
      description: "selector resolved locally against the nanocua tree",
      required: true
    )

    field(:attribute, :string, description: "Attribute name", required: true)
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
  end

  @impl true
  def execute(params, frame) do
    res =
      with {:ok, el} <- Selectors.first(params, params[:selector]) do
        case Selectors.attribute(el, params[:attribute]) do
          nil ->
            {:error,
             "attribute #{params[:attribute]} not available on #{Selectors.describe(el)}; " <>
               "supported: role, title, desc, value, text, ref, frame, position, x, y, width, height, disabled, focused, selected"}

          value ->
            Helpers.ok_text("#{params[:attribute]}=#{value}")
        end
      end

    {:reply, Helpers.to_response(res), frame}
  end
end
