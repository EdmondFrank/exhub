defmodule Exhub.MCP.Tools.ComputerUse.OpenApp do
  @moduledoc "MCP Tool: open_app"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers}
  use Anubis.Server.Component, type: :tool

  def name, do: "open_app"

  @impl true
  def description do
    "Open an app by name and bring it to the foreground. Returns the app handle note and whether activation succeeded. whole_screen=true allows whole-screen actions in nanocua."
  end

  schema do
    field(:name, :string, description: "App name, e.g. Safari or Notes", required: true)

    field(:whole_screen, :boolean,
      description: "Allow whole-screen actions for this app in nanocua (requires user allow)",
      default: false
    )
  end

  @impl true
  def execute(params, frame) do
    args = Helpers.compact(%{"name" => params[:name], "whole_screen" => params[:whole_screen]})

    res =
      case Backend.nanocua("open_app", args) do
        {:ok, r} -> ensure_foreground(r, params[:name])
        other -> other
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp ensure_foreground(res, name) do
    case Backend.activate(%{app: name}) do
      {:ok, %{text: text}} ->
        {:ok, %{res | text: join(res.text, "foreground: " <> to_string(text))}}

      {:error, reason} ->
        {:ok,
         %{res | text: join(res.text, "could not bring to foreground: " <> format_reason(reason))}}
    end
  end

  defp join(nil, extra), do: extra
  defp join("", extra), do: extra
  defp join(base, extra), do: to_string(base) <> "\n" <> extra

  defp format_reason(r) when is_binary(r), do: r
  defp format_reason(r), do: inspect(r)
end
