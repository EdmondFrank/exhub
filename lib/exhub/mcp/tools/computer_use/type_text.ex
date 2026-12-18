defmodule Exhub.MCP.Tools.ComputerUse.TypeText do
  @moduledoc "MCP Tool: type_text"
  alias Exhub.MCP.ComputerUse.{Backend, Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "type_text"

  @impl true
  def description do
    "Type text via nanocua. Target selector (resolved locally), ref, or the focused element. clear=true selects all (cmd+a) and replaces existing text."
  end

  schema do
    field(:text, :string, description: "Text to type", required: true)
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:ref, :integer, description: "nanocua element ref to focus before typing")
    field(:selector, :string, description: "selector resolved locally against the nanocua tree")
    field(:clear, :boolean, description: "Clear/replace existing content first", default: false)

    field(:whole_screen, :boolean,
      description: "nanocua: allow whole-screen targeting",
      default: false
    )
  end

  @impl true
  def execute(params, frame) do
    res =
      if is_binary(params[:selector]) and params[:selector] != "" do
        with {:ok, el} <- Selectors.first(params, params[:selector]) do
          do_type(Map.put(params, :ref, el.ref), true)
        end
      else
        do_type(params, false)
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp do_type(params, click_first?) do
    if params[:clear] do
      with :ok <- maybe_click(params, click_first?) do
        key_args =
          Helpers.compact(%{
            "app" => params[:app],
            "pid" => params[:pid],
            "keys" => "cmd+a",
            "whole_screen" => params[:whole_screen]
          })

        case Backend.nanocua("press_key", key_args) do
          {:ok, _} -> Backend.nanocua("type_text", type_args(params))
          {:error, _} = err -> err
        end
      end
    else
      Backend.nanocua("type_text", type_args(params))
    end
  end

  defp maybe_click(params, true) do
    case Backend.nanocua(
           "click",
           Helpers.compact(%{
             "app" => params[:app],
             "pid" => params[:pid],
             "ref" => params[:ref],
             "whole_screen" => params[:whole_screen]
           })
         ) do
      {:ok, _} -> :ok
      {:error, _} = err -> err
    end
  end

  defp maybe_click(_params, false), do: :ok

  defp type_args(params) do
    Helpers.compact(%{
      "app" => params[:app],
      "pid" => params[:pid],
      "ref" => params[:ref],
      "text" => params[:text],
      "whole_screen" => params[:whole_screen]
    })
  end
end
