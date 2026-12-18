defmodule Exhub.MCP.Tools.ComputerUse.Wait do
  @moduledoc "MCP Tool: wait"
  alias Exhub.MCP.ComputerUse.{Helpers, Selectors}
  use Anubis.Server.Component, type: :tool

  def name, do: "wait"

  @impl true
  def description do
    "Wait for a selector to appear (polls the nanocua tree, timeout default 10000 ms) or sleep milliseconds."
  end

  schema do
    field(:app, :string, description: "Application name")
    field(:pid, :integer, description: "Process ID (alternative to app)")
    field(:selector, :string, description: "selector to poll for in the nanocua tree")

    field(:timeout, :integer,
      description: "max wait time in ms for selector polling (default 10000)"
    )

    field(:milliseconds, :integer, description: "Sleep duration in ms")
  end

  @impl true
  def execute(params, frame) do
    res =
      cond do
        not is_nil(params[:selector]) and not is_nil(params[:milliseconds]) ->
          {:error, "provide selector or milliseconds, not both"}

        is_binary(params[:selector]) and params[:selector] != "" ->
          timeout =
            if is_integer(params[:timeout]) and params[:timeout] > 0,
              do: params[:timeout],
              else: 10_000

          wait_selector(params, params[:selector], System.monotonic_time(:millisecond) + timeout)

        is_integer(params[:milliseconds]) and params[:milliseconds] > 0 ->
          Process.sleep(params[:milliseconds])
          Helpers.ok_text("slept #{params[:milliseconds]}ms")

        true ->
          {:error, "provide selector or milliseconds"}
      end

    {:reply, Helpers.to_response(res), frame}
  end

  defp wait_selector(params, selector, deadline) do
    case Selectors.first(params, selector) do
      {:ok, el} ->
        Helpers.ok_text("found #{Selectors.describe(el)}")

      {:error, msg} ->
        cond do
          not String.starts_with?(msg, "selector matched no element") ->
            {:error, msg}

          System.monotonic_time(:millisecond) >= deadline ->
            {:error, "timeout waiting for selector: #{selector}"}

          true ->
            Process.sleep(400)
            wait_selector(params, selector, deadline)
        end
    end
  end
end
