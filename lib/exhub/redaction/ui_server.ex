defmodule Exhub.Redaction.UiServer do
  @moduledoc """
  Loopback-only HTTP listener for the redaction preview page.

  A supervisor rather than a bare `Plug.Cowboy` child so the whole surface can
  be switched off with `:exhub, Exhub.Redaction, ui_enabled: false` without
  leaving a half-configured listener behind.

  The listener is bound to `127.0.0.1` on purpose: the page echoes back whatever
  is pasted into it, and the effective config, so it must never be reachable
  from the network.
  """

  use Supervisor

  require Logger

  @default_port 9070

  @doc false
  def start_link(opts \\ []) do
    Supervisor.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  @impl true
  def init(_opts) do
    config = Exhub.Redaction.config()

    children =
      if Keyword.get(config, :ui_enabled, true) do
        port = Keyword.get(config, :ui_port, @default_port)
        Logger.info("[Redaction] preview UI on http://127.0.0.1:#{port}/")

        [
          Plug.Cowboy.child_spec(
            scheme: :http,
            plug: Exhub.Redaction.UiPlug,
            ref: Exhub.Redaction.UiServer.HTTP,
            options: [port: port, ip: {127, 0, 0, 1}]
          )
        ]
      else
        []
      end

    Supervisor.init(children, strategy: :one_for_one)
  end
end
