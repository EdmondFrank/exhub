defmodule Exhub.SocketHandler do
  @behaviour :cowboy_websocket
  require Logger

  # Cowboy's default inbound frame limit is 1 MB (`MAX_FRAME_SIZE_DEFAULT`),
  # and exceeding it is fatal for the connection: the handler terminates with
  # `{:error, :badsize}` and Cowboy answers close code 1009. One Emacs message
  # can be far larger than that — `blink-search` pushes the whole current
  # buffer base64-encoded (`init_current_buffer`), and tool responses travel as
  # a single `emacs_response` frame — so the limit has to fit a big buffer
  # rather than a chat message. 64 MiB covers a ~48 MB buffer after base64
  # expansion and keeps the per-connection memory bounded.
  @max_frame_size 64 * 1024 * 1024

  # Cowboy's `cowboy_websocket` idle timer defaults to 60s and is configured
  # through the `:idle_timeout` websocket option. The route's
  # `websocket: [timeout: ...]` (Plug.Cowboy style) is passed to `init/2` as
  # `state` and never reaches Cowboy's websocket loop, so an idle /exhub
  # connection would be killed with `:timeout` after 60s. Forward the
  # configured timeout as `idle_timeout` explicitly.
  def init(req, state) do
    ws_opts = %{max_frame_size: @max_frame_size, idle_timeout: idle_timeout(state)}
    {:cowboy_websocket, req, state, ws_opts}
  end

  defp idle_timeout(state) when is_list(state) do
    case state |> Keyword.get(:websocket, []) |> Keyword.get(:timeout) do
      timeout when is_integer(timeout) and timeout > 0 -> timeout
      _ -> Exhub.Router.Config.get_timeout()
    end
  end

  defp idle_timeout(_state), do: Exhub.Router.Config.get_timeout()

  def websocket_init(state) do
    result = Registry.register(Exhub.Registry, "socket_handler", :socket_handler)
    Logger.debug("Subscribing socket handler (#{inspect(result)}")
    schedule_ping(state)
    {:ok, state}
  end

  def websocket_handle({:text, "exhub-pong"}, state) do
    schedule_ping(state)
    {:reply, {:text, "nil"}, state}
  end

  def websocket_handle({:text, "exhub-ping"}, state) do
    {:reply, {:text, "(exhub-pong)"}, state}
  end

  def websocket_handle({:text, "exhub-reload"}, state) do
    Task.start(fn ->
      summary = Exhub.HotReload.reload_and_summarize()
      escaped = String.replace(summary, "\"", "\\\"")
      Exhub.send_message("(message \"[Exhub] #{escaped}\")")
    end)

    {:reply, {:text, "(message \"[Exhub] Hot reload started...\")"}, state}
  end

  def websocket_handle({:text, "exhub-reload-keys"}, state) do
    Task.start(fn ->
      case Exhub.Router.Config.reload_from_scr() do
        :ok ->
          Exhub.send_message(
            "(message \"[Exhub] API keys reloaded from SecretVault successfully.\")"
          )

        {:error, reason} ->
          Exhub.send_message(
            "(message \"[Exhub] Failed to reload API keys: #{inspect(reason)}\")"
          )
      end
    end)

    {:reply, {:text, "(message \"[Exhub] API key reload from SecretVault started...\")"}, state}
  end

  def websocket_handle({:text, message}, state) do
    dispatch_message(message)
    # Check if this is an emacs_response message
    case parse_emacs_response(message) do
      {:ok, request_id, response} ->
        dispatch_emacs_response(request_id, response)
        {:reply, {:text, "nil"}, state}

      :not_response ->
        # Run the response handler off the Cowboy websocket process so a slow
        # handler (e.g. a long LLM translation/chat) can't block pings, incoming
        # frames, or results broadcast via Exhub.send_message. The reply is
        # delivered back through websocket_info when the task finishes.
        caller = self()

        Task.start(fn ->
          response = response_handler().call(message)
          send(caller, {:websocket_response, response})
        end)

        {:ok, state}
    end
  end

  def websocket_info(:ping, state) do
    {:reply, {:text, "(exhub--pong)"}, state}
  end

  def websocket_info({:send_to_emacs, message}, state) do
    {:reply, {:text, message}, state}
  end

  def websocket_info({:websocket_response, response}, state) when is_binary(response) do
    {:reply, {:text, response}, state}
  end

  def websocket_info({:websocket_response, _response}, state) do
    {:reply, {:text, "nil"}, state}
  end

  def terminate(reason, _req, _state) do
    Logger.debug("Terminating websocket handler because of #{inspect(reason)}")
  end

  defp dispatch_message(message) do
    Registry.dispatch(Exhub.Registry, "consumer", fn entries ->
      for {pid, _mode} <- entries do
        send(pid, {:message, message})
      end
    end)
  end

  defp parse_emacs_response(message) do
    case Jason.decode(message) do
      {:ok, ["emacs_response", request_id, response]} ->
        {:ok, request_id, response}

      _ ->
        :not_response
    end
  rescue
    _ -> :not_response
  end

  defp dispatch_emacs_response(request_id, response) do
    Registry.dispatch(Exhub.Registry, "emacs_response_#{request_id}", fn entries ->
      for {pid, _mode} <- entries do
        send(pid, {:emacs_response, request_id, response})
      end
    end)
  end

  @ping_interval 30_000
  defp schedule_ping(_) do
    Process.send_after(self(), :ping, @ping_interval)
  end

  defp response_handler do
    Application.get_env(:exhub, :response_handler, Exhub.DefaultResponseHandler)
  end
end
