defmodule Exhub.SocketHandlerTest do
  @moduledoc """
  Unit tests for `Exhub.SocketHandler` websocket callbacks.

  Exercises the module functions directly without booting the ExHub
  application (`mix test --no-start`), so the Registry the handler
  dispatches into is started manually.

  The core regression covered here: a slow response handler (e.g. a long
  LLM translation/chat call) must not block the Cowboy websocket handler
  process — pings, incoming frames, and results broadcast via
  `Exhub.send_message` all share that process's mailbox.
  """

  use ExUnit.Case, async: false

  defmodule NilHandler do
    @moduledoc false
    def call(_message), do: :ok
  end

  defmodule SlowHandler do
    @moduledoc false
    def call(message) do
      Process.sleep(200)
      "handled:#{message}"
    end
  end

  setup do
    start_supervised!({Registry, keys: :unique, name: Exhub.Registry})
    Application.put_env(:exhub, :response_handler, NilHandler)
    on_exit(fn -> Application.delete_env(:exhub, :response_handler) end)
    :ok
  end

  test "init raises Cowboy's inbound frame limit above its 1 MB default" do
    # The regression: a single Emacs frame (e.g. blink-search's base64 current
    # buffer) can exceed Cowboy's 1 MB default, which kills the whole
    # connection with `{:error, :badsize}`.
    assert {:cowboy_websocket, :req, :state, opts} =
             Exhub.SocketHandler.init(:req, :state)

    assert opts.max_frame_size > 1_000_000
  end

  test "init honors the route websocket timeout as Cowboy's idle_timeout" do
    # Cowboy's websocket idle timer defaults to 60s unless `:idle_timeout` is
    # passed in the websocket opts; the route's `websocket: [timeout: ...]`
    # arrives as `state` and must be forwarded or idle connections die early.
    state = [websocket: [timeout: 300_000, recv_timeout: 300_000], longpoll: false]

    assert {:cowboy_websocket, :req, ^state, opts} = Exhub.SocketHandler.init(:req, state)
    assert opts.idle_timeout == 300_000

    assert {:cowboy_websocket, :req, :state, opts} = Exhub.SocketHandler.init(:req, :state)
    assert opts.idle_timeout == Exhub.Router.Config.get_timeout()
    assert opts.idle_timeout > 60_000
  end

  test "websocket_handle does not block on a slow response handler" do
    Application.put_env(:exhub, :response_handler, SlowHandler)

    parent = self()

    spawn(fn ->
      # self() here is the simulated Cowboy websocket handler process.
      started = System.monotonic_time(:millisecond)
      result = Exhub.SocketHandler.websocket_handle({:text, "translate big text"}, %{})
      elapsed = System.monotonic_time(:millisecond) - started
      send(parent, {:handle_result, result, elapsed})

      # The slow handler finishes later and sends its reply back here.
      receive do
        {:websocket_response, response} -> send(parent, {:got_response, response})
      after
        2_000 -> send(parent, {:got_response, :timeout})
      end
    end)

    # Handle must return long before the 200ms handler completes.
    assert_receive {:handle_result, {:ok, %{}}, elapsed}, 500
    assert elapsed < 150

    # The reply is still delivered asynchronously, matching the old
    # synchronous semantics (binary response -> same text frame).
    assert_receive {:got_response, "handled:translate big text"}, 2_000

    # The same frame is produced by the websocket_info clause that Cowboy
    # invokes to flush the pending reply.
    state = %{}

    assert {:reply, {:text, "handled:translate big text"}, ^state} =
             Exhub.SocketHandler.websocket_info(
               {:websocket_response, "handled:translate big text"},
               state
             )
  end

  test "non-binary handler results are replied as nil like before" do
    state = %{}

    # Union handler returns :ok, matching every built-in response handler.
    assert {:reply, {:text, "nil"}, ^state} =
             Exhub.SocketHandler.websocket_info({:websocket_response, :ok}, state)

    assert {:reply, {:text, "nil"}, ^state} =
             Exhub.SocketHandler.websocket_info({:websocket_response, nil}, state)
  end

  test "emacs_response messages are still handled synchronously" do
    # Fast dispatch path: reply immediately, no task spawned.
    assert {:reply, {:text, "nil"}, %{}} =
             Exhub.SocketHandler.websocket_handle(
               {:text, ~s(["emacs_response", "42", "output"])},
               %{}
             )
  end

  test "a new socket handler takes the registration over from a stale one" do
    parent = self()

    # A previous connection still owns the key: the server pushes go there, so
    # a second connection that fails to register never receives them.
    stale =
      spawn(fn ->
        {:ok, _} = Registry.register(Exhub.Registry, "socket_handler", :socket_handler)
        send(parent, :stale_registered)

        receive do
          :exhub_superseded ->
            send(parent, :stale_superseded)
            Registry.unregister(Exhub.Registry, "socket_handler")
        end
      end)

    assert_receive :stale_registered

    handler =
      spawn(fn ->
        Exhub.SocketHandler.websocket_init([])
        send(parent, :handler_initialized)

        receive do
          :exhub_register_socket_handler ->
            result = Exhub.SocketHandler.websocket_info(:exhub_register_socket_handler, [])

            send(
              parent,
              {:retry_result, result, Registry.lookup(Exhub.Registry, "socket_handler")}
            )
        end
      end)

    assert_receive :handler_initialized
    assert_receive :stale_superseded

    # The retry timer registers the newcomer once the stale handler let go.
    assert_receive {:retry_result, {[], []}, entries}, 1_000
    assert Enum.any?(entries, fn {pid, _} -> pid == handler end)
    refute Process.alive?(stale)
  end

  test "a superseded socket handler stops" do
    state = [foo: :bar]
    assert {:stop, ^state} = Exhub.SocketHandler.websocket_info(:exhub_superseded, state)
  end
end
