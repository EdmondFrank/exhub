defmodule Exhub.ApplicationEmbeddedTest do
  # Starts a real supervisor, so it must not run concurrently with anything that
  # registers `Exhub.Registry` or binds the hub's sockets.
  use ExUnit.Case, async: false

  setup do
    previous = Application.fetch_env(:exhub, :embedded)
    Application.put_env(:exhub, :embedded, true)
    on_exit(fn -> restore(previous) end)
    :ok
  end

  test "embedded profile keeps the libraries and drops the public listener" do
    assert {:ok, sup} = Exhub.Application.start(:normal, [])
    stop_on_exit(sup)

    ids = child_ids(sup)

    assert Exhub.Registry in ids
    assert Anubis.Finch in ids
    assert Exhub.Llm.LlmConfigServer in ids

    # Nothing that binds :9069 and nothing that reaches outside the host app.
    refute Enum.any?(ids, &match?({:ranch_listener_sup, _}, &1))
    refute Sagents.Supervisor in ids
    refute Exhub.MCP.Hub.ClientManager in ids
    refute Exhub.BlinkSearch.Server in ids
    refute Exhub.Toonflow.Progress.Registry in ids
    # A second writer on the desktop app's NDJSON would corrupt it.
    refute Exhub.TokenUsage.TokenUsageStore in ids
  end

  test "EXHUB_EMBEDDED enables the profile without app config" do
    Application.delete_env(:exhub, :embedded)
    previous = System.get_env("EXHUB_EMBEDDED")
    System.put_env("EXHUB_EMBEDDED", "1")

    on_exit(fn ->
      restore_env(previous)
      Application.put_env(:exhub, :embedded, true)
    end)

    assert {:ok, sup} = Exhub.Application.start(:normal, [])
    stop_on_exit(sup)

    ids = child_ids(sup)
    assert Exhub.Llm.LlmConfigServer in ids
    refute Enum.any?(ids, &match?({:ranch_listener_sup, _}, &1))
  end

  # The supervisor is linked to the test process, so by the time `on_exit` runs
  # it may already be gone — `Supervisor.stop/1` would then raise `noproc`.
  defp stop_on_exit(sup) do
    on_exit(fn ->
      try do
        if Process.alive?(sup), do: Supervisor.stop(sup)
      catch
        :exit, _ -> :ok
      end
    end)
  end

  defp child_ids(sup) do
    sup
    |> Supervisor.which_children()
    |> Enum.map(&elem(&1, 0))
  end

  defp restore({:ok, value}), do: Application.put_env(:exhub, :embedded, value)
  defp restore(:error), do: Application.delete_env(:exhub, :embedded)

  defp restore_env(nil), do: System.delete_env("EXHUB_EMBEDDED")
  defp restore_env(value), do: System.put_env("EXHUB_EMBEDDED", value)
end
