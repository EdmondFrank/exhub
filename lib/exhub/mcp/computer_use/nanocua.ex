defmodule Exhub.MCP.ComputerUse.Nanocua do
  @moduledoc """
  Private MCP client for nanocua, owned by the computer-use server.

  It is deliberately NOT registered in the MCP Hub. The unified
  `computer-use` server is the only agent-facing surface; it forwards calls
  here and falls back to axcli when nanocua is unavailable. Policy denials
  from nanocua are returned as tool errors and never bypassed.
  """

  use GenServer

  @client_key {:computer_use_nanocua, :client}
  @transport_key {:computer_use_nanocua, :transport}
  @default_timeout 60_000
  @connect_timeout 10_000

  def start_link(opts \\ []), do: GenServer.start_link(__MODULE__, opts, name: __MODULE__)

  @doc "Calls a nanocua tool."
  @spec call_tool(String.t(), map(), keyword()) ::
          {:ok, %{text: String.t(), images: list()}}
          | {:error, {:tool_error, String.t()}}
          | {:error, {:unavailable, term()}}
  def call_tool(tool, args \\ %{}, opts \\ []) do
    timeout = Keyword.get(opts, :timeout, @default_timeout)
    GenServer.call(__MODULE__, {:call_tool, tool, args, timeout}, timeout + 15_000)
  catch
    :exit, reason -> {:error, {:unavailable, {:client_exit, reason}}}
  end

  def status do
    GenServer.call(__MODULE__, :status, 5_000)
  catch
    :exit, reason -> %{running: false, reason: inspect(reason)}
  end

  @doc "Resolves the nanocua binary from config, env, or the default app path."
  def command do
    cfg = Application.get_env(:exhub, __MODULE__, [])

    candidates =
      [
        cfg[:command],
        System.get_env("NANOCUA_BIN"),
        Path.expand("~/Applications/nanocua.app/Contents/MacOS/nanocua"),
        System.find_executable("nanocua")
      ]
      |> Enum.reject(&(&1 in [nil, ""]))
      |> Enum.map(&Path.expand/1)

    case Enum.find(candidates, &File.exists?/1) do
      nil -> {:error, :nanocua_binary_not_found}
      path -> {:ok, path, cfg[:args] || ["mcp"]}
    end
  end

  @impl true
  def init(_opts), do: {:ok, %{pid: nil, last_error: nil}}

  @impl true
  def handle_call(:status, _from, state) do
    {:reply,
     %{
       running: is_pid(state.pid) and Process.alive?(state.pid),
       pid: state.pid,
       last_error: state.last_error,
       command: command_path()
     }, state}
  end

  def handle_call({:call_tool, tool, args, timeout}, _from, state) do
    case ensure_client(state) do
      {:ok, state} ->
        case do_call(tool, args, timeout) do
          {:ok, %Anubis.MCP.Response{is_error: true} = resp} ->
            {:reply, {:error, {:tool_error, extract_text(resp)}}, state}

          {:ok, %Anubis.MCP.Response{result: result}} ->
            {:reply, {:ok, parse_result(result)}, state}

          {:error, reason} ->
            {:reply, {:error, {:unavailable, reason}}, %{state | pid: nil, last_error: reason}}
        end

      {:error, reason} ->
        {:reply, {:error, {:unavailable, reason}}, %{state | last_error: reason}}
    end
  end

  @impl true
  def terminate(_reason, state) do
    if is_pid(state.pid) and Process.alive?(state.pid) do
      _ = DynamicSupervisor.terminate_child(Exhub.MCP.ComputerUse.ClientSupervisor, state.pid)
    end

    :ok
  end

  defp ensure_client(%{pid: pid} = state) when is_pid(pid) do
    if Process.alive?(pid), do: {:ok, state}, else: start_client(%{state | pid: nil})
  end

  defp ensure_client(state), do: start_client(state)

  defp start_client(state) do
    case command() do
      {:ok, cmd, args} ->
        client_opts = [
          name: client_name(),
          transport_name: transport_name(),
          transport: {:stdio, [command: cmd, args: args]},
          client_info: %{"name" => "exhub-computer-use", "version" => "1.0.0"},
          capabilities: %{}
        ]

        case DynamicSupervisor.start_child(
               Exhub.MCP.ComputerUse.ClientSupervisor,
               {Anubis.Client, client_opts}
             ) do
          {:ok, pid} ->
            case await_ready() do
              :ok ->
                {:ok, %{state | pid: pid, last_error: nil}}

              {:error, reason} ->
                _ = DynamicSupervisor.terminate_child(Exhub.MCP.ComputerUse.ClientSupervisor, pid)
                {:error, reason}
            end

          {:error, reason} ->
            {:error, reason}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp await_ready do
    try do
      Anubis.Client.await_ready(client_name(), timeout: @connect_timeout)
    rescue
      e -> {:error, Exception.message(e)}
    catch
      :exit, reason -> {:error, {:exit, reason}}
    end
  end

  defp do_call(tool, args, timeout) do
    try do
      Anubis.Client.call_tool(client_name(), tool, args, timeout: timeout)
    rescue
      e -> {:error, Exception.message(e)}
    catch
      :exit, reason -> {:error, {:exit, reason}}
    end
  end

  defp client_name, do: {:via, Registry, {Exhub.Registry, @client_key}}
  defp transport_name, do: {:via, Registry, {Exhub.Registry, @transport_key}}

  defp command_path do
    case command() do
      {:ok, path, _} -> path
      _ -> nil
    end
  end

  defp extract_text(%Anubis.MCP.Response{result: result}), do: result_text(result)
  defp extract_text(other), do: inspect(other)

  defp result_text(%{"content" => content} = _result) when is_list(content) do
    content
    |> Enum.filter(&(Map.get(&1, "type") == "text"))
    |> Enum.map_join("\n", &(Map.get(&1, "text") || ""))
  end

  defp result_text(other), do: inspect(other)

  defp parse_result(result) do
    content =
      case result do
        %{"content" => c} when is_list(c) -> c
        _ -> []
      end

    images =
      content
      |> Enum.filter(&(Map.get(&1, "type") == "image"))
      |> Enum.map(fn part ->
        %{data: Map.get(part, "data"), mime_type: Map.get(part, "mimeType") || "image/jpeg"}
      end)

    %{text: result_text(result), images: images}
  end
end
