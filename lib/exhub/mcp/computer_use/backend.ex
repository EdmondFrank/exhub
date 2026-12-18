defmodule Exhub.MCP.ComputerUse.Backend do
  @moduledoc """
  nanocua backend adapter and app-activation helpers.

  axcli has been retired; computer-use is nanocua-only. A nanocua policy denial
  or unavailable client is returned as a tool error.
  """

  alias Exhub.MCP.ComputerUse.{Helpers, Nanocua}

  @type result :: {:ok, %{backend: String.t(), text: String.t(), images: list()}} | {:error, String.t()}

  @spec nanocua(String.t(), map()) :: result()
  def nanocua(tool, args) do
    case Nanocua.call_tool(tool, args) do
      {:ok, %{text: text, images: images}} ->
        {:ok, %{backend: "nanocua", text: text, images: images}}

      {:error, {:tool_error, text}} ->
        {:error, text}

      {:error, {:unavailable, reason}} ->
        {:error, "nanocua unavailable: " <> format_reason(reason)}
    end
  end

  @doc """
  Brings an app to the foreground: tries `open -a <app>`, then resolves the
  bundle id from nanocua's `list_apps` and runs `open -b <bundle>` (apps whose
  display name differs from their bundle file name, e.g. Feishu → Lark.app).
  """
  @spec activate(map()) :: result()
  def activate(params) do
    app = params[:app]
    open = System.find_executable("open") || "/usr/bin/open"

    if is_binary(app) and app != "" do
      case System.cmd(open, ["-a", app], stderr_to_stdout: true) do
        {_, 0} -> Helpers.ok_text("activated #{app} (via open -a)", "open")
        {open_a_out, _} -> activate_by_bundle(app, open, open_a_out)
      end
    else
      {:error, "activate needs an app name"}
    end
  end

  defp activate_by_bundle(app, open, open_a_out) do
    case bundle_id_for_app(app) do
      {:ok, bundle} ->
        case System.cmd(open, ["-b", bundle], stderr_to_stdout: true) do
          {_, 0} ->
            Helpers.ok_text("activated #{app} (via open -b #{bundle})", "open")

          {out, _} ->
            {:error,
             "could not activate #{app}: open -a failed (#{String.trim(open_a_out)}); " <>
               "open -b #{bundle} failed (#{String.trim(out)})"}
        end

      :error ->
        {:error, "could not activate #{app}: open -a failed (#{String.trim(open_a_out)})"}
    end
  end

  defp bundle_id_for_app(app) do
    target = String.downcase(app)

    case nanocua("list_apps", %{}) do
      {:ok, %{text: text}} when is_binary(text) ->
        found =
          text
          |> String.split("\n")
          |> Enum.find_value(fn line ->
            case Regex.run(~r/^(.*?)\s+—\s+(\S+)\s+pid\s+\d+/, line) do
              [_, name, bundle] ->
                if String.downcase(String.trim(name)) == target, do: bundle, else: nil

              _ ->
                nil
            end
          end)

        if found, do: {:ok, found}, else: :error

      _ ->
        :error
    end
  end

  defp format_reason(r) when is_binary(r), do: r
  defp format_reason(r), do: inspect(r)
end
