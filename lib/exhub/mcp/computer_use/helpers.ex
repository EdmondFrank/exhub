defmodule Exhub.MCP.ComputerUse.Helpers do
  @moduledoc "Shared utilities for the unified computer-use MCP server."

  alias Anubis.Server.Response
  alias Exhub.MCP.Encoding

  @doc "Drops nil values from a map."
  def compact(map) when is_map(map) do
    for {k, v} <- map, v != nil, into: %{}, do: {k, v}
  end

  @doc "Builds a tool response from a backend result."
  def to_response({:ok, %{text: text, images: images}}) do
    resp = Response.tool() |> Response.text(Encoding.sanitize_utf8(to_string(text || "")))

    Enum.reduce(images || [], resp, fn %{data: data, mime_type: mime}, acc ->
      Response.image(acc, data, mime)
    end)
  end

  def to_response({:error, reason}) do
    msg = if is_binary(reason), do: reason, else: inspect(reason)
    Response.tool() |> Response.error(Encoding.sanitize_utf8(msg))
  end

  def ok_text(text, backend \\ "local"),
    do: {:ok, %{backend: backend, text: text, images: []}}

  @mods %{
    "cmd" => "cmd",
    "command" => "cmd",
    "ctrl" => "ctrl",
    "control" => "ctrl",
    "opt" => "alt",
    "option" => "alt",
    "alt" => "alt",
    "shift" => "shift"
  }

  @named %{
    "enter" => "enter",
    "return" => "enter",
    "esc" => "escape",
    "escape" => "escape",
    "tab" => "tab",
    "space" => "space",
    "delete" => "delete",
    "backspace" => "delete",
    "left" => "left",
    "right" => "right",
    "up" => "up",
    "down" => "down",
    "home" => "home",
    "end" => "end",
    "pageup" => "pageup",
    "pagedown" => "pagedown"
  }

  @doc "Normalizes a key combo (e.g. \"cmd+s\" or \"Command+s\") for nanocua."
  def keys_to_nanocua(keys) when is_binary(keys) do
    keys |> split_keys() |> Enum.map_join("+", &nano_token/1)
  end

  def keys_to_nanocua(keys), do: keys

  defp split_keys(keys) do
    keys |> String.split("+", trim: true) |> Enum.map(&String.trim/1)
  end

  defp nano_token(token) do
    key = String.downcase(token)

    case Map.get(@mods, key) || Map.get(@named, key) do
      nil -> if Regex.match?(~r/^f\d+$/, key), do: key, else: key
      mapped -> mapped
    end
  end
end
