defmodule Exhub.MCP.ComputerUse.HelpersTest do
  use ExUnit.Case, async: true

  alias Anubis.Server.Response
  alias Exhub.MCP.ComputerUse.Helpers

  test "compact drops nil values only" do
    assert Helpers.compact(%{a: 1, b: nil, c: false}) == %{a: 1, c: false}
  end

  test "key combo normalization for nanocua" do
    assert Helpers.keys_to_nanocua("cmd+s") == "cmd+s"
    assert Helpers.keys_to_nanocua("Command+Shift+Left") == "cmd+shift+left"
    assert Helpers.keys_to_nanocua("enter") == "enter"
    assert Helpers.keys_to_nanocua("cmd+shift+tab") == "cmd+shift+tab"
  end

  test "to_response builds text and image content" do
    img = %{data: Base.encode64("jpegbytes"), mime_type: "image/jpeg"}
    resp = Helpers.to_response({:ok, %{backend: "nanocua", text: "ok", images: [img]}})
    assert %Response{isError: false} = resp
    assert Enum.any?(resp.content, &(&1["type"] == "text" and &1["text"] == "ok"))
    assert Enum.any?(resp.content, &(&1["type"] == "image" and &1["mimeType"] == "image/jpeg"))
  end

  test "to_response turns errors into isError content" do
    resp = Helpers.to_response({:error, "Input is off in nanocua"})
    assert %Response{isError: true} = resp
  end
end
