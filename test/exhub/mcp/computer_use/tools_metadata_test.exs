defmodule Exhub.MCP.ComputerUse.ToolsMetadataTest do
  use ExUnit.Case, async: true

  @tools [
    {Exhub.MCP.Tools.ComputerUse.ListApps, "list_apps"},
    {Exhub.MCP.Tools.ComputerUse.GetUiTree, "get_ui_tree"},
    {Exhub.MCP.Tools.ComputerUse.Screenshot, "screenshot"},
    {Exhub.MCP.Tools.ComputerUse.Click, "click"},
    {Exhub.MCP.Tools.ComputerUse.TypeText, "type_text"},
    {Exhub.MCP.Tools.ComputerUse.PressKey, "press_key"},
    {Exhub.MCP.Tools.ComputerUse.Scroll, "scroll"},
    {Exhub.MCP.Tools.ComputerUse.MoveMouse, "move_mouse"},
    {Exhub.MCP.Tools.ComputerUse.SetValue, "set_value"},
    {Exhub.MCP.Tools.ComputerUse.OpenApp, "open_app"},
    {Exhub.MCP.Tools.ComputerUse.Focus, "focus"},
    {Exhub.MCP.Tools.ComputerUse.ScrollTo, "scroll_to"},
    {Exhub.MCP.Tools.ComputerUse.GetAttribute, "get_attribute"},
    {Exhub.MCP.Tools.ComputerUse.Wait, "wait"},
    {Exhub.MCP.Tools.ComputerUse.Activate, "activate"}
  ]

  test "server registers all 15 unified tools" do
    assert length(Exhub.MCP.ComputerUseServer.__components__()) == 15
  end

  test "tool names and descriptions" do
    for {mod, name} <- @tools do
      assert mod.name() == name
      desc = mod.description()
      assert is_binary(desc) and String.length(desc) > 0
    end

    names = Enum.map(@tools, &elem(&1, 1))
    assert names == Enum.uniq(names)
  end

  test "computer-use is a built-in server in the hub registry and old ones are gone" do
    alias Exhub.MCP.Hub.BuiltInRegistry
    assert BuiltInRegistry.built_in?("computer-use")
    assert BuiltInRegistry.server_module("computer-use") == Exhub.MCP.ComputerUseServer
    refute BuiltInRegistry.built_in?("mac-use")
  end
end
