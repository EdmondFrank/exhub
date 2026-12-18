defmodule Exhub.MCP.ComputerUse.SelectorsTest do
  use ExUnit.Case, async: true

  alias Exhub.MCP.ComputerUse.Selectors

  @tree """
  app "Feishu" pid 654
  [1] Window/StandardWindow "Feishu" @60,66 1656x963
    [30] StaticText value="AI小群" @538,265 42x16
    [418] Button "查看完整周报（周报-51）" @768,782 581x33
      [419] StaticText value="查看完整周报（周报-51）" @788,790 200x16
  """

  test "parses refs, roles, titles, values, frames" do
    [w, chat, btn, label] = Selectors.parse_tree(@tree)
    assert w.ref == 1 and w.role == "Window/StandardWindow" and w.frame == {60, 66, 1656, 963}
    assert chat.value == "AI小群" and chat.ref == 30
    assert btn.title == "查看完整周报（周报-51）"
    assert label.role == "StaticText"
  end

  test "matches role, attribute filters, and bare text" do
    assert [%{ref: 418} | _] = Selectors.find(@tree, "button")
    assert [%{ref: 418} | _] = Selectors.find(@tree, ~s(button[title*="周报"]))
    assert [%{ref: 30} | _] = Selectors.find(@tree, "AI小群")
    assert [%{ref: 30} | _] = Selectors.find(@tree, ~s([value="AI小群"]))
    assert Selectors.find(@tree, ~s(button[title="不存在"])) == []
  end

  test "attribute/1 and center/1" do
    [_, chat, btn | _] = Selectors.parse_tree(@tree)
    assert Selectors.attribute(chat, "value") == "AI小群"
    assert Selectors.attribute(btn, "frame") == "768,782 581x33"
    assert Selectors.center(btn) == {div(768 + 581, 2), div(782 + 33, 2)}
  end
end
