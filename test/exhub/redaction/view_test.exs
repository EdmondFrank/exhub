defmodule Exhub.Redaction.ViewTest do
  use ExUnit.Case, async: true

  alias Exhub.Redaction.View

  defp preview(params), do: View.preview(params)

  describe "text preview" do
    test "reports matches with offsets, values and placeholders" do
      text = "mail alice@corp.com or call +1 (415) 555-2671"
      payload = preview(%{"text" => text})

      assert payload["mode"] == "redact"
      assert [email, phone] = payload["text"]["matches"]
      assert email["kind"] == "EMAIL"
      assert email["value"] == "alice@corp.com"
      assert email["placeholder"] =~ ~r/\A\[EMAIL_[A-Za-z0-9]+\]\z/
      assert phone["kind"] == "PHONE"

      # Offsets are byte offsets into the input.
      assert binary_part(text, email["start"], email["end"] - email["start"]) == "alice@corp.com"
    end

    test "segments rebuild the redacted string" do
      payload = preview(%{"text" => "card 4111 1111 1111 1111 and bob@corp.com"})
      segments = payload["text"]["segments"]

      rebuilt =
        Enum.map_join(segments, fn
          %{"text" => text} -> text
          %{"placeholder" => placeholder} -> placeholder
        end)

      assert rebuilt == payload["text"]["redacted"]
      refute rebuilt =~ "4111"
    end

    test "scrub mode uses the boundary replacement and no segments" do
      payload = preview(%{"text" => "key sk-abcdefghijklmnopqrst", "mode" => "scrub"})

      assert payload["mode"] == "scrub"
      assert payload["text"]["redacted"] =~ ~r/\[REDACTED:[a-z]{4}\]/
      assert payload["text"]["segments"] == nil
      assert payload["text"]["matches"] == []
    end

    test "an unspecified mode is redact" do
      assert preview(%{"text" => "hi"})["mode"] == "redact"
    end

    test "missing text is treated as empty" do
      payload = preview(%{})
      assert payload["text"]["redacted"] == ""
      assert payload["text"]["matches"] == []
    end
  end

  describe "request body preview" do
    test "redacts content and leaves tool-call arguments alone" do
      body =
        Jason.encode!(%{
          "model" => "kimi-k2.6",
          "messages" => [
            %{"role" => "system", "content" => "help alice@corp.com"},
            %{
              "role" => "user",
              "content" => "call +1 415 555 2671",
              "tool_calls" => [
                %{
                  "id" => "c1",
                  "function" => %{"name" => "send", "arguments" => ~s({"to":"alice@corp.com"})}
                }
              ]
            }
          ]
        })

      result = preview(%{"body" => body})["body"]

      assert result["valid"] == true
      assert result["changed"] == true

      [system, user] = result["redacted"]["messages"]
      assert system["content"] =~ ~r/\[EMAIL_[A-Za-z0-9]+\]/
      assert user["content"] =~ ~r/\[PHONE_[A-Za-z0-9]+\]/
      assert user["tool_calls"] |> hd() |> get_in(["function", "arguments"]) =~ "alice@corp.com"
    end

    test "a clean body reports no change" do
      body = Jason.encode!(%{"messages" => [%{"role" => "user", "content" => "hello"}]})
      result = preview(%{"body" => body})["body"]

      assert result["valid"] == true
      assert result["changed"] == false
      assert result["redacted"]["messages"] == [%{"role" => "user", "content" => "hello"}]
    end

    test "invalid JSON is reported, not raised" do
      result = preview(%{"body" => "{not json"})["body"]

      assert result["valid"] == false
      assert is_binary(result["error"])
    end

    test "a JSON array is rejected as a body" do
      assert preview(%{"body" => "[1,2,3]"})["body"]["valid"] == false
    end

    test "an empty body renders nothing" do
      assert preview(%{"body" => ""})["body"] == nil
      assert preview(%{})["body"] == nil
    end
  end

  test "reports store stats and effective config" do
    payload = preview(%{"text" => "hi"})

    assert is_integer(payload["stats"]["entries"])
    assert payload["config"]["enabled"] == true
    assert is_list(payload["config"]["email_allowlist"])
  end

  test "render/0 is a self-contained page wired to the preview endpoint" do
    html = View.render()

    assert html =~ "<!DOCTYPE html>"
    assert html =~ "/preview"
    assert html =~ "alice@corp.com"
    refute html =~ "__SAMPLE_TEXT__"
    refute html =~ "__SAMPLE_BODY__"
  end

  test "preview/1 survives a non-map argument" do
    assert View.preview("nope")["error"]
  end

  describe "UiPlug" do
    test "GET / renders the page" do
      conn = Plug.Test.conn(:get, "/") |> Exhub.Redaction.UiPlug.call([])

      assert conn.status == 200
      assert conn.resp_body =~ "PII Redaction Preview"
      assert conn.resp_body =~ "/preview"
    end

    test "POST /preview returns the redacted payload" do
      body = Jason.encode!(%{"text" => "mail alice@corp.com"})

      conn =
        Plug.Test.conn(:post, "/preview", body)
        |> Plug.Conn.put_req_header("content-type", "application/json")
        |> Exhub.Redaction.UiPlug.call([])

      assert conn.status == 200
      payload = Jason.decode!(conn.resp_body)
      assert payload["text"]["redacted"] =~ ~r/\[EMAIL_/
      assert payload["stats"]["entries"] >= 0
    end

    test "unknown paths are 404" do
      conn = Plug.Test.conn(:get, "/nope") |> Exhub.Redaction.UiPlug.call([])
      assert conn.status == 404
    end

    test "GET /health answers" do
      conn = Plug.Test.conn(:get, "/health") |> Exhub.Redaction.UiPlug.call([])
      assert Jason.decode!(conn.resp_body) == %{"ok" => true}
    end
  end
end
