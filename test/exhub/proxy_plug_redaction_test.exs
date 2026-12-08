defmodule Exhub.ProxyPlugRedactionTest do
  use ExUnit.Case, async: true

  alias Exhub.ProxyPlug

  defp encode(body, headers \\ []) do
    conn = %Plug.Conn{
      request_path: "/openai/v1/chat/completions",
      req_headers: headers,
      body_params: body
    }

    ProxyPlug.encode_body_with_model_transforms(body, conn)
    |> Jason.decode!()
  end

  defp body do
    %{
      "messages" => [
        %{"role" => "system", "content" => "You are helping alice@corp.com"},
        %{
          "role" => "user",
          "content" => "call +1 (415) 555-2671 and charge 4111 1111 1111 1111",
          "tool_calls" => [
            %{
              "id" => "call_1",
              "type" => "function",
              "function" => %{"name" => "send", "arguments" => ~s({"to":"alice@corp.com"})}
            }
          ]
        }
      ],
      "temperature" => 0.2
    }
  end

  test "redacts PII in system and message content before forwarding" do
    encoded = encode(body())

    assert [system, user] = encoded["messages"]
    assert system["content"] =~ ~r/\[EMAIL_[A-Za-z0-9]+\]/
    refute system["content"] =~ "alice@corp.com"

    assert user["content"] =~ ~r/\[PHONE_[A-Za-z0-9]+\]/
    assert user["content"] =~ ~r/\[CARD_[A-Za-z0-9]+\]/
    refute user["content"] =~ "4111 1111 1111 1111"
  end

  test "leaves tool-call arguments and request parameters untouched" do
    encoded = encode(body())

    assert encoded["temperature"] == 0.2

    assert encoded["messages"]
           |> Enum.at(1)
           |> get_in(["tool_calls"])
           |> hd()
           |> get_in(["function", "arguments"]) =~
             "alice@corp.com"
  end

  test "x-exhub-pii-redaction: off forwards the body untouched" do
    encoded = encode(body(), [{"x-exhub-pii-redaction", "off"}])

    assert Enum.at(encoded["messages"], 0)["content"] =~ "alice@corp.com"
    assert Enum.at(encoded["messages"], 1)["content"] =~ "4111 1111 1111 1111"
  end

  test "a clean body encodes byte-identically" do
    clean = %{"messages" => [%{"role" => "user", "content" => "hello there"}]}

    assert Jason.encode!(encode(clean)) == Jason.encode!(clean)
  end
end
