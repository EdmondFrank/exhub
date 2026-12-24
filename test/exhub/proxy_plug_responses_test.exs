defmodule Exhub.ProxyPlugResponsesTest do
  use ExUnit.Case, async: true

  alias Exhub.ProxyPlug

  defp json_conn(path, body) do
    %Plug.Conn{
      request_path: path,
      path_info: String.split(String.trim_leading(path, "/"), "/"),
      req_headers: [{"content-type", "application/json"}],
      body_params: body
    }
  end

  describe "build_request_body/3 with default_temperature: false" do
    test "does not inject temperature for /v1/responses" do
      conn = json_conn("/v1/responses", %{"model" => "gpt-5-codex", "input" => "hi"})

      body =
        ProxyPlug.build_request_body(conn, "", default_temperature: false)
        |> Jason.decode!()

      assert body["model"] == "gpt-5-codex"
      assert body["input"] == "hi"
      refute Map.has_key?(body, "temperature")
    end

    test "keeps the legacy temperature backfill by default" do
      conn =
        json_conn("/openai/v1/chat/completions", %{
          "model" => "deepseek-v3",
          "messages" => []
        })

      body = ProxyPlug.build_request_body(conn, "") |> Jason.decode!()
      assert body["temperature"] == 0.7
    end
  end

  describe "resolve_path_info/2" do
    test "uses an explicit :path_info option for fixed routes" do
      conn = %Plug.Conn{path_info: ["v1", "responses"], path_params: %{}}
      assert ProxyPlug.resolve_path_info(conn, path_info: ["responses"]) == ["responses"]
    end

    test "uses the wildcard path param when present" do
      conn = %Plug.Conn{
        path_info: ["openai", "v1", "chat", "completions"],
        path_params: %{"path" => ["chat", "completions"]}
      }

      assert ProxyPlug.resolve_path_info(conn) == ["chat", "completions"]
    end

    test "falls back to the request path_info" do
      conn = %Plug.Conn{path_info: ["v1", "responses"], path_params: %{}}
      assert ProxyPlug.resolve_path_info(conn) == ["v1", "responses"]
    end
  end
end
