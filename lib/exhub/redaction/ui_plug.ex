defmodule Exhub.Redaction.UiPlug do
  @moduledoc """
  HTTP surface for the redaction preview page.

  Served by `Exhub.Redaction.UiServer` on its own loopback listener (default
  `127.0.0.1:9070`), deliberately *not* on `Exhub.Router`: the main router
  cannot be hot-reloaded while MCP SSE sessions are open (they hold its old
  code), so a route added there only appears after a VM restart, whereas a new
  plug module loads immediately.

  Routes:

    * `GET /` — the page (`Exhub.Redaction.View.render/0`)
    * `POST /preview` — `Exhub.Redaction.View.preview/1` as JSON
    * `GET /health` — liveness
  """

  import Plug.Conn

  alias Exhub.Redaction.View

  @parsers Plug.Parsers.init(parsers: [:urlencoded, {:json, json_decoder: Jason}], pass: ["*/*"])

  def init(opts), do: opts

  def call(conn, _opts) do
    conn = Plug.Parsers.call(conn, @parsers)

    case {conn.method, conn.path_info} do
      {"GET", []} -> html(conn)
      {"POST", ["preview"]} -> json(conn, View.preview(conn.body_params))
      {"GET", ["health"]} -> json(conn, %{"ok" => true})
      _ -> not_found(conn)
    end
  end

  defp html(conn) do
    conn
    |> put_resp_content_type("text/html")
    |> send_resp(200, View.render())
  end

  defp json(conn, payload) do
    conn
    |> put_resp_content_type("application/json")
    |> send_resp(200, Jason.encode!(payload))
  end

  defp not_found(conn) do
    conn
    |> put_resp_content_type("text/plain")
    |> send_resp(404, "not found")
  end
end
