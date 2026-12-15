import json
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

import pytest

from pyinfra_webterm.client import (
    WebTermClient,
    WebTermProtocolError,
    WebTermToolError,
)


class _Handler(BaseHTTPRequestHandler):
    requests = []
    reply = None
    status = 200
    content_type = "application/json"

    def do_POST(self):
        length = int(self.headers.get("Content-Length", "0"))
        body = self.rfile.read(length).decode("utf-8")
        type(self).requests.append(
            {"body": json.loads(body), "headers": dict(self.headers)}
        )
        payload = type(self).reply
        if isinstance(payload, (dict, list)):
            payload = json.dumps(payload)
        payload = payload.encode("utf-8")
        self.send_response(type(self).status)
        self.send_header("Content-Type", type(self).content_type)
        self.send_header("Content-Length", str(len(payload)))
        self.end_headers()
        self.wfile.write(payload)

    def log_message(self, *args):
        pass


@pytest.fixture
def server():
    _Handler.requests = []
    _Handler.reply = None
    _Handler.status = 200
    _Handler.content_type = "application/json"
    httpd = ThreadingHTTPServer(("127.0.0.1", 0), _Handler)
    thread = threading.Thread(target=httpd.serve_forever, daemon=True)
    thread.start()
    yield httpd, f"http://127.0.0.1:{httpd.server_address[1]}/webterm/mcp"
    httpd.shutdown()
    httpd.server_close()


def _ok(text, is_error=False):
    return {
        "jsonrpc": "2.0",
        "id": 1,
        "result": {
            "content": [{"type": "text", "text": text}],
            "isError": is_error,
        },
    }


def test_call_posts_json_rpc_tool_call(server):
    httpd, url = server
    _Handler.reply = _ok("hello")
    client = WebTermClient(url, session_id="sid-123")

    assert client.call("run", command="echo hi", timeout_s=30) == "hello"

    request = _Handler.requests[0]
    assert request["headers"]["Mcp-Session-Id"] == "sid-123"
    assert "application/json" in request["headers"]["Accept"]
    assert request["body"]["method"] == "tools/call"
    assert request["body"]["params"]["name"] == "webterm"
    assert request["body"]["params"]["arguments"] == {
        "action": "run",
        "command": "echo hi",
        "timeout_s": 30,
    }


def test_tool_error_raises(server):
    httpd, url = server
    _Handler.reply = _ok("no tab matching \"x\"", is_error=True)
    with pytest.raises(WebTermToolError, match="no tab matching"):
        WebTermClient(url).call("attach", tab="x")


def test_json_rpc_error_raises(server):
    httpd, url = server
    _Handler.reply = {"jsonrpc": "2.0", "id": 1, "error": {"message": "boom"}}
    with pytest.raises(WebTermProtocolError, match="boom"):
        WebTermClient(url).call("tabs")


def test_sse_framed_reply_is_decoded(server):
    httpd, url = server
    _Handler.content_type = "text/event-stream"
    _Handler.reply = "event: message\ndata: " + json.dumps(_ok("from-sse")) + "\n\n"
    assert WebTermClient(url).call("tabs") == "from-sse"


def test_http_error_raises_protocol_error(server):
    httpd, url = server
    _Handler.status = 500
    _Handler.reply = ""
    with pytest.raises(WebTermProtocolError, match="HTTP 500"):
        WebTermClient(url).call("tabs")


def test_unreachable_endpoint_raises_protocol_error():
    client = WebTermClient("http://127.0.0.1:1/webterm/mcp", http_timeout_s=2)
    with pytest.raises(WebTermProtocolError, match="cannot reach ExHub webterm"):
        client.call("tabs")
