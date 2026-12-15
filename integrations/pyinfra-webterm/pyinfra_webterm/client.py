"""Minimal MCP JSON-RPC client for ExHub's built-in `webterm` tool.

ExHub mounts the tool at http://localhost:9069/webterm/mcp. Its
`ConcurrentToolDispatcher` answers `tools/call` directly on the POST
connection, so no MCP handshake is needed. An `Mcp-Session-Id` header is still
sent: the dispatcher echoes it on the response (and fails the request when it
is missing).
"""

from __future__ import annotations

import itertools
import json
import uuid
from typing import Any, Optional
from urllib.error import HTTPError, URLError
from urllib.request import Request, urlopen


class WebTermError(Exception):
    """Base class for webterm client failures."""


class WebTermProtocolError(WebTermError):
    """Transport, HTTP or JSON-RPC failure — ExHub/browser bridge is unreachable."""


class WebTermToolError(WebTermError):
    """The `webterm` tool replied with `isError: true` (timeout, no tab, ...)."""


class WebTermClient:
    def __init__(
        self,
        url: str,
        http_timeout_s: int = 120,
        session_id: Optional[str] = None,
    ) -> None:
        self.url = url
        self.http_timeout_s = http_timeout_s
        self.session_id = session_id or str(uuid.uuid4())
        self._ids = itertools.count(1)

    def call(self, action: str, timeout: Optional[int] = None, **arguments: Any) -> str:
        payload = {
            "jsonrpc": "2.0",
            "id": next(self._ids),
            "method": "tools/call",
            "params": {
                "name": "webterm",
                "arguments": {"action": action, **arguments},
            },
        }
        request = Request(
            self.url,
            data=json.dumps(payload).encode("utf-8"),
            headers={
                "Content-Type": "application/json",
                "Accept": "application/json, text/event-stream",
                "Mcp-Session-Id": self.session_id,
            },
            method="POST",
        )
        try:
            with urlopen(request, timeout=timeout or self.http_timeout_s) as response:
                body = response.read().decode("utf-8", "replace")
        except HTTPError as exc:
            body = exc.read().decode("utf-8", "replace")
            raise WebTermProtocolError(
                f"webterm HTTP {exc.code} from {self.url}: {body[:400] or exc.reason}"
            ) from exc
        except (URLError, OSError) as exc:
            raise WebTermProtocolError(
                f"cannot reach ExHub webterm at {self.url}: {exc}"
            ) from exc

        message = _decode_body(body)
        if "error" in message:
            error = message["error"]
            detail = error.get("message") if isinstance(error, dict) else error
            raise WebTermProtocolError(f"webterm JSON-RPC error: {detail}")

        result = message.get("result")
        if not isinstance(result, dict):
            raise WebTermProtocolError(f"unexpected webterm reply: {body[:400]}")

        text = _result_text(result)
        if result.get("isError"):
            raise WebTermToolError(text or "webterm tool returned an error")
        return text


def _decode_body(body: str) -> dict:
    body = body.strip()
    if not body:
        raise WebTermProtocolError("empty response from webterm endpoint")
    try:
        decoded = json.loads(body)
    except json.JSONDecodeError:
        # Streamable HTTP may frame the reply as SSE (`event: message` / `data: {...}`).
        data_lines = [
            line[len("data:") :].strip()
            for line in body.splitlines()
            if line.startswith("data:")
        ]
        if not data_lines:
            raise WebTermProtocolError(f"webterm reply is not JSON: {body[:400]}")
        try:
            decoded = json.loads(data_lines[-1])
        except json.JSONDecodeError as exc:
            raise WebTermProtocolError(f"webterm reply is not JSON: {body[:400]}") from exc
    if not isinstance(decoded, dict):
        raise WebTermProtocolError(f"unexpected webterm reply: {body[:400]}")
    return decoded


def _result_text(result: dict) -> str:
    blocks = result.get("content") or []
    return "\n".join(
        block.get("text", "")
        for block in blocks
        if isinstance(block, dict) and block.get("type") == "text"
    )
