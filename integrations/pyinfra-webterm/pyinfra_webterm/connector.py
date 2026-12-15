"""pyinfra connector that executes operations through the ExHub JumpServer web
terminal (`webterm` MCP tool).

Usage:

    pyinfra @webterm/<tab-title-or-id> inventory.py deploy.py

The host name after `@webterm/` is passed to `webterm {action:"attach", tab:...}`
as a tab id or a title substring, e.g. `@webterm/prod-web-1`.
"""

from __future__ import annotations

import base64
import binascii
import re
import shlex
from typing import TYPE_CHECKING, Optional, Tuple, Union

import click
import gevent.lock
from typing_extensions import TypedDict, Unpack

from pyinfra import logger
from pyinfra.api.command import StringCommand
from pyinfra.api.exceptions import ConnectError, InventoryError
from pyinfra.api.util import get_file_io
from pyinfra.connectors.base import BaseConnector, DataMeta
from pyinfra.connectors.util import (
    CommandOutput,
    OutputLine,
    execute_command_with_sudo_retry,
    make_unix_command_for_host,
)

from .client import WebTermClient, WebTermError, WebTermProtocolError, WebTermToolError

if TYPE_CHECKING:
    from io import IOBase

    from pyinfra.api.arguments import ConnectorArguments

DEFAULT_URL = "http://localhost:9069/webterm/mcp"
MIN_TIMEOUT_S = 5
MAX_TIMEOUT_S = 600
DEFAULT_CHUNK_SIZE = 2048

# pyinfra runs hosts in parallel greenlets, but the browser has a single
# selected tab at a time: serialize attach + transaction process-wide.
_TRANSACTION_LOCK = gevent.lock.BoundedSemaphore(1)

_RUN_HEADER_RE = re.compile(
    r"^exit_code:\s*(-?\d+)\s*\n"
    r"(?:polls:\s*\d+\s*\n)?"
    r"source:\s*(\S+)\s*\n"
    r"--- output ---\n?",
)


class ConnectorData(TypedDict, total=False):
    webterm_tab: str
    webterm_url: str
    webterm_readback: str
    webterm_timeout_s: int
    webterm_max_output_lines: int
    webterm_chunk_size: int
    webterm_http_timeout_s: int


connector_data_meta: dict[str, DataMeta] = {
    "webterm_tab": DataMeta("Tab id or title substring of the JumpServer session"),
    "webterm_url": DataMeta("ExHub webterm MCP endpoint", DEFAULT_URL),
    "webterm_readback": DataMeta(
        "webterm readback mode: 'buffer' (require the exact xterm buffer) or 'auto'",
        "buffer",
    ),
    "webterm_timeout_s": DataMeta(
        "per-command wait budget when pyinfra has no _timeout",
        60,
    ),
    "webterm_max_output_lines": DataMeta(
        "cap on output lines returned by webterm (1..5000)",
        5000,
    ),
    "webterm_chunk_size": DataMeta(
        "bytes per base64 file-transfer chunk",
        DEFAULT_CHUNK_SIZE,
    ),
    "webterm_http_timeout_s": DataMeta(
        "HTTP timeout for attach/tabs; run uses timeout_s + 30",
        120,
    ),
}


def parse_run_result(text: str) -> Tuple[int, str, str]:
    """Split a webterm `run` reply into (exit_code, source, output)."""
    match = _RUN_HEADER_RE.match(text)
    if match is None:
        raise WebTermProtocolError(f"unexpected webterm run reply: {text[:300]}")
    return int(match.group(1)), match.group(2), text[match.end() :]


def resolve_timeout(timeout: Optional[int], default_s: int) -> int:
    value = default_s if timeout is None else int(timeout)
    return max(MIN_TIMEOUT_S, min(MAX_TIMEOUT_S, value))


def chunk_bytes(data: bytes, size: int):
    if size <= 0:
        raise ValueError("chunk size must be positive")
    chunks = [data[i : i + size] for i in range(0, len(data), size)]
    return chunks or [b""]


def _stdin_bytes(stdin) -> bytes:
    if hasattr(stdin, "readlines"):
        stdin = stdin.readlines()
    if isinstance(stdin, bytes):
        return stdin
    if not isinstance(stdin, (list, tuple)):
        stdin = [stdin]
    buffer = bytearray()
    for line in stdin:
        if isinstance(line, str):
            line = line.encode()
        if not line.endswith(b"\n"):
            line += b"\n"
        buffer.extend(line)
    return bytes(buffer)


def _prepend_stdin(command: str, stdin) -> str:
    data = _stdin_bytes(stdin)
    if not data:
        return f"( {command} ) < /dev/null"
    payload = base64.b64encode(data).decode("ascii")
    return f"printf %s {shlex.quote(payload)} | base64 -d | ( {command} )"


class WebTermConnector(BaseConnector):
    """
    Runs commands on a host through the JumpServer/Luna browser terminal driven
    by ExHub's `webterm` tool. Host name format: ``@webterm/<tab-title-or-id>``.
    """

    handles_execution = True

    data_cls = ConnectorData
    data_meta = connector_data_meta
    data: ConnectorData

    def __init__(self, state, host):
        super().__init__(state, host)
        self._client: Optional[WebTermClient] = None

    @staticmethod
    def make_names_data(name=None):
        if not name:
            raise InventoryError(
                "@webterm requires a browser tab: `@webterm/<tab-title-or-id>` "
                '(list tabs with the `webterm` tool, action "tabs")'
            )
        yield f"@webterm/{name}", {"webterm_tab": name}, ["@webterm"]

    @property
    def client(self) -> WebTermClient:
        if self._client is None:
            self._client = WebTermClient(
                self.data["webterm_url"],
                http_timeout_s=self.data["webterm_http_timeout_s"],
            )
        return self._client

    def connect(self) -> None:
        with _TRANSACTION_LOCK:
            try:
                self._attach()
            except WebTermToolError as exc:
                raise ConnectError(self._attach_error_message(str(exc))) from exc
            except WebTermProtocolError as exc:
                raise ConnectError(str(exc)) from exc

    def disconnect(self) -> None:
        return

    def _attach(self) -> str:
        return self.client.call(
            "attach",
            timeout=min(int(self.data["webterm_http_timeout_s"]), 60),
            tab=self.data["webterm_tab"],
        )

    @staticmethod
    def _attach_error_message(message: str) -> str:
        lowered = message.lower()
        if "chrome upstream" in lowered:
            return (
                f"webterm: {message} — enable the `chrome` upstream MCP server in "
                "~/.config/exhub/mcp_servers.json and pair the Browser MCP extension"
            )
        if "no tab matching" in lowered:
            return (
                f"webterm: {message} — list open tabs with the `webterm` tool "
                '(action "tabs") and pass a title substring or tab id in `@webterm/<tab>`'
            )
        return f"webterm: {message}"

    def run_shell_command(
        self,
        command: StringCommand,
        print_output: bool = False,
        print_input: bool = False,
        **arguments: Unpack["ConnectorArguments"],
    ) -> Tuple[bool, CommandOutput]:
        arguments.pop("_get_pty", False)  # the web terminal is always a TTY
        _timeout = arguments.pop("_timeout", None)
        _stdin = arguments.pop("_stdin", None)
        _success_exit_codes = arguments.pop("_success_exit_codes", None)

        def execute_command() -> Tuple[int, CommandOutput]:
            unix_command = make_unix_command_for_host(self.state, self.host, command, **arguments)
            actual_command = unix_command.get_raw_value()

            if _stdin is not None:
                actual_command = _prepend_stdin(actual_command, _stdin)

            if print_input:
                click.echo(
                    "{0}>>> {1}".format(self.host.print_prefix, unix_command),
                    err=True,
                )

            timeout_s = resolve_timeout(_timeout, self.data["webterm_timeout_s"])

            try:
                with _TRANSACTION_LOCK:
                    self._attach()
                    reply = self.client.call(
                        "run",
                        timeout=timeout_s + 30,
                        command=actual_command,
                        readback=self.data["webterm_readback"],
                        timeout_s=timeout_s,
                        max_output_lines=self.data["webterm_max_output_lines"],
                    )
                return_code, source, output = parse_run_result(reply)
            except WebTermError as exc:
                return 1, CommandOutput([OutputLine("stdout", f"webterm: {exc}")])

            if self.data["webterm_readback"] == "buffer" and source != "buffer":
                return 1, CommandOutput(
                    [
                        OutputLine(
                            "stdout",
                            f"webterm: reply came from `{source}` readback, not the exact "
                            "buffer; refusing output (it may have been sent to the vision model)",
                        ),
                    ]
                )

            combined_output = CommandOutput(
                [OutputLine("stdout", line) for line in (output.splitlines() if output else [])]
            )

            if print_output:
                for line in combined_output.output_lines:
                    click.echo(f"{self.host.print_prefix}{line}", err=True)

            return return_code, combined_output

        return_code, combined_output = execute_command_with_sudo_retry(
            self.host,
            arguments,
            execute_command,
        )

        if _success_exit_codes:
            status = return_code in _success_exit_codes
        else:
            status = return_code == 0

        return status, combined_output

    def put_file(
        self,
        filename_or_io: Union[str, "IOBase"],
        remote_filename: str,
        remote_temp_filename: Optional[str] = None,
        print_output: bool = False,
        print_input: bool = False,
        **arguments: Unpack["ConnectorArguments"],
    ) -> bool:
        data = _read_file_bytes(filename_or_io)
        temp_file = remote_temp_filename or self.host.get_temp_filename(remote_filename)
        chunk_size = max(256, int(self.data["webterm_chunk_size"]))
        quoted_temp = shlex.quote(temp_file)

        status, output = self.run_shell_command(
            StringCommand(f": > {quoted_temp}"),
            print_output=print_output,
            print_input=print_input,
            **arguments,
        )
        if not status:
            return self._log_error("unable to create remote temp file", output)

        chunks = chunk_bytes(data, chunk_size) if data else []
        for chunk in chunks:
            payload = base64.b64encode(chunk).decode("ascii")
            # Decode each chunk on arrival: concatenated base64 strings carry
            # interior padding and are not a valid stream on either GNU or BSD
            # base64.
            command = StringCommand(
                f"printf %s {shlex.quote(payload)} | base64 -d >> {quoted_temp}"
            )
            status, output = self.run_shell_command(
                command,
                print_output=print_output,
                print_input=print_input,
                **arguments,
            )
            if not status:
                self.run_shell_command(
                    StringCommand(f"rm -f {quoted_temp}"),
                    print_output=print_output,
                    print_input=print_input,
                    **arguments,
                )
                return self._log_error("file upload failed", output)

        finalize = StringCommand(
            f"cat {quoted_temp} > {shlex.quote(remote_filename)} && rm -f {quoted_temp}"
        )
        status, output = self.run_shell_command(
            finalize,
            print_output=print_output,
            print_input=print_input,
            **arguments,
        )
        if not status:
            return self._log_error("file upload finalize failed", output)

        if print_output:
            click.echo(
                "{0}file uploaded: {1}".format(self.host.print_prefix, remote_filename),
                err=True,
            )
        return True

    def get_file(
        self,
        remote_filename: str,
        filename_or_io: Union[str, "IOBase"],
        remote_temp_filename: Optional[str] = None,
        print_output: bool = False,
        print_input: bool = False,
        **arguments: Unpack["ConnectorArguments"],
    ) -> bool:
        quoted = shlex.quote(remote_filename)
        status, output = self.run_shell_command(
            StringCommand(f"wc -c < {quoted}"),
            print_output=False,
            print_input=print_input,
            **arguments,
        )
        if not status:
            return self._log_error("unable to stat remote file", output)

        try:
            size = int(output.output.strip().splitlines()[-1])
        except (IndexError, ValueError):
            return self._log_error(f"unexpected wc output for {remote_filename}", output)

        chunk_size = max(256, int(self.data["webterm_chunk_size"]))
        buffer = bytearray()
        offset = 0
        while offset < size:
            # tail -c +N is 1-based; head -c bounds the chunk; base64 must stay
            # a single logical line so the terminal's wrapped-line join returns
            # it whole.
            command = (
                f"tail -c +{offset + 1} {quoted} | head -c {chunk_size} "
                "| base64 | tr -d '\\n'"
            )
            status, output = self.run_shell_command(
                StringCommand(command),
                print_output=False,
                print_input=print_input,
                **arguments,
            )
            if not status:
                return self._log_error("file download failed", output)
            encoded = "".join(output.output_lines).strip()
            try:
                buffer.extend(base64.b64decode(encoded, validate=True))
            except (binascii.Error, ValueError):
                return self._log_error("invalid base64 chunk from terminal", output)
            offset += chunk_size

        with get_file_io(filename_or_io, "wb") as file_io:
            file_io.write(bytes(buffer))

        if print_output:
            click.echo(
                "{0}file downloaded: {1}".format(self.host.print_prefix, remote_filename),
                err=True,
            )
        return True

    @staticmethod
    def _log_error(message: str, output: CommandOutput) -> bool:
        detail = output.stderr or output.output or "(no output)"
        logger.error("%s: %s", message, detail)
        return False


def _read_file_bytes(filename_or_io) -> bytes:
    with get_file_io(filename_or_io) as file_io:
        data = file_io.read()
    if isinstance(data, str):
        data = data.encode()
    return data
