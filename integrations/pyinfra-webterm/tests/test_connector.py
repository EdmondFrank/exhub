import base64
import re

import pytest

from pyinfra.api import Config, Inventory, State
from pyinfra.api.command import StringCommand
from pyinfra.api.exceptions import ConnectError, InventoryError
from pyinfra_webterm.client import WebTermProtocolError, WebTermToolError
from pyinfra_webterm.connector import (
    WebTermConnector,
    chunk_bytes,
    parse_run_result,
    resolve_timeout,
)


def run_reply(exit_code=0, output="", source="buffer", polls=1):
    return (
        f"exit_code: {exit_code}\n"
        f"polls: {polls}\n"
        f"source: {source}\n"
        "--- output ---\n"
        f"{output}"
    )


class FakeClient:
    def __init__(self, respond=None):
        self.calls = []
        self._respond = respond or self._default

    @staticmethod
    def _default(action, arguments):
        if action == "attach":
            return "attached to tab 42 (focus: ok, buffer: exact 252x42 (normal))"
        if action == "run":
            return run_reply()
        raise AssertionError(f"unexpected action {action}")

    def call(self, action, timeout=None, **arguments):
        self.calls.append({"action": action, "timeout": timeout, "arguments": arguments})
        result = self._respond(action, arguments)
        if isinstance(result, Exception):
            raise result
        return result

    def run_arguments(self):
        return [call["arguments"] for call in self.calls if call["action"] == "run"]


def make_connector(client, data=None):
    inventory = Inventory((["@webterm/test-tab"], data or {}))
    state = State(inventory=inventory, config=Config())
    host = inventory.get_host("@webterm/test-tab")
    connector = WebTermConnector(state, host)
    connector._client = client
    return connector


def test_make_names_data_requires_tab():
    with pytest.raises(InventoryError):
        list(WebTermConnector.make_names_data(None))
    assert list(WebTermConnector.make_names_data("prod-web-1")) == [
        ("@webterm/prod-web-1", {"webterm_tab": "prod-web-1"}, ["@webterm"])
    ]


def test_parse_run_result():
    rc, source, output = parse_run_result(
        run_reply(exit_code=0, output="line1\nline2", source="buffer")
    )
    assert (rc, source, output) == (0, "buffer", "line1\nline2")
    assert parse_run_result(run_reply(exit_code=3, output="")) == (3, "buffer", "")
    with pytest.raises(WebTermProtocolError):
        parse_run_result("nonsense")


def test_resolve_timeout_clamps():
    assert resolve_timeout(None, 60) == 60
    assert resolve_timeout(1, 60) == 5
    assert resolve_timeout(3600, 60) == 600


def test_chunk_bytes():
    assert chunk_bytes(b"abcdef", 4) == [b"abcd", b"ef"]
    assert chunk_bytes(b"", 4) == [b""]


def test_run_shell_command_wraps_and_parses():
    client = FakeClient(
        lambda action, args: "attached"
        if action == "attach"
        else run_reply(output="hello\nworld")
    )
    connector = make_connector(client)

    status, output = connector.run_shell_command(StringCommand("echo hello"))

    assert status is True
    assert output.output == "hello\nworld"
    run_call = client.run_arguments()[0]
    assert "echo hello" in run_call["command"]
    assert run_call["readback"] == "buffer"
    assert run_call["timeout_s"] == 60
    assert run_call["max_output_lines"] == 5000


def test_run_shell_command_failure_and_success_exit_codes():
    client = FakeClient(
        lambda action, args: "attached"
        if action == "attach"
        else run_reply(exit_code=3, output="partial")
    )
    connector = make_connector(client)

    status, output = connector.run_shell_command(StringCommand("false"))
    assert status is False
    assert output.output == "partial"

    status, _ = connector.run_shell_command(
        StringCommand("false"), _success_exit_codes=[3]
    )
    assert status is True


def test_run_refuses_ocr_source_when_buffer_required():
    client = FakeClient(
        lambda action, args: "attached"
        if action == "attach"
        else run_reply(output="vision", source="ocr")
    )
    connector = make_connector(client)

    status, output = connector.run_shell_command(StringCommand("id"))

    assert status is False
    assert "refusing output" in output.output


def test_run_tool_error_becomes_failed_command():
    def respond(action, args):
        if action == "attach":
            return "attached"
        return WebTermToolError("timed out after 60s waiting for the command to finish")

    connector = make_connector(FakeClient(respond))
    status, output = connector.run_shell_command(StringCommand("sleep 999"))

    assert status is False
    assert "timed out after 60s" in output.output


def test_run_sudo_wrapping():
    captured = {}


    def respond(action, args):
        if action == "attach":
            return "attached"
        captured.update(args)
        return run_reply()

    connector = make_connector(FakeClient(respond))
    connector.run_shell_command(StringCommand("id"), _sudo=True)

    assert "sudo" in captured["command"]
    assert "id" in captured["command"]


def test_run_stdin_is_base64_piped():
    captured = {}


    def respond(action, args):
        if action == "attach":
            return "attached"
        captured.update(args)
        return run_reply()

    connector = make_connector(FakeClient(respond))
    connector.run_shell_command(StringCommand("cat"), _stdin="payload\n")

    assert "base64 -d" in captured["command"]
    assert base64.b64encode(b"payload\n").decode() in captured["command"]


def test_connect_maps_attach_errors():
    def respond(action, args):
        return WebTermToolError("chrome upstream server is not configured/enabled")

    connector = make_connector(FakeClient(respond))
    with pytest.raises(ConnectError, match="mcp_servers.json"):
        connector.connect()

    connector = make_connector(
        FakeClient(lambda action, args: WebTermToolError('no tab matching "x"'))
    )
    with pytest.raises(ConnectError, match="action"):
        connector.connect()


def test_put_file_streams_base64_chunks(tmp_path):
    client = FakeClient()
    connector = make_connector(client, data={"webterm_chunk_size": 2048})
    source = tmp_path / "blob.bin"
    source.write_bytes(b"A" * 5000)

    assert (
        connector.put_file(
            str(source),
            "/tmp/blob.bin",
            remote_temp_filename="/tmp/pyinfra-webterm-blob",
        )
        is True
    )

    commands = [call["command"] for call in client.run_arguments()]
    assert ": > /tmp/pyinfra-webterm-blob" in commands[0]
    assert len(commands) == 1 + 3 + 1  # create + 3 chunks + finalize
    assert all(">>" in command for command in commands[1:-1])
    assert all("base64 -d" in command for command in commands[1:-1])
    assert "cat " in commands[-1]
    assert "rm -f" in commands[-1]


def test_get_file_reassembles_chunks(tmp_path):
    remote = b"hello blob world" * 100

    def respond(action, args):
        if action == "attach":
            return "attached"
        command = args["command"]
        if "wc -c" in command:
            return run_reply(output=str(len(remote)))
        match = re.search(r"tail -c \+(\d+)", command)
        assert match, command
        offset = int(match.group(1)) - 1
        chunk = remote[offset : offset + 1024]
        return run_reply(output=base64.b64encode(chunk).decode())

    connector = make_connector(FakeClient(respond), data={"webterm_chunk_size": 1024})
    target = tmp_path / "downloaded.bin"

    assert connector.get_file("/tmp/remote.bin", str(target)) is True
    assert target.read_bytes() == remote


def test_run_transaction_re_attaches_each_time():
    client = FakeClient()
    connector = make_connector(client)
    connector.run_shell_command(StringCommand("true"))
    connector.run_shell_command(StringCommand("true"))
    assert [call["action"] for call in client.calls].count("attach") == 2
