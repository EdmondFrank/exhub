"""CLI helper: list the tabs ExHub's `webterm` tool can attach to."""

from __future__ import annotations

import argparse
import os
import sys

from .client import WebTermClient, WebTermError

DEFAULT_URL = "http://localhost:9069/webterm/mcp"


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(
        prog="pyinfra-webterm-tabs",
        description="List browser tabs visible to ExHub's webterm tool "
        "(pass a title substring or id as `@webterm/<tab>`).",
    )
    parser.add_argument(
        "--url",
        default=os.environ.get("WEBTERM_URL", DEFAULT_URL),
        help=f"ExHub webterm MCP endpoint (default: {DEFAULT_URL})",
    )
    args = parser.parse_args(argv)

    try:
        text = WebTermClient(args.url).call("tabs")
    except WebTermError as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 1

    print(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
