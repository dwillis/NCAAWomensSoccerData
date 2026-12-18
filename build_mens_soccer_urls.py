"""Backward-compatible wrapper for the men's team directory.

Prefer: uv run ncaa-soccer teams sync -s 2026 --gender M
"""

import sys

from ncaa_soccer.cli import main


def _season_args(args):
    if args and not args[0].startswith("-"):
        return ["-s", args[0], *args[1:]]
    return args


if __name__ == "__main__":
    raise SystemExit(main([
        "teams", "sync", "--gender", "M", *_season_args(sys.argv[1:]),
    ]))
