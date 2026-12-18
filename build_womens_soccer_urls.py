"""Backward-compatible wrapper for the women's team directory.

Prefer: uv run ncaa-soccer teams sync -s 2026 --gender W
"""

import sys

from ncaa_soccer.cli import main


def _season_args(args):
    if args and not args[0].startswith("-"):
        return ["-s", args[0], *args[1:]]
    return args


if __name__ == "__main__":
    raise SystemExit(main([
        "teams", "sync", "--gender", "W", *_season_args(sys.argv[1:]),
    ]))
