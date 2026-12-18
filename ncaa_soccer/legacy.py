"""Argument translation for the historical top-level scraper scripts.

The old scripts took ``SEASON [LIMIT]`` positionally. The wrappers keep that
form while dispatching to the package CLI.
"""

from __future__ import annotations

import sys

from ncaa_soccer.cli import main


def legacy_args(command: str, gender: str, argv) -> list[str]:
    args = list(argv)
    translated = [command, "--gender", gender]
    if args and not args[0].startswith("-"):
        translated += ["-s", args.pop(0)]
    if args and not args[0].startswith("-") and args[0].isdigit():
        translated += ["--limit", args.pop(0)]
    return translated + args


def run(command: str, gender: str, argv=None) -> None:
    raise SystemExit(main(legacy_args(command, gender, sys.argv[1:] if argv is None else argv)))
