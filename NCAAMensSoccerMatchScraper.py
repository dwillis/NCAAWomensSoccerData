"""Backward-compatible wrapper for men's game downloads.

Prefer: uv run ncaa-soccer games -s 2026 --gender M
"""

import sys

from ncaa_soccer.legacy import run

if __name__ == "__main__":
    run("games", "M", sys.argv[1:])
