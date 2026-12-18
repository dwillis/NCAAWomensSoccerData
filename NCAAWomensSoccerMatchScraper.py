"""Backward-compatible wrapper for women's game downloads.

Prefer: uv run ncaa-soccer games -s 2026 --gender W
"""

import sys

from ncaa_soccer.legacy import run

if __name__ == "__main__":
    run("games", "W", sys.argv[1:])
