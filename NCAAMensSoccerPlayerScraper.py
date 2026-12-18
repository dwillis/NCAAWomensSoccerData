"""Backward-compatible wrapper for men's roster scraping.

Prefer: uv run ncaa-soccer scrape -s 2026 --gender M
"""

import sys

from ncaa_soccer.legacy import run

if __name__ == "__main__":
    run("scrape", "M", sys.argv[1:])
