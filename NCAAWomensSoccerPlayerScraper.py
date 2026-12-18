"""Backward-compatible wrapper for women's roster scraping.

Prefer: uv run ncaa-soccer scrape -s 2026 --gender W
"""

import sys

from ncaa_soccer.legacy import run

if __name__ == "__main__":
    run("scrape", "W", sys.argv[1:])
