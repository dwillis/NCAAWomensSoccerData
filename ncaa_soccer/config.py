"""Soccer configuration: paths, seasons, sports, and roster URL layouts.

The package scrapes athletics team sites (Sidearm/WMT) rather than the NCAA
statistics site. Season names follow the fall season: ``2026`` means the
2026-27 academic year. ``2026-27`` is accepted as an alias.
"""

from __future__ import annotations

import os
import re
from datetime import date
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
NCAA_DIR = REPO_ROOT / "ncaa"
TEAMS_FILE = NCAA_DIR / "teams/teams.json"
ROSTERS_DIR = NCAA_DIR / "rosters"
GAMES_DIR = NCAA_DIR / "games"
CACHE_DIR = NCAA_DIR / "cache"
GAME_DATA_DIR = REPO_ROOT.parent / "soccer-game-data"

DEFAULT_USER_AGENT = (
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 "
    "(KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"
)

_SEASON_RE = re.compile(r"^(\d{4})(?:\s*[-–]\s*(\d{2}|\d{4}))?$")

GENDER_CONFIGS = {
    "womens": {
        "prefix": "womens",
        "label": "women's",
        "sport_slug": "womens-soccer",
        "sport_aliases": (r"\bwomen[’']?s\s+soccer", r"\bwomens\s+soccer", r"\bwsoc\b"),
        "sport_path": r"/(?:sports?/)?(?:womens?-soccer|women-soccer|w-soccer|wsoc|woso|soccer|soc|sc)(?:/|$)",
        "wmt_label": "women's soccer",
        "wmt_anti_label": "men's",
        "wmt_path": "wsoc",
        "seed_file": NCAA_DIR / "teams/seed_womens.csv",
        "db_path": ROSTERS_DIR / "rosters_womens.db",
        "cli_aliases": {"w", "women", "womens"},
    },
    "mens": {
        "prefix": "mens",
        "label": "men's",
        "sport_slug": "mens-soccer",
        "sport_aliases": (r"\bmen[’']?s\s+soccer", r"\bmens\s+soccer", r"\bmsoc\b"),
        "sport_path": r"/(?:sports?/)?(?:mens?-soccer|men-soccer|m-soccer|msoc|mso|soccer|soc|sc)(?:/|$)",
        "wmt_label": "men's soccer",
        "wmt_anti_label": "women's",
        "wmt_path": "msoc",
        "seed_file": NCAA_DIR / "teams/seed_mens.csv",
        "db_path": ROSTERS_DIR / "rosters_mens.db",
        "cli_aliases": {"m", "men", "mens"},
    },
}


def normalize_gender(value="W") -> str:
    """Return ``womens`` or ``mens`` from a short or long form."""
    key = str(value or "W").strip().lower().replace("'", "")
    for canonical, config in GENDER_CONFIGS.items():
        if key == canonical or key in config["cli_aliases"]:
            return canonical
    raise ValueError(f"Invalid gender: '{value}' - expected 'W' or 'M'")


def gender_config(gender="W") -> dict:
    return GENDER_CONFIGS[normalize_gender(gender)]


def normalize_season(value) -> str:
    """Return the fall year for ``2026`` or ``2026-27``.

    The fall-year form is canonical because soccer team sites label rosters by
    the calendar year the season starts. An academic range is accepted and must
    name consecutive years.
    """
    text = str(value).strip()
    match = _SEASON_RE.fullmatch(text)
    if not match:
        raise ValueError(
            f"Invalid season: '{value}' - expected 'YYYY' or 'YYYY-YY' "
            "(e.g., '2026' or '2026-27')"
        )
    start = int(match.group(1))
    if match.group(2):
        end_text = match.group(2)
        end = int(end_text) if len(end_text) == 4 else (start // 100) * 100 + int(end_text)
        if end <= start:
            end += 100
        if end != start + 1:
            raise ValueError(
                f"Invalid season: '{value}' - years must be consecutive "
                "(e.g., '2026-27')"
            )
    if not 1900 <= start <= 2200:
        raise ValueError(f"Invalid season year: {start}")
    return str(start)


def validate_season(season) -> str:
    """Validate and return the canonical fall year."""
    return normalize_season(season)


def season_label(season) -> str:
    """``2026`` -> ``2026-27``."""
    year = int(normalize_season(season))
    return f"{year}-{(year + 1) % 100:02d}"


def academic_end_year(season) -> int:
    """WMT labels seasons by the end year (fall 2026 -> 2027)."""
    return int(normalize_season(season)) + 1


def season_window(season):
    """July 1 through June 30 of the academic year."""
    year = int(normalize_season(season))
    return date(year, 7, 1), date(year + 1, 6, 30)


def current_season(today: date | None = None) -> str:
    """The fall season currently in progress or most recently completed."""
    today = today or date.today()
    return str(today.year if today.month >= 7 else today.year - 1)


def season_forms(season) -> set[str]:
    """Text forms that confirm a season in page headings."""
    year = int(normalize_season(season))
    return {
        str(year),
        f"{year}-{(year + 1) % 100:02d}",
        f"{year}-{year + 1}",
        f"{year - 1}-{year % 100:02d}",
        f"{year - 1}-{year}",
    }


def seed_path(gender="W") -> Path:
    return gender_config(gender)["seed_file"]


def roster_db_path(gender="W") -> Path:
    return gender_config(gender)["db_path"]


def rosters_path(gender="W", season=None, suffix: str = "", base=None) -> Path:
    """Roster CSV for a gender and season, with an optional per-team suffix."""
    year = normalize_season(season or current_season())
    directory = Path(base or ROSTERS_DIR)
    return directory / f"rosters_{normalize_gender(gender)}_{year}{suffix}.csv"


def games_report_path(gender="W", season=None) -> Path:
    year = normalize_season(season or current_season())
    return GAMES_DIR / f"games_{normalize_gender(gender)}_{year}.report.json"


def resolve_output_dir(gender="W", out_dir=None) -> Path:
    return Path(out_dir or os.environ.get("NCAA_SOCCER_OUTPUT_DIR") or ROSTERS_DIR)


def resolve_game_data_dir(gender="W", data_dir=None) -> Path:
    """Resolve the game JSON directory.

    Order: ``--data-dir``, ``$NCAA_SOCCER_GAME_DATA_DIR``, then
    ``../soccer-game-data/<gender>``.
    """
    if data_dir:
        return Path(data_dir)
    configured = os.environ.get("NCAA_SOCCER_GAME_DATA_DIR")
    if configured:
        return Path(configured)
    return GAME_DATA_DIR / normalize_gender(gender)


class URLBuilder:
    """Build soccer roster URLs for the layouts team sites use."""

    @staticmethod
    def clean_base(base_url: str) -> str:
        base = (base_url or "").rstrip("/")
        return re.sub(r"/index$", "", base)

    @staticmethod
    def build_url(base_url: str, season: str, url_format: str = "default") -> str:
        base = URLBuilder.clean_base(base_url)
        year = int(normalize_season(season))
        label = season_label(year)
        formats = {
            "default": f"{base}/roster/{year}",
            "season_path": f"{base}/roster/season/{label}",
            "season_path_year": f"{base}/roster/season/{year}",
            "label_path": f"{base}/roster/{label}",
            "bare": f"{base}/roster",
            "legacy": f"{base}/roster.aspx",
            "season_before_roster": f"{base}/{label}/roster",
            "season_before_roster_year": f"{base}/{year}/roster",
        }
        if url_format not in formats:
            raise ValueError(f"Unsupported URL format: {url_format}")
        return formats[url_format]

    @staticmethod
    def variants(base_url: str, season: str) -> list[str]:
        """Ordered roster URL candidates, deduplicated."""
        ordered = [
            "default",
            "season_path",
            "season_path_year",
            "label_path",
            "bare",
            "legacy",
            "season_before_roster",
            "season_before_roster_year",
        ]
        return list(dict.fromkeys(
            URLBuilder.build_url(base_url, season, fmt) for fmt in ordered
        ))


ENTITY_CONFIGS = {
    "player": {
        "output_fields": [
            "team_id", "team", "season", "division", "jersey", "name", "position",
            "height", "academic_year", "major", "hometown", "high_school",
            "previous_school", "url",
        ],
        "csv_prefix": "rosters",
        "entity_label": "players",
    }
}


class TeamConfig:
    """Team-specific scraper settings loaded from the directory."""

    TEAMS: dict[tuple[str, int], dict] = {}

    @classmethod
    def configure(cls, teams):
        cls.TEAMS = {
            (normalize_gender(t.get("gender", "womens")), int(t["ncaa_id"])):
                dict(t.get("scraper", {}))
            for t in teams
        }

    @classmethod
    def get_config(cls, gender, team_id) -> dict:
        key = (normalize_gender(gender), int(team_id))
        return {"type": "auto", "url_format": "default", **cls.TEAMS.get(key, {})}


def slugify(team) -> str:
    """Directory slug, e.g. ``23-american``."""
    name = team["team"].lower()
    for char in (" ", ".", ",", "'", ")", "("):
        name = name.replace(char, "-" if char == " " else "")
    name = re.sub(r"-+", "-", name).strip("-")
    return f"{team['ncaa_id']}-{name}"
