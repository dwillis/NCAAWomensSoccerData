"""SQLite persistence for scraped rosters (sqlite-utils)."""

from __future__ import annotations

import logging
from datetime import datetime, timezone
from pathlib import Path

from sqlite_utils import Database

from ncaa_soccer.csvio import normalize_row

logger = logging.getLogger(__name__)

TABLE_COLUMNS = {
    "rosters": {
        "team_id": int, "team": str, "season": str, "division": str,
        "jersey": str, "name": str, "position": str, "height": str,
        "academic_year": str, "major": str, "hometown": str,
        "high_school": str, "previous_school": str, "url": str,
        "player_id": str, "scraped_at": str,
    },
}
TABLE_PKS = {"rosters": ["team_id", "season", "name"]}


def _utc_now() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _ensure_schema(db: Database):
    for table, columns in TABLE_COLUMNS.items():
        if table not in db.table_names():
            db[table].create(columns, pk=TABLE_PKS[table])
        db[table].create_index(["season", "team_id"], if_not_exists=True)


def open_db(path) -> Database:
    Path(path).parent.mkdir(parents=True, exist_ok=True)
    db = Database(str(path))
    _ensure_schema(db)
    return db


def upsert_entities(db: Database, entity_type: str, players, season: str,
                    team_state_map=None, scraped_at: str = None) -> int:
    """Refresh rows for every (team_id, season) present in this batch."""
    table = "rosters"
    if not players:
        return 0
    scraped_at = scraped_at or _utc_now()
    columns = TABLE_COLUMNS[table]
    pks = TABLE_PKS[table]
    column_order = list(columns)

    by_team = {}
    for player in players:
        row = normalize_row(player, entity_type, team_state_map)
        row["player_id"] = getattr(player, "player_id", None) or ""
        row["scraped_at"] = scraped_at
        row["season"] = season
        by_team.setdefault(row.get("team_id"), []).append({
            key: row.get(key) for key in columns
        })

    written = 0
    for team_id, rows in by_team.items():
        with db.conn:
            db.execute(
                f'DELETE FROM "{table}" WHERE "team_id" = ? AND "season" = ?',
                [team_id, season],
            )
            db[table].insert_all(rows, pk=pks, replace=True, column_order=column_order)
            written += len(rows)
    return written
