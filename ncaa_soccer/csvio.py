"""CSV output for scraped rosters."""

from __future__ import annotations

import csv
import logging
from pathlib import Path

from ncaa_soccer.config import ENTITY_CONFIGS
from ncaa_soccer.parsing import FieldExtractors

logger = logging.getLogger(__name__)


def normalize_row(player, entity_type="player", team_state_map=None):
    data = player.to_dict() if hasattr(player, "to_dict") else dict(player)
    for field in (
        "name", "hometown", "high_school", "previous_school", "academic_year",
        "position", "height", "major", "jersey", "division",
    ):
        data[field] = FieldExtractors.clean_field_labels(data.get(field, ""))
    return data


def write_entities(players, entity_type, output_file, team_state_map=None):
    if not players:
        logger.warning("No players to save")
        return False
    Path(output_file).parent.mkdir(parents=True, exist_ok=True)
    fieldnames = ENTITY_CONFIGS[entity_type]["output_fields"]
    with open(output_file, "w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=fieldnames, extrasaction="ignore")
        writer.writeheader()
        for player in players:
            writer.writerow(normalize_row(player, entity_type, team_state_map))
    logger.info("Saved %s players to %s", len(players), output_file)
    return True
