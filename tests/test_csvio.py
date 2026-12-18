import csv

from ncaa_soccer.csvio import normalize_row, write_entities
from ncaa_soccer.models import Player


def test_write_entities_uses_the_roster_schema(tmp_path):
    player = Player(
        team_id=23, team="American", season="2026", division="I",
        jersey="7", name="Jane Doe", position="M", height="5-7",
        year="Junior", hometown="Media, Pa.", high_school="Penncrest",
        url="https://example.com/player",
    )
    output = tmp_path / "rosters.csv"

    assert write_entities([player], "player", output)

    with output.open(newline="") as handle:
        rows = list(csv.DictReader(handle))
    assert rows[0]["team_id"] == "23"
    assert rows[0]["academic_year"] == "Junior"
    assert rows[0]["position"] == "M"
    assert rows[0]["name"] == "Jane Doe"


def test_write_entities_does_nothing_for_no_players(tmp_path):
    assert not write_entities([], "player", tmp_path / "rosters.csv")


def test_normalize_row_cleans_field_labels():
    player = Player(team_id=1, team="X", season="2026", hometown="Hometown: Media, Pa.")
    assert normalize_row(player)["hometown"] == "Media, Pa."
