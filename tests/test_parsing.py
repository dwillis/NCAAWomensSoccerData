import pytest
from bs4 import BeautifulSoup

from ncaa_soccer.models import Player
from ncaa_soccer.parsing import (
    FieldExtractors as FE,
    SeasonVerifier,
    normalize_name,
    parse_player_profile,
)


@pytest.mark.parametrize("text,expected", [
    ("5'7\"", "5'7\""),
    ("6-2", "6-2"),
    ("1.88m", "1.88m"),
    ("Height: 5-9", "5-9"),
    ("", ""),
    ("no height here", ""),
    ("2024-25", ""),
])
def test_extract_height(text, expected):
    assert FE.extract_height(text) == expected


@pytest.mark.parametrize("text,expected", [
    ("#12", "12"),
    ("No. 7", "7"),
    ("Jersey Number: 23", "23"),
    ("  5  ", "5"),
    ("", ""),
])
def test_extract_jersey_number(text, expected):
    assert FE.extract_jersey_number(text) == expected


@pytest.mark.parametrize("text,expected", [
    ("GK", "GK"), ("Goalkeeper", "GK"), ("Goalie", "GK"),
    ("D", "D"), ("Defender", "D"), ("CB", "D"), ("Left Back", "D"),
    ("M", "M"), ("Midfielder", "M"), ("CDM", "M"), ("Winger", "F"),
    ("F", "F"), ("Forward", "F"), ("Striker", "F"), ("ST", "F"),
    ("", ""),
])
def test_extract_position(text, expected):
    assert FE.extract_position(text) == expected


def test_normalize_position_handles_slashes():
    assert FE.normalize_position("M/F") == "M/F"
    assert FE.normalize_position("Defender") == "D"


@pytest.mark.parametrize("text,expected", [
    ("Fr.", "Freshman"),
    ("JR", "Junior"),
    ("Sr", "Senior"),
    ("Gr.", "Graduate"),
    ("fr.", "Freshman"),
    ("Fourth", "Senior"),
    ("4", "Senior"),
    ("R-Jr.", "Redshirt Junior"),
    ("Unknown", "Unknown"),
])
def test_normalize_academic_year(text, expected):
    assert FE.normalize_academic_year(text) == expected


def test_clean_field_labels_handles_visible_table_labels():
    assert FE.clean_field_labels("Cl.: 4") == "4"
    assert FE.clean_field_labels("Ht.: 5-7") == "5-7"
    assert FE.clean_field_labels("Pos.: Goalkeeper") == "Goalkeeper"
    assert FE.clean_field_labels(
        "Hometown/Last School: Media, Pa. / Penncrest"
    ) == "Media, Pa. / Penncrest"


@pytest.mark.parametrize("text,expected", [
    ("Doylestown, Pa. / Central Bucks East", ("Doylestown, Pa.", "Central Bucks East")),
    ("Reading, England (Rugby School)", ("Reading, England", "Rugby School")),
    ("Chester, Pa.", ("Chester, Pa.", "")),
    ("", ("", "")),
])
def test_extract_hometown_parts(text, expected):
    assert FE.extract_hometown_parts(text) == expected


@pytest.mark.parametrize("label,expected", [
    ("Position", "position"), ("Pos.", "position"),
    ("Height", "height"), ("Ht.", "height"),
    ("Weight", None),
    ("Class", "year"), ("Academic Year", "year"), ("Yr.", "year"), ("Eligibility", "year"),
    ("Major", "major"),
    ("Hometown", "hometown"),
    ("High School", "high_school"), ("HS", "high_school"),
    ("Last School", "previous_school"), ("Previous School", "previous_school"),
    ("Nickname", None),
])
def test_match_bio_label(label, expected):
    assert FE.match_bio_label(label) == expected


def test_apply_bio_field_only_fills_empty():
    player = Player(team_id=1, team="X", season="2025", position="GK")
    assert FE.apply_bio_field(player, "Position", "Forward") is False
    assert player.position == "GK"


def test_apply_bio_field_splits_hometown_and_high_school():
    player = Player(team_id=1, team="X", season="2025")
    assert FE.apply_bio_field(player, "Hometown", "Media, Pa. / Penncrest") is True
    assert player.hometown == "Media, Pa."
    assert player.high_school == "Penncrest"


def test_high_school_clears_matching_previous_school():
    player = Player(team_id=1, team="X", season="2026", previous_school="Palmyra")
    assert FE.apply_bio_field(player, "High School", " palmyra ") is True
    assert player.high_school == "palmyra"
    assert player.previous_school == ""


@pytest.mark.parametrize("previous,high_school,remaining", [
    ("Woodgrove HS", "Woodgrove HS", ""),
    ("Twin Valley HS / Liberty", "Twin Valley HS", "Liberty"),
    ("Duchesne Academy (UC Davis)", "Duchesne Academy", "UC Davis"),
])
def test_reclassify_explicit_high_school_from_previous(previous, high_school, remaining):
    row = {"high_school": "", "previous_school": previous}
    assert FE.reclassify_high_school_from_previous(row) is True
    assert row["high_school"] == high_school
    assert row["previous_school"] == remaining


def test_normalize_name_ignores_case_and_punctuation():
    assert normalize_name("St. John's") == normalize_name("st johns")
    assert normalize_name("A&M") == normalize_name("A and M")


def test_season_verifier_reads_the_title():
    soup = BeautifulSoup(
        "<html><head><title>2026 Women's Soccer Roster</title></head></html>",
        "html.parser",
    )
    assert SeasonVerifier.verify_season_on_page(soup, "2026")
    assert not SeasonVerifier.verify_season_on_page(soup, "2025")


PROFILE_HTML = """
<div class="sidearm-roster-player-bio">
  <div class="sidearm-roster-player-bio-item">
    <span class="sidearm-roster-player-bio-label">Hometown</span>
    <span class="sidearm-roster-player-bio-value">Media, Pa. / Penncrest</span>
  </div>
  <div class="sidearm-roster-player-bio-item">
    <span class="sidearm-roster-player-bio-label">Academic Year</span>
    <span class="sidearm-roster-player-bio-value">Jr.</span>
  </div>
</div>
"""


def test_parse_player_profile_fills_missing_fields():
    player = Player(team_id=1, team="X", season="2026")
    changed = parse_player_profile(BeautifulSoup(PROFILE_HTML, "html.parser"), player)
    assert changed
    assert player.hometown == "Media, Pa."
    assert player.high_school == "Penncrest"
    assert player.year == "Junior"
