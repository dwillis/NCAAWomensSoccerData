from datetime import date

from ncaa_soccer.config import (
    URLBuilder,
    current_season,
    normalize_gender,
    normalize_season,
    resolve_game_data_dir,
    roster_db_path,
    rosters_path,
    season_label,
    seed_path,
)


def test_normalize_season_accepts_fall_and_academic_forms():
    assert normalize_season("2026") == "2026"
    assert normalize_season("2026-27") == "2026"
    assert normalize_season(2025) == "2025"
    assert season_label("2026") == "2026-27"


def test_current_season_uses_the_fall_boundary():
    assert current_season(date(2026, 8, 1)) == "2026"
    assert current_season(date(2026, 5, 1)) == "2025"


def test_normalize_gender_accepts_short_and_long_forms():
    assert normalize_gender("W") == "womens"
    assert normalize_gender("women's") == "womens"
    assert normalize_gender("M") == "mens"
    assert normalize_gender("men") == "mens"


def test_paths_include_the_gender():
    assert seed_path("W").name == "seed_womens.csv"
    assert seed_path("M").name == "seed_mens.csv"
    assert roster_db_path("W").name == "rosters_womens.db"
    assert rosters_path("W", "2026").name == "rosters_womens_2026.csv"
    assert rosters_path("M", "2026", "_team_23").name == "rosters_mens_2026_team_23.csv"


def test_game_data_dir_defaults_to_a_gender_subdirectory(tmp_path):
    assert resolve_game_data_dir("W").name == "womens"
    assert resolve_game_data_dir("M").name == "mens"
    assert resolve_game_data_dir("W", tmp_path) == tmp_path


def test_url_builder_cleans_index_bases():
    assert URLBuilder.clean_base("https://example.com/sports/msoc/index/") == (
        "https://example.com/sports/msoc"
    )


def test_url_builder_variants_are_ordered_and_deduplicated():
    variants = URLBuilder.variants("https://example.com/sports/womens-soccer", "2026")
    assert variants[0] == "https://example.com/sports/womens-soccer/roster/2026"
    assert "https://example.com/sports/womens-soccer/roster/season/2026-27" in variants
    assert len(variants) == len(set(variants))


def test_url_builder_includes_season_before_roster():
    variants = URLBuilder.variants("https://example.com/sports/msoc", "2026")
    assert "https://example.com/sports/msoc/2026-27/roster" in variants
    assert "https://example.com/sports/msoc/2026/roster" in variants
