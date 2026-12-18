import csv

from ncaa_soccer import teams
from ncaa_soccer.cli import build_parser, main
from ncaa_soccer.config import normalize_season
from ncaa_soccer.legacy import legacy_args


def test_parser_has_the_team_site_commands():
    parser = build_parser()
    commands = parser._subparsers._group_actions[0].choices
    for command in ("teams", "list-teams", "scrape", "games", "export", "query"):
        assert command in commands


def test_scrape_accepts_an_academic_season_alias_and_team():
    args = build_parser().parse_args(["scrape", "-s", "2026-27", "--team", "23"])
    assert args.command == "scrape"
    assert normalize_season(args.season) == "2026"
    assert args.teams == [23]
    assert args.gender == "W"


def test_games_accepts_skip_existing_and_gender():
    args = build_parser().parse_args(["games", "-s", "2026", "--gender", "M", "--skip-existing"])
    assert args.command == "games"
    assert args.skip_existing
    assert args.gender == "M"


def test_teams_verify_accepts_a_fetch_mode():
    args = build_parser().parse_args([
        "teams", "verify", "-s", "2026", "--gender", "M", "--fetch", "browser",
    ])
    assert args.action == "verify"
    assert args.fetch == "browser"


def test_legacy_args_translate_season_and_limit():
    assert legacy_args("scrape", "W", ["2026", "10", "--headless"]) == [
        "scrape", "--gender", "W", "-s", "2026", "--limit", "10", "--headless",
    ]


def test_teams_sync_creates_a_gendered_directory(tmp_path):
    seed = tmp_path / "seed.csv"
    with seed.open("w", newline="") as handle:
        writer = csv.writer(handle)
        writer.writerow(["ncaa_id", "team", "url", "division", "conference", "stats_name"])
        writer.writerow([
            "23", "American", "https://aueagles.com/sports/womens-soccer", "I", "Patriot",
            "American Eagles",
        ])
    teams_file = tmp_path / "teams.json"

    result = main([
        "teams", "sync", "-s", "2026", "--gender", "W",
        "--seed-file", str(seed), "--teams-file", str(teams_file),
    ])

    assert result == 0
    data = teams.load(teams_file)
    assert len(data) == 1
    assert data[0]["gender"] == "womens"
    assert data[0]["url"] == "https://aueagles.com/sports/womens-soccer"
    assert data[0]["memberships"]["2026"]["conference"] == "Patriot"
    assert (tmp_path / "teams.csv").exists()
