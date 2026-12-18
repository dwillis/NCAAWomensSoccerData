import csv

from bs4 import BeautifulSoup

from ncaa_soccer import teams
from ncaa_soccer.teams import detect_scraper, page_matches, select, sync_seed

WOMENS_HTML = """
<html><head><title>2026 Women's Soccer Roster - Example University</title></head>
<body><ul><li class="sidearm-roster-player">
  <span class="sidearm-roster-player-jersey-number">7</span>
  <h3><a href="/roster/jane">Jane Doe</a></h3>
</li></ul></body></html>
"""

MENS_HTML = """
<html><head><title>2026 Men's Soccer Roster - Example University</title></head>
<body><ul><li class="sidearm-roster-player"></li></ul></body></html>
"""

BASKETBALL_HTML = """
<html><head><title>2026-27 Men's Basketball Roster</title></head>
<body><h1>Men's Basketball Roster</h1></body></html>
"""

FUTURE_ROSTER_HTML = """
<html><head><title>Soccer 2027 Spring Roster - Example University</title></head>
<body><ul><li class="sidearm-roster-player">
  <span class="sidearm-roster-player-jersey-number">7</span>
  <h3><a href="/roster/jane">Jane Doe</a></h3>
</li></ul></body></html>
"""


def test_page_matches_the_requested_gender_and_season():
    assert page_matches(
        WOMENS_HTML, "2026", "https://example.com/sports/womens-soccer/roster/2026",
        gender="W",
    )
    assert not page_matches(
        WOMENS_HTML, "2026", "https://example.com/sports/womens-soccer/roster/2026",
        gender="M",
    )
    assert page_matches(
        MENS_HTML, "2026", "https://example.com/sports/mens-soccer/roster/2026",
        gender="M",
    )
    assert not page_matches(
        BASKETBALL_HTML, "2026", "https://example.com/sports/mens-basketball/roster/2026",
        gender="M",
    )


def test_bare_roster_page_does_not_verify_a_different_season():
    assert not page_matches(
        FUTURE_ROSTER_HTML, "2026", "https://example.com/sports/soccer/roster",
        gender="W",
    )


def test_detect_scraper_layouts():
    assert detect_scraper(BeautifulSoup(WOMENS_HTML, "html.parser"))["type"] == "standard"


def test_sync_seed_preserves_verifications_and_the_other_gender(tmp_path):
    seed = tmp_path / "seed_womens.csv"
    with seed.open("w", newline="") as handle:
        writer = csv.writer(handle)
        writer.writerow(["ncaa_id", "team", "url", "division", "conference", "stats_name"])
        writer.writerow([
            "23", "American", "https://aueagles.com/sports/womens-soccer", "I", "Patriot",
            "American Eagles",
        ])
    existing = [
        {
            "ncaa_id": 23, "gender": "womens", "team": "American",
            "url": "https://aueagles.com/sports/womens-soccer",
            "status": "verified",
            "verifications": {
                "2026": {
                    "roster_url": "https://aueagles.com/sports/womens-soccer/roster/2026",
                },
            },
        },
        {
            "ncaa_id": 23, "gender": "mens", "team": "American",
            "url": "https://aueagles.com/sports/mens-soccer",
        },
    ]

    result, count = sync_seed(existing, "2026", "W", seed)

    assert count == 1
    assert len(result) == 2
    womens = next(team for team in result if team["gender"] == "womens")
    mens = next(team for team in result if team["gender"] == "mens")
    assert womens["status"] == "verified"
    assert "2026" in womens["verifications"]
    assert womens["memberships"]["2026"]["conference"] == "Patriot"
    assert "American Eagles" in womens["aliases"]
    assert mens["url"] == "https://aueagles.com/sports/mens-soccer"
    assert "memberships" not in mens


def test_select_filters_gender_division_and_verified():
    data = [
        {
            "ncaa_id": 1, "gender": "womens", "team": "A",
            "memberships": {"2026": {"division": "I"}},
            "verifications": {"2026": {"roster_url": "u"}},
        },
        {
            "ncaa_id": 1, "gender": "mens", "team": "A",
            "memberships": {"2026": {"division": "I"}},
        },
        {
            "ncaa_id": 2, "gender": "womens", "team": "B",
            "memberships": {"2026": {"division": "II"}},
        },
    ]
    assert [team["gender"] for team in select(data, "W", season="2026")] == ["womens", "womens"]
    assert [team["gender"] for team in select(data, "M", season="2026")] == ["mens"]
    assert [team["ncaa_id"] for team in select(data, "W", division="I", season="2026")] == [1]
    assert [team["ncaa_id"] for team in select(data, "W", season="2026", verified=True)] == [1]


def test_load_returns_an_empty_directory_when_the_file_is_missing(tmp_path):
    assert teams.load(tmp_path / "missing.json") == []


def test_verify_uses_a_fetch_callable(tmp_path, monkeypatch):
    monkeypatch.setattr(teams, "CACHE_DIR", tmp_path)
    target = "https://example.com/sports/msoc/2026-27/roster"

    def fetch(url):
        if url == target:
            return 200, MENS_HTML, url
        return 404, "", url

    team = {
        "ncaa_id": 1, "gender": "mens", "team": "Example University",
        "url": "https://example.com/sports/msoc",
    }
    result = teams.verify(team, "2026", fetch=fetch)

    assert result["status"] == "verified"
    assert result["roster_url"] == target
    assert result["verifications"]["2026"]["scraper"]["type"] == "standard"
