import pytest

from ncaa_soccer.games import valid_game_payload

TEAM = {
    "ncaa_id": 1,
    "gender": "womens",
    "team": "Example",
    "stats_name": "Example University",
    "aliases": ["Example", "Example University"],
}


def sidearm_payload(**overrides):
    game = {
        "Type": "SoccerGame",
        "PeriodsRegulation": "2",
        "Date": "10/05/2026",
        "HomeTeam": {"Name": "Example University"},
        "VisitingTeam": {"Name": "Visitor"},
    }
    game.update(overrides)
    return {"Game": game}


def wmt_payload(**overrides):
    data = {
        "season_academic_year": 2027,
        "periods_regulation": 2,
        "competitors": [{"schoolId": 1}, {"schoolId": 2}],
    }
    data.update(overrides)
    return {"data": data}


def test_sidearm_soccer_payload_is_accepted():
    assert valid_game_payload(sidearm_payload(), TEAM, "2026")


@pytest.mark.parametrize("overrides", [
    {"Type": "FieldHockeyGame"},
    {"Type": "BasketballGame"},
    {"PeriodsRegulation": "4"},
    {"Date": "06/01/2026"},
    {"Date": "not a date"},
    {"HomeTeam": {"Name": "Someone Else"}, "VisitingTeam": {"Name": "Other"}},
])
def test_sidearm_payload_rejections(overrides):
    assert not valid_game_payload(sidearm_payload(**overrides), TEAM, "2026")


def test_wmt_soccer_payload_is_accepted():
    assert valid_game_payload(wmt_payload(), TEAM, "2026")


@pytest.mark.parametrize("overrides", [
    {"season_academic_year": 2026},
    {"periods_regulation": 4},
    {"competitors": [{"schoolId": 99}]},
])
def test_wmt_payload_rejections(overrides):
    assert not valid_game_payload(wmt_payload(**overrides), TEAM, "2026")


def test_wmt_payload_without_periods_is_accepted_when_school_matches():
    payload = wmt_payload()
    payload["data"].pop("periods_regulation")
    assert valid_game_payload(payload, TEAM, "2026")


def test_non_dict_payload_is_rejected():
    assert not valid_game_payload(None, TEAM, "2026")
    assert not valid_game_payload([], TEAM, "2026")


def test_parenthetical_names_are_also_accepted():
    team = {
        "ncaa_id": 620, "gender": "mens", "team": "St. Thomas (MN)",
        "stats_name": "St. Thomas (MN)", "aliases": ["St. Thomas (MN)"],
    }
    payload = sidearm_payload(
        HomeTeam={"Name": "St. Thomas"}, VisitingTeam={"Name": "Visitor"}
    )
    assert valid_game_payload(payload, team, "2026")


def test_wmt_payload_can_match_by_competitor_name():
    team = {
        "ncaa_id": 620, "gender": "mens", "team": "St. Thomas (MN)",
        "stats_name": "St. Thomas (MN)", "aliases": ["St. Thomas (MN)"],
    }
    payload = wmt_payload(competitors=[{"schoolId": 99, "name": "St. Thomas"}])
    assert valid_game_payload(payload, team, "2026")
