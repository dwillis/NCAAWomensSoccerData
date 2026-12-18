from ncaa_soccer.models import Player
from ncaa_soccer.rosters import StandardScraper

CLASSIC_HTML = """
<html><head><title>2026 Women's Soccer Roster - Example University</title></head>
<body><ul>
  <li class="sidearm-roster-player">
    <span class="sidearm-roster-player-jersey-number">7</span>
    <h3><a href="/sports/womens-soccer/roster/jane-doe/1">Jane Doe</a></h3>
    <span class="sidearm-roster-player-position">M</span>
    <span class="sidearm-roster-player-academic-year">Jr</span>
    <span class="sidearm-roster-player-hometown">Media, Pa. / Penncrest</span>
    <span class="sidearm-roster-player-height">5-7</span>
  </li>
</ul></body></html>
"""

PERSON_CARD_HTML = """
<html><head><title>2026 Men's Soccer Roster - Example University</title></head>
<body>
  <div class="s-person-card">
    <a href="/sports/mens-soccer/roster/samuel-terranova/1">Jersey Number 1</a>
    <div class="s-stamp__text"><span class="sr-only">Jersey Number</span>1</div>
    <h3>Samuel Terranova</h3>
    <div><span class="sr-only">Position</span>GK</div>
    <div><span class="sr-only">Academic Year</span>Sr.</div>
    <div><span class="sr-only">Height</span>6' 1''</div>
    <div><span class="sr-only">Hometown</span>Fayetteville, N.C.</div>
    <div><span class="sr-only">Last School</span>North Carolina FC</div>
  </div>
</body></html>
"""

TABLE_HTML = """
<html><head><title>2026 Women's Soccer Roster - Example University</title></head>
<body>
  <table class="sidearm-table">
    <thead><tr>
      <th>#</th><th>Name</th><th>Pos</th><th>Ht</th><th>Class</th><th>Hometown</th>
    </tr></thead>
    <tbody><tr>
      <td>7</td><td><a href="/roster/jane-doe">Jane Doe</a></td>
      <td>M</td><td>5-7</td><td>Jr</td><td>Media, Pa.</td>
    </tr></tbody>
  </table>
</body></html>
"""

ROSTER_CARD_HTML = """
<html><head><title>2026 Soccer Roster - Example University</title></head>
<body>
  <div class="roster-card">
    <a class="roster-card__image-wrapper" href="/sports/soccer/roster/player/phoebe-carver">
      <img alt="Phoebe Carver"/>
    </a>
    <div class="roster-card__body">
      <div class="roster-card__heading">
        <h3 class="roster-card__title">
          <a class="roster-card__title-link" href="/sports/soccer/roster/player/phoebe-carver">
            Phoebe Carver
          </a>
        </h3>
        <strong class="roster-card__jersey-number">#1</strong>
      </div>
      <div class="roster-card__info">
        <strong class="roster-card__position">Goalkeeper</strong>
        <div class="roster-player-card-profile-field">
          <strong class="roster-player-card-profile-field__value">5′11″</strong>
          <strong class="roster-player-card-profile-field__value">Senior</strong>
        </div>
      </div>
    </div>
  </div>
</body></html>
"""

ROSTER_TABLE_HTML = """
<html><head><title>2026 Soccer Roster - Example University</title></head>
<body>
  <table>
    <thead><tr>
      <th>Number Jersey Number</th><th>Name</th><th>Position</th><th>Height</th>
      <th>Class</th><th>Hometown</th><th>High School</th><th>Previous School</th>
    </tr></thead>
    <tbody><tr>
      <td><span>0</span></td>
      <th><div class="roster-table-cell-name">
        <a class="table__roster-name" href="/sports/soc/roster/player/aubrey-haesche">
          <span>Aubrey Haesche</span>
        </a>
      </div></th>
      <td><span>Goalkeeper</span></td><td><span>5-7</span></td>
      <td><span>Sophomore</span></td><td><span>New City, N.Y.</span></td>
      <td><span>Albertus Magnus</span></td><td><span>Holy Cross</span></td>
    </tr></tbody>
  </table>
</body></html>
"""

GENERIC_TABLE_HTML = """
<html><head><title>2026 Women's Soccer Roster - Example University</title></head>
<body>
  <div class="roster-view">
    <table class="table table-bordered" data-sortby="">
      <thead><tr>
        <th>No.</th><th>Name</th><th>Pos.</th><th>Cl.</th><th>Ht.</th>
        <th>Hometown/Last School</th>
      </tr></thead>
      <tbody><tr>
        <td>1</td>
        <th><a href="/sports/wsoc/roster/jane-doe">Jane Doe</a></th>
        <td>Pos.: GK</td><td>Cl.: 4</td><td>Ht.: 5-7</td>
        <td>Hometown/Last School: Media, Pa. / Penncrest</td>
      </tr></tbody>
    </table>
  </div>
</body></html>
"""

PROFILE_HTML = """
<div class="sidearm-roster-player-bio">
  <div class="sidearm-roster-player-bio-item">
    <span class="sidearm-roster-player-bio-label">Hometown</span>
    <span class="sidearm-roster-player-bio-value">Media, Pa. / Penncrest</span>
  </div>
  <div class="sidearm-roster-player-bio-item">
    <span class="sidearm-roster-player-bio-label">Position</span>
    <span class="sidearm-roster-player-bio-value">Midfielder</span>
  </div>
</div>
"""


class DummyFetcher:
    def __init__(self, responses):
        self.responses = responses
        self.requests = []

    def fetch_many(self, items, wait_selector=None, wait_ms=None, concurrency=None):
        self.requests.extend(items)
        if isinstance(self.responses, dict):
            return [self.responses[url] for url, _referer in items]
        return [self.responses for _ in items]

    def close(self):
        pass


def team(gender="womens", team_id=1, url="https://example.com/sports/womens-soccer"):
    return {
        "ncaa_id": team_id,
        "gender": gender,
        "team": "Example University",
        "url": url,
        "division": "I",
    }


def parse(html, gender="womens"):
    scraper = StandardScraper(fetcher=DummyFetcher([]))
    return scraper._parse_roster_result(team(gender), "2026", "I", 200, html)


def test_classic_sidearm_layout():
    result = parse(CLASSIC_HTML)
    assert result.status == "ok"
    assert len(result.players) == 1
    player = result.players[0]
    assert player.name == "Jane Doe"
    assert player.jersey == "7"
    assert player.position == "M"
    assert player.year == "Junior"
    assert player.height == "5-7"
    assert player.hometown == "Media, Pa."
    assert player.high_school == "Penncrest"
    assert player.url == "https://example.com/sports/womens-soccer/roster/jane-doe/1"


def test_modern_person_card_layout():
    result = parse(PERSON_CARD_HTML, gender="mens")
    assert result.status == "ok"
    player = result.players[0]
    assert player.name == "Samuel Terranova"
    assert player.jersey == "1"
    assert player.position == "GK"
    assert player.year == "Senior"
    assert player.height == "6' 1''"
    assert player.hometown == "Fayetteville, N.C."
    assert player.previous_school == "North Carolina FC"


def test_table_layout():
    result = parse(TABLE_HTML)
    assert result.status == "ok"
    player = result.players[0]
    assert player.name == "Jane Doe"
    assert player.jersey == "7"
    assert player.position == "M"
    assert player.year == "Junior"
    assert player.hometown == "Media, Pa."


def test_roster_card_layout():
    result = parse(ROSTER_CARD_HTML)
    assert result.status == "ok"
    player = result.players[0]
    assert player.name == "Phoebe Carver"
    assert player.jersey == "1"
    assert player.position == "GK"
    assert player.height == "5′11″"
    assert player.year == "Senior"


def test_roster_table_layout():
    result = parse(ROSTER_TABLE_HTML)
    assert result.status == "ok"
    player = result.players[0]
    assert player.name == "Aubrey Haesche"
    assert player.jersey == "0"
    assert player.position == "GK"
    assert player.height == "5-7"
    assert player.year == "Sophomore"
    assert player.previous_school == "Holy Cross"


def test_generic_table_layout():
    result = parse(GENERIC_TABLE_HTML)
    assert result.status == "ok"
    player = result.players[0]
    assert player.name == "Jane Doe"
    assert player.jersey == "1"
    assert player.position == "GK"
    assert player.height == "5-7"
    assert player.year == "Senior"
    assert player.hometown == "Media, Pa."
    assert player.high_school == "Penncrest"


def test_empty_page_is_reported_as_empty():
    result = parse("<html><body>No roster</body></html>")
    assert result.status == "empty"
    assert result.players == []


def test_enrich_profiles_fills_missing_fields():
    player = Player(
        team_id=1, team="Example", season="2026", name="Jane Doe",
        url="https://example.com/sports/womens-soccer/roster/jane-doe/1",
    )
    fetcher = DummyFetcher((200, PROFILE_HTML))
    scraper = StandardScraper(fetcher=fetcher, profiles_mode="missing")
    scraper.enrich_profiles([player])

    assert fetcher.requests
    assert player.hometown == "Media, Pa."
    assert player.high_school == "Penncrest"
    assert player.position == "M"


def test_enrich_profiles_never_mode_does_not_fetch():
    player = Player(team_id=1, team="Example", season="2026", name="Jane Doe",
                    url="https://example.com/player")
    fetcher = DummyFetcher((200, PROFILE_HTML))
    StandardScraper(fetcher=fetcher, profiles_mode="never").enrich_profiles([player])
    assert fetcher.requests == []


class VariantFetcher:
    def __init__(self, responses):
        self.responses = responses
        self.urls = []

    def fetch_many(self, items, wait_selector=None, wait_ms=None, concurrency=None):
        results = []
        for url, _referer in items:
            self.urls.append(url)
            results.append(self.responses.get(url, (404, None)))
        return results

    def close(self):
        pass


def test_scrape_rosters_retries_404s_through_the_url_variants():
    base = "https://example.com/sports/womens-soccer"
    fallback = f"{base}/roster/season/2026-27"
    fetcher = VariantFetcher({fallback: (200, CLASSIC_HTML)})
    scraper = StandardScraper(fetcher=fetcher)

    result = scraper.scrape_rosters([team()], "2026")[0]

    assert result.status == "ok"
    assert len(result.players) == 1
    assert fetcher.urls[0] == f"{base}/roster/2026"
    assert fallback in fetcher.urls
