# Development Guide

## Package layout

| Path | Purpose |
| --- | --- |
| `ncaa_soccer/cli.py` | Argument parser and command dispatch. |
| `ncaa_soccer/config.py` | Paths, seasons, gender configs, roster URL builder, entity fields. |
| `ncaa_soccer/models.py` | `Player` and `TeamResult` data structures. |
| `ncaa_soccer/parsing.py` | Field extractors, bio-label matching, profile parsing, season checks. |
| `ncaa_soccer/browser.py` | Requests/cloudscraper and Playwright fetchers. |
| `ncaa_soccer/rosters.py` | Roster layout parsers and profile enrichment. |
| `ncaa_soccer/teams.py` | Directory load/save, seed merge, team-site verification. |
| `ncaa_soccer/games.py` | Sidearm/WMT game discovery, validation, and JSON downloads. |
| `ncaa_soccer/csvio.py` | Roster CSV writing. |
| `ncaa_soccer/db.py` | Optional SQLite persistence. |
| `tests/` | Network-free unit tests. |

The root scripts (`generate_team_urls.py`, `NCAA*Soccer*Scraper.py`,
`build_*_soccer_urls.py`) are thin wrappers that prepend a CLI subcommand.

## Data flow

1. `teams sync` merges `ncaa/teams/seed_womens.csv` or `seed_mens.csv` into
   `ncaa/teams/teams.json`.
2. `teams verify` tries roster URL layouts and records a `verifications[season]`
   block with the confirmed URL and scraper type.
3. `scrape` reads verified URLs (or discovers from the base URL), parses the
   roster, optionally enriches missing bio fields, and writes
   `ncaa/rosters/rosters_<gender>_<season>.csv`.
4. `games` discovers game ids through WMT or Sidearm and writes raw JSON under
   the game data directory.

## Seasons and genders

`config.normalize_season()` accepts `2026` and `2026-27` and returns the fall
year `2026`. All stored paths, membership keys, and URLs use the fall year.
`season_label()` returns the academic-year form used by some roster URLs;
`academic_end_year()` returns the WMT season year (fall 2026 -> 2027).

Every directory entry has a `gender` (`womens` or `mens`), and the pair
`(gender, ncaa_id)` is unique. `config.GENDER_CONFIGS` supplies the CSV prefix,
seed file, sport path and label patterns, and WMT labels.

## Team directory

`ncaa/teams/teams.json` is the maintained directory; `teams.csv` is generated
beside it. Each team records its NCAA institution ID, gender, athletics base
URL, division, conference, site display name, aliases, season membership, and a
`verifications[season]` block with the confirmed roster URL and scraper layout.

`ncaa/teams/seed_womens.csv` (338 Division I programs) and `seed_mens.csv`
(211 Division I programs) are the reviewed seeds. The women's seed is matched
to the NCAA school list by school name because the team-site source uses a
different ID sequence; the men's seed uses the team-site IDs directly.
`teams sync` merges a seed without discarding existing verification data.

## Roster layouts

`StandardScraper._extract_players()` dispatches in this order:

1. classic `li.sidearm-roster-player`
2. `li.roster-list-item`
3. `li.player-list-item`
4. `.roster-card-item`
5. `.roster-card`
6. `.s-person-card`
7. `table.sidearm-table`, a table with roster-name cells, or a labeled roster table

Bot-protected sites (CloudFront/Incapsula) are retried with the browser after
the sport page has been warmed, and `teams verify --fetch browser` forces the
browser for the whole verification run.

Each parser reads field labels through `FieldExtractors.match_bio_label()` and
writes only empty fields through `apply_bio_field()`, so a later profile fetch
can fill gaps without overwriting roster-list data. To add a layout:

1. Add an extractor that returns `Player` objects.
2. Insert it in the dispatch order in `rosters.py`.
3. Add a trimmed real-markup fixture to `tests/test_rosters.py`.

Coaches and support staff reuse player cards on some sites. The parser skips a
card when it has no jersey number.

## Fetchers

`build_fetcher(mode)` returns:

- `requests`: `RequestsFetcher`, which uses `cloudscraper` when installed.
- `browser`: `BrowserFetcher`, a shared Playwright Chromium on a background
  asyncio loop.
- `auto`: browser when Playwright is available, otherwise requests.

The browser fetcher blocks images, media, and fonts, bounds concurrency
globally and per host, and retries with backoff. Roster pages wait for
`ROSTER_WAIT_SELECTOR`; bio pages wait for `PROFILE_WAIT_SELECTOR`.

## Game validation

`games.valid_game_payload()` rejects data that does not match the requested
team and season:

- Sidearm: `Game.Type` must be a soccer game engine (`SoccerGame`), and
  `PeriodsRegulation` must be 2.
- WMT: `data.season_academic_year` must equal the fall year plus one, regulation
  periods must be 2, and a competitor's `schoolId` must match the directory id.

Add a provider by giving it a discovery function that returns refs and a fetch
function used by `GameScraper._fetch_one()`.

## Testing

```bash
uv run pytest -q
```

Tests use small HTML fixtures and dummy fetchers; no network is required.
Useful coverage:

- `test_config.py`: seasons, genders, paths, roster URL variants.
- `test_parsing.py`: field extraction, bio-label rules, profile parsing.
- `test_rosters.py`: classic, card, person-card, and table layouts, profile enrichment.
- `test_teams.py`: verification matching, seed merge, selection.
- `test_games.py`: Sidearm/WMT soccer payload validation.
- `test_csvio.py`: roster CSV output.
- `test_cli.py`: commands, season aliases, directory sync, legacy arguments.

## Update checklist

```bash
uv run pytest -q
uv run ncaa-soccer teams sync -s {season} --gender W
uv run ncaa-soccer teams verify -s {season} --gender W --workers 8
uv run ncaa-soccer scrape -s {season} --gender W --division I --workers 6
uv run ncaa-soccer games -s {season} --gender W --division I --workers 8 --skip-existing
```

Repeat with `--gender M`. Check the roster report for failed teams and the game
report for teams with zero games, failed refs, or no play-by-play.
