# NCAA Soccer Data

Team directory, roster CSV/SQLite export, and raw game downloads for NCAA
women's and men's soccer, scraped from school athletics sites (Sidearm and WMT)
rather than `stats.ncaa.org`.

The setup mirrors `~/code/NCAAFieldHockeyData`: a maintained team directory,
season-specific roster verification, a roster scraper, and a raw game archive
with box scores and play-by-play. The older NCAA statistics CSVs in `data/` are
retained as historical data; they are not produced by this package.

## Install

```bash
uv sync --extra test
uv run playwright install chromium   # optional browser fallback
```

Run commands with `uv run ncaa-soccer ...`.

## Quick start

```bash
# Refresh the 2026 fall season's women's team directory from the seed.
uv run ncaa-soccer teams sync -s 2026 --gender W

# Confirm each team's soccer roster page and season.
uv run ncaa-soccer teams verify -s 2026 --gender W --workers 8

# Scrape every Division I roster (verified URLs are used when present).
uv run ncaa-soccer scrape -s 2026 --gender W --division I --workers 6

# Download every completed game from team sites.
uv run ncaa-soccer games -s 2026 --gender W --division I --workers 8 --skip-existing
```

For men's soccer, pass `--gender M`; its seed is `seed_mens.csv`.

Season names are fall years: `2026` is the 2026-27 academic year. `2026-27`
is accepted as an alias and normalized to `2026`.

## Team directory

`ncaa/teams/teams.json` is the maintained directory; `teams.csv` is generated
beside it. Each team records its NCAA institution ID, gender, athletics base
URL, division, conference, site display name, aliases, season membership, and a
`verifications[season]` block with the confirmed roster URL and scraper layout.

`ncaa/teams/seed_womens.csv` (338 Division I programs) and
`ncaa/teams/seed_mens.csv` (211 Division I programs) are the reviewed seeds.
`teams sync` merges a seed into the directory without discarding existing
verification data.

```bash
uv run ncaa-soccer teams sync -s 2026 --gender W
uv run ncaa-soccer list-teams -s 2026 --gender M --format csv
uv run ncaa-soccer list-teams -s 2026 --gender W --verified --format json
uv run ncaa-soccer teams verify -s 2026 --gender W --team 26172 --workers 1
```

Verification checks the page heading for soccer and the requested season, tries
the roster URL layouts used by modern team sites (`/roster/2026`,
`/roster/season/2026-27`, `/<season>/roster`, `/roster`, and legacy forms), and
records the layout it found. Confirmed pages are cached under `ncaa/cache/`.

Sites that serve a bot challenge are retried with the browser by default. Force
the browser for a stubborn site with `--fetch browser`.

## Rosters

`scrape` reads the verified roster URL when one exists, otherwise it discovers
the roster from the team's base URL. It parses the classic Sidearm player
list, modern list/card/person-card layouts, and table rosters, then fetches
player bio pages to fill missing bio fields such as hometown, high school,
previous school, height, position, and class.

```bash
# All teams, with missing bio fields filled from player pages.
uv run ncaa-soccer scrape -s 2026 --gender W --division I --workers 6

# One team, roster list only (no profile fetches).
uv run ncaa-soccer scrape -s 2026 --gender W --team 26172 --profiles never

# Force a real browser if a site blocks plain requests.
uv run ncaa-soccer scrape -s 2026 --gender M --team 490 --use-playwright

# Write a SQLite copy as well.
uv run ncaa-soccer scrape -s 2026 --gender W --division I --db
```

Default output is `ncaa/rosters/rosters_<gender>_<season>.csv`, with a per-team
suffix when one team is selected. A JSON report records each team's status,
player count, source URL, and error. Use `--out` to change the location.

Roster columns:

| Column | Meaning |
| --- | --- |
| `team_id` | NCAA institution ID. |
| `team` | Directory team name. |
| `season` | Fall year. |
| `division` | Division from the directory. |
| `jersey` | Jersey number. |
| `name` | Player name. |
| `position` | Normalized position: `GK`, `D`, `M`, `F`, or a multi-position code such as `M/F`. |
| `height` | Height as shown by the school. |
| `academic_year` | Class/year, normalized (`Freshman`, `Senior`, `Graduate`). |
| `major` | Major, when the school lists one. |
| `hometown` | Hometown. |
| `high_school` | High school, split from a combined hometown field when needed. |
| `previous_school` | Previous school or club, when listed. |
| `url` | Player bio URL. |

`--profiles missing` (the default) fetches a bio page when any of hometown,
high school, previous school, height, position, or class is missing.
`--profiles always` fetches every bio; `--profiles never` skips them.

## Games

`games` discovers each team's completed games and saves the provider's native
JSON under:

```text
<data-dir>/<team-id>-<slug>/<season>/<game-id>.json
```

The default data directory is `../soccer-game-data/<gender>`, or
`$NCAA_SOCCER_GAME_DATA_DIR`, or `--data-dir`. `--skip-existing` reuses files
already downloaded.

```bash
uv run ncaa-soccer games -s 2026 --gender W --division I --workers 8 --skip-existing
uv run ncaa-soccer games -s 2026 --gender M --team 490 --data-dir ncaa/runs/2026/games
```

Providers:

- **WMT** (`wmt.games`): the school's season stats page supplies the soccer
  team, the games API supplies completed game ids, and `api.wmt.games` supplies
  play-by-play JSON.
- **Sidearm**: game ids come from the team's `/stats/<season>` page (or its
  schedule page), and JSON comes from `/api/livestats?game_id=...`.

Sidearm soccer pages report a `SoccerGame` payload with two regulation periods.
Validation rejects field hockey, basketball, wrong-season, and
wrong-participant payloads. WMT validation checks the academic year and the
school's competitor id. Games with no play-by-play are counted separately;
future games are not downloaded.

Downloaded files are the providers' raw JSON, not a normalized game log. Write
your own analysis from those files, or use the report to see which teams had
failures.

## Reports and SQLite

```bash
# Query the roster database (read-only).
uv run ncaa-soccer query "select team, count(*) as players from rosters where season = '2026' group by team" --gender W

# Export one season from SQLite to CSV.
uv run ncaa-soccer export -s 2026 --gender W --db ncaa/rosters/rosters_womens.db --out /tmp/rosters.csv
```

## Historical data

`data/ncaa_*_soccer_*.csv` and `url_csvs/` are the earlier NCAA-sourced match,
player, and report exports. They remain for reference and for joining older
seasons. See [docs/data-dictionary.md](docs/data-dictionary.md) for their
columns. New work should use `ncaa/rosters/` and the game archive.

The `r_scripts/` and `*.qmd` files are earlier analysis code kept for reference.

## Legacy entry points

The original wrappers still run, but now point at the team-site commands:

| Legacy command | Equivalent |
| --- | --- |
| `uv run generate_team_urls.py 2026` | `uv run ncaa-soccer teams sync -s 2026 --gender W` |
| `uv run build_womens_soccer_urls.py 2026` | `uv run ncaa-soccer teams sync -s 2026 --gender W` |
| `uv run build_mens_soccer_urls.py 2026` | `uv run ncaa-soccer teams sync -s 2026 --gender M` |
| `uv run NCAAWomensSoccerPlayerScraper.py 2026` | `uv run ncaa-soccer scrape -s 2026 --gender W` |
| `uv run NCAAWomensSoccerMatchScraper.py 2026` | `uv run ncaa-soccer games -s 2026 --gender W` |
| `uv run NCAAMensSoccerPlayerScraper.py 2026` | `uv run ncaa-soccer scrape -s 2026 --gender M` |
| `uv run NCAAMensSoccerMatchScraper.py 2026` | `uv run ncaa-soccer games -s 2026 --gender M` |

The old NCAA statistics commands (`matches`, `players`, `reports`) and the
report scraper wrappers have been removed. The historical CSVs remain.

## Troubleshooting

**A team site blocks plain requests (`HTTP 403`).** Run with `--fetch browser`
or `--use-playwright` after installing Chromium:

```bash
uv run playwright install chromium
uv run ncaa-soccer scrape -s 2026 --gender W --team 23 --use-playwright
```

**Playwright browser missing.** The error names the install command. Browser
mode is optional; `--fetch auto` falls back to requests.

**A team has no verified roster.** Run `teams verify -s <season> --gender <W|M>
--team <id>` and read the error. A site that migrated sports or changed its URL
may need a corrected `url` in `teams.json`. Sites that have already posted next
season's roster may not expose an older season at the bare `/roster` URL; use
the season-specific URL when the site keeps one.

**A site returns a bot challenge (`202`, Incapsula).** Verification retries with
the browser automatically; use `teams verify ... --fetch browser` to force it.
The roster scraper also warms the sport page before retrying a challenge page.

**A game has no play-by-play.** Some schools publish only a box score. The
report counts these under `unavailable`; the JSON is not saved when the
provider returns no play-by-play.

**Season mismatch.** Soccer sites label rosters by the fall year. Use `-s 2026`
(or `-s 2026-27`); older academic-year values are normalized.

## Development

```bash
uv run pytest -q
```

The tests cover field extraction, every roster layout, season URL fallbacks,
profile enrichment, team verification, game payload validation, and CLI
parsing. No network access is required.

See [docs/development.md](docs/development.md) for the package layout and how
to add a roster layout or provider.
