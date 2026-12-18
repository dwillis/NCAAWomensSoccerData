# Data Dictionary

> **Team-site data.** Rosters and games are scraped from school athletics sites
> (Sidearm and WMT). The earlier NCAA statistics CSVs in `data/` and
> `url_csvs/` are historical exports and are described at the end of this file.

## Team directory

`ncaa/teams/teams.json` (and the generated `teams.csv`) holds one record per
team and gender.

| Field | Meaning |
| --- | --- |
| `ncaa_id` | NCAA institution ID from the seed. Unique together with `gender`. |
| `gender` | `womens` or `mens`. |
| `team` | Directory team name. |
| `url` | Athletics sport-page URL, e.g. `https://goislanders.com/sports/womens-soccer`. |
| `division` | Division from the seed. |
| `conference` | Conference from the seed, when available. |
| `stats_name` | The site's display name, used as a game-payload alias. |
| `aliases` | Names accepted when matching game participants. |
| `memberships[season]` | Division, conference, seed source, and retrieval time. |
| `verifications[season]` | Confirmed `roster_url`, `scraper` layout, and timestamp. |
| `status` | `candidate`, `verified`, or `unverified`. |

The seeds are `ncaa/teams/seed_womens.csv` and `seed_mens.csv` with columns
`ncaa_id, team, url, division, conference, stats_name`.

The men's seed uses the team-site directory's institution IDs. A few older
NCAA exports use alternate IDs for the same school, so match by team name when
joining the new rosters to the historical files.

## `rosters_<gender>_<season>.csv`

One row per player per team per season.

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

The roster report (`rosters_<gender>_<season>.report.json`) records each team's
status, player count, source URL, and error.

## Raw games

`games` writes the provider's native JSON under:

```text
<data-dir>/<team-id>-<slug>/<season>/<game-id>.json
```

The default data directory is `../soccer-game-data/<gender>`, or
`$NCAA_SOCCER_GAME_DATA_DIR`, or `--data-dir`. `--skip-existing` reuses files
already downloaded.

Providers:

- **WMT** (`wmt.games`): the school's season stats page supplies the soccer
  team, the games API supplies completed game ids, and `api.wmt.games` supplies
  play-by-play JSON.
- **Sidearm**: game ids come from the team's `/stats/<season>` page (or its
  schedule page), and JSON comes from `/api/livestats?game_id=...`.

A Sidearm soccer payload has `Game.Type = SoccerGame`, `Game.PeriodsRegulation =
2`, `Game.Date`, home and visiting team names and scores, and a `Plays` section.
WMT payloads report `season_academic_year` (fall year plus one) and
`periods_regulation = 2`. Validation rejects field hockey, basketball,
wrong-season, and wrong-participant payloads.

Downloaded files are the providers' raw JSON, not a normalized game log. The
game report (`ncaa/games/games_<gender>_<season>.report.json`) records found,
saved, skipped, failed, and no-play-by-play counts for each team.

## Historical NCAA exports

The files described below were scraped from `stats.ncaa.org` before the
repository moved to team-site scraping. They are retained for reference and for
joining older seasons; the package does not produce them.

All live in `data/` with the prefix `ncaa_womens_soccer_` or
`ncaa_mens_soccer_`. Season years are the calendar year the season starts in.

### Joins and keys

- **`team_id`** (match/player files) is the NCAA org id.
- **`date`** is ISO `YYYY-MM-DD` in match files.
- **`team`** and **`opponent`** are page labels; join on `team_id` rather than
  names across seasons.
- **`season`** in player stats is the integer season year.

### `matchstats_{season}.csv`

One row per team per game. The team's own stats come from its row in the
game-by-game table; columns prefixed with `defensive_` are the opponent's
totals from the "Defensive Totals" row of the same game.

Columns include `date`, `team`, `opponent`, `home_away`, `outcome`,
`team_score`, `opponent_score`, `overtime`, `gp`, `minutes`, `goals`, `assists`,
`points`, `sh_att`, `so_g`, `fouls`, `red_cards`, `yellow_cards`, `corners`,
`pk`, `pk_att`, `gwg`, the corresponding `defensive_*` columns, and `team_id`.
The stat columns vary by season; the scraper kept only the columns the source
published.

### `playerstats_{season}.csv`

One row per player per team per season with `season`, `team`, `team_id`,
`full_name`, `roster_name`, `first_name`, `last_name`, `yr`, `pos`, `number`,
`ht`, `gp`, `gs`, `minutes`, `goals`, `assists`, `points`, `sh_att`, `so_g`,
`fouls`, `red_cards`, `yellow_cards`, `corners`, `pk`, `pk_att`, and `gwg` when
published.

### Season reports

`attendance_`, `toughest_schedule_`, `non_conference_`,
`non_conference_institution_`, `attendance_sg_highs_`, `wlt_streaks_`, and
`overtimes_` CSVs were written per season when the NCAA reports index linked
them. Attendance values retain thousands separators; strip commas before
numeric use. Record columns in the non-conference files are win-loss records
such as `70-21`, not counts.

### Combined men's file

`ncaa_mens_soccer_matchstats_2018_2025.csv` is a concatenation of the per-season
men's match files in season order.
