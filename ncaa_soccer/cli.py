"""Command-line interface for soccer rosters and games."""

from __future__ import annotations

import argparse
import csv
import json
import logging
import sqlite3
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from ncaa_soccer import __version__, csvio, db, rosters, teams
from ncaa_soccer.browser import browser_fetch, build_fetcher
from ncaa_soccer.config import (
    TEAMS_FILE,
    TeamConfig,
    games_report_path,
    normalize_gender,
    normalize_season,
    resolve_output_dir,
    roster_db_path,
    rosters_path,
    seed_path,
)
from ncaa_soccer.games import GameScraper

logger = logging.getLogger(__name__)


def write_report(path, rows):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(rows, indent=2, default=str) + "\n")


def selected(args, verified=False):
    season = normalize_season(args.season)
    result = teams.select(
        teams.load(args.teams_file), args.gender, args.teams, args.division,
        season, verified,
    )
    if not result:
        raise ValueError("No matching teams. Run teams verify for this season first.")
    TeamConfig.configure(result)
    return result


def _roster_teams(data, season):
    """Attach verified roster URLs and scraper settings to selected teams."""
    result = []
    for team in data:
        verification = team.get("verifications", {}).get(season, {})
        merged = dict(team)
        if verification:
            merged.update(verification)
        result.append(merged)
    return result


def cmd_scrape(args):
    season = normalize_season(args.season)
    data = _roster_teams(selected(args), season)
    if args.limit:
        data = data[: args.limit]

    fetch_mode = "browser" if args.use_playwright else args.fetch
    scraper = rosters.StandardScraper(
        fetch_mode=fetch_mode,
        profiles_mode=args.profiles,
        concurrency=max(1, args.workers),
    )
    results = []
    try:
        batch_size = max(1, args.workers)
        for start in range(0, len(data), batch_size):
            batch = data[start:start + batch_size]
            batch_results = scraper.scrape_rosters(batch, season)
            for team, result in zip(batch, batch_results):
                if result.status == "ok":
                    scraper.enrich_profiles(result.players)
                results.append((team, result))
            print(
                f"Rosters: {min(start + len(batch), len(data))}/{len(data)} teams",
                file=sys.stderr,
            )
    finally:
        scraper.close()

    players = [player for _team, result in results for player in result.players]
    suffix = f"_team_{data[0]['ncaa_id']}" if len(data) == 1 else ""
    output = Path(args.output or rosters_path(
        args.gender, season, suffix, base=resolve_output_dir(args.gender, args.out_dir)
    ))
    if players:
        csvio.write_entities(players, "player", output)
        if args.db:
            db_path = args.db if isinstance(args.db, str) else roster_db_path(args.gender)
            db.upsert_entities(db.open_db(db_path), "player", players, season)

    report = []
    for team, result in results:
        report.append({
            "team_id": team["ncaa_id"],
            "team": team["team"],
            "players": len(result.players),
            "status": result.status,
            "error": result.detail or None,
            "source": "athletics" if result.players else None,
            "source_url": team.get("roster_url") or team.get("url"),
        })
    write_report(args.report or output.with_suffix(".report.json"), report)
    failed = sum(1 for _team, result in results if result.status != "ok")
    print(f"{len(players)} players; {failed} failed teams; {output}", file=sys.stderr)
    return 1 if failed else 0


def cmd_games(args):
    season = normalize_season(args.season)
    data = selected(args, verified=False)
    if args.limit:
        data = data[: args.limit]
    if not data:
        raise ValueError("No teams selected")
    with GameScraper(
        data_dir=args.data_dir,
        gender=args.gender,
        workers=args.workers,
        headed=args.headed,
        skip_existing=args.skip_existing,
    ) as scraper:
        outcomes = scraper.scrape_all(data, season)
    report = [{
        "team_id": outcome.team_id,
        "team": outcome.team,
        "found": outcome.found,
        "saved": outcome.saved,
        "skipped": outcome.skipped,
        "failed": outcome.failed,
        "unavailable": outcome.unavailable,
        "unavailable_refs": outcome.unavailable_refs,
        "failed_refs": outcome.failed_refs,
        "method": outcome.method,
        "error": outcome.error,
        "files": [str(path) for path in outcome.files],
    } for outcome in outcomes]
    report_path = Path(args.report or games_report_path(args.gender, season))
    write_report(report_path, report)
    for outcome in outcomes:
        print(
            f"{outcome.team}: {outcome.saved} saved, {outcome.skipped} skipped, "
            f"{outcome.failed} failed, {outcome.unavailable} without play-by-play; "
            f"{outcome.error or outcome.method}",
            file=sys.stderr,
        )
    return 1 if any(o.error or o.failed or not o.found for o in outcomes) else 0


def _verify_teams(chosen, season, workers, fetch=None):
    with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
        return list(pool.map(
            lambda team: teams.verify(team, season, fetch=fetch), chosen
        ))


def cmd_teams(args):
    season = normalize_season(args.season)
    data = teams.load(args.teams_file)
    if args.action == "sync":
        data, count = teams.sync_seed(data, season, args.gender, args.seed_file)
        teams.save(data, args.teams_file)
        print(
            f"Updated {count} {normalize_gender(args.gender)} season memberships",
            file=sys.stderr,
        )
        return 0

    chosen = teams.select(data, args.gender, args.teams, args.division, season)
    if args.limit:
        chosen = chosen[: args.limit]
    if not chosen:
        raise ValueError("No matching teams")

    browser = None
    try:
        if args.fetch == "browser":
            browser = build_fetcher(
                "browser", headless=True, content_wait_ms=10000, retries=1
            )
            results = _verify_teams(
                chosen, season, args.workers, browser_fetch(browser)
            )
        else:
            results = _verify_teams(chosen, season, args.workers)
            if args.fetch == "auto":
                failed = [team for team in results if team["status"] != "verified"]
                if failed:
                    try:
                        browser = build_fetcher(
                            "browser", headless=True, content_wait_ms=10000, retries=1
                        )
                    except Exception as exc:
                        logger.warning("Browser fallback unavailable: %s", exc)
                    if browser is not None:
                        retried = _verify_teams(
                            failed, season, args.workers, browser_fetch(browser)
                        )
                        updates = {
                            (team.get("gender", "womens"), team["ncaa_id"]): team
                            for team in retried
                        }
                        results = [
                            updates.get(
                                (team.get("gender", "womens"), team["ncaa_id"]), team
                            )
                            for team in results
                        ]
    finally:
        if browser is not None:
            browser.close()

    updates = {
        (team.get("gender", "womens"), team["ncaa_id"]): team for team in results
    }
    teams.save([
        updates.get((team.get("gender", "womens"), team["ncaa_id"]), team)
        for team in data
    ], args.teams_file)
    for team in results:
        print(
            f"{team['ncaa_id']} {team['team']}: {team['status']} "
            f"{team.get('verification_error', '')}",
            file=sys.stderr,
        )
    return 0 if all(team["status"] == "verified" for team in results) else 1


def cmd_list_teams(args):
    data = selected(args)
    if args.verified:
        season = normalize_season(args.season)
        data = teams.select(
            teams.load(args.teams_file), args.gender, args.teams, args.division,
            season, verified=True,
        )
    if args.format == "json":
        print(json.dumps(data, indent=2))
    else:
        fields = [
            "gender", "ncaa_id", "team", "division", "conference", "url",
            "status", "verification_season",
        ]
        writer = csv.DictWriter(sys.stdout, fields, extrasaction="ignore")
        writer.writeheader()
        writer.writerows(data)
    return 0


def _db_path(args):
    return args.db if args.db else roster_db_path(args.gender)


def cmd_export(args):
    path = Path(_db_path(args))
    if not path.exists():
        raise ValueError(f"Database not found: {path}")
    season = normalize_season(args.season)
    database = sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True)
    database.row_factory = sqlite3.Row
    database.execute("PRAGMA query_only=ON")
    rows = [dict(row) for row in database.execute(
        "SELECT * FROM rosters WHERE season = ?", [season]
    )]
    if rows:
        output = Path(args.output or rosters_path(args.gender, season))
        output.parent.mkdir(parents=True, exist_ok=True)
        with output.open("w", newline="") as handle:
            writer = csv.DictWriter(handle, list(rows[0]))
            writer.writeheader()
            writer.writerows(rows)
        print(output, file=sys.stderr)
    return 0


def cmd_query(args):
    path = Path(_db_path(args))
    if not path.exists():
        raise ValueError(f"Database not found: {path}")
    database = sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True)
    database.row_factory = sqlite3.Row
    database.execute("PRAGMA query_only=ON")
    rows = [dict(row) for row in database.execute(args.sql)]
    print(json.dumps(rows, indent=2, default=str))
    return 0


def build_parser():
    parser = argparse.ArgumentParser(
        prog="ncaa-soccer",
        description="NCAA men's and women's soccer rosters and games from team athletics sites",
    )
    parser.add_argument("--version", action="version", version=f"%(prog)s {__version__}")
    sub = parser.add_subparsers(dest="command", required=True)

    def filters(command, season=True):
        command.add_argument("--teams-file", default=str(TEAMS_FILE))
        command.add_argument("-g", "--gender", default="W",
                             help="W for women's soccer, M for men's (default: W)")
        command.add_argument("-teams", "--teams", nargs="+", type=int)
        command.add_argument("-team", "--team", dest="teams", action="append", type=int)
        command.add_argument("--division", choices=["I", "II", "III"])
        if season:
            command.add_argument("-s", "--season", required=True,
                                 help="Fall season, e.g. 2026 or 2026-27")
        return command

    team_parser = sub.add_parser("teams", help="Synchronize and verify the team directory")
    team_actions = team_parser.add_subparsers(dest="action", required=True)
    sync = filters(team_actions.add_parser("sync"), season=True)
    sync.add_argument("--seed-file")
    verify = filters(team_actions.add_parser("verify"), season=True)
    verify.add_argument("--workers", type=int, default=4)
    verify.add_argument("--limit", type=int)
    verify.add_argument("--fetch", choices=["auto", "requests", "browser"], default="auto",
                        help="Retry challenge pages with the browser (default: auto)")

    listing = filters(sub.add_parser("list-teams", help="List the team directory"), season=True)
    listing.add_argument("--format", choices=["csv", "json"], default="csv")
    listing.add_argument("--verified", action="store_true")

    scrape = filters(sub.add_parser("scrape", help="Scrape team-site rosters"), season=True)
    scrape.add_argument("--workers", type=int, default=6,
                        help="Concurrent page loads (default: 6)")
    scrape.add_argument("--report")
    scrape.add_argument("--out-dir")
    scrape.add_argument("-output", "--out", dest="output")
    scrape.add_argument("--db", nargs="?", const=True)
    scrape.add_argument("--limit", type=int)
    scrape.add_argument("--fetch", choices=["auto", "requests", "browser"], default="auto")
    scrape.add_argument("--use-playwright", action="store_true",
                        help="Require browser rendering (same as --fetch browser)")
    scrape.add_argument("--profiles", choices=["missing", "always", "never"], default="missing",
                        help="When to fetch player bio pages (default: missing)")

    game_parser = filters(sub.add_parser("games", help="Download team-site games"), season=True)
    game_parser.add_argument("--workers", type=int, default=6)
    game_parser.add_argument("--report")
    game_parser.add_argument("--data-dir")
    game_parser.add_argument("--skip-existing", action="store_true")
    game_parser.add_argument("--headed", action="store_true")
    game_parser.add_argument("--limit", type=int)

    export = sub.add_parser("export", help="Export rosters from SQLite to CSV")
    export.add_argument("--gender", default="W")
    export.add_argument("-s", "--season", required=True)
    export.add_argument("--db")
    export.add_argument("--out", dest="output")

    query = sub.add_parser("query", help="Run a read-only SQL query")
    query.add_argument("sql")
    query.add_argument("--gender", default="W")
    query.add_argument("--db")

    return parser


def main(argv=None):
    args = build_parser().parse_args(argv)
    logging.basicConfig(
        level=logging.INFO,
        format="%(levelname)s %(message)s",
    )
    try:
        if getattr(args, "gender", None):
            args.gender = normalize_gender(args.gender)
        if getattr(args, "season", None):
            args.season = normalize_season(args.season)
        if getattr(args, "workers", 1) < 1:
            raise ValueError("workers must be at least 1")
        if args.command == "teams" and args.action == "sync" and not args.seed_file:
            args.seed_file = str(seed_path(args.gender))
        if args.command == "teams":
            return cmd_teams(args)
        if args.command == "list-teams":
            return cmd_list_teams(args)
        if args.command == "scrape":
            return cmd_scrape(args)
        if args.command == "games":
            return cmd_games(args)
        if args.command == "export":
            return cmd_export(args)
        if args.command == "query":
            return cmd_query(args)
        return 2
    except KeyboardInterrupt:
        return 130
    except Exception as exc:
        print(str(exc), file=sys.stderr)
        return 1
