"""Team directory: seed loading, selection, and team-site verification."""

from __future__ import annotations

import csv
from copy import deepcopy
from datetime import datetime, timezone
import json
from pathlib import Path
import re
from urllib.parse import urljoin, urlparse

import requests
from bs4 import BeautifulSoup

from ncaa_soccer.config import (
    CACHE_DIR,
    TEAMS_FILE,
    URLBuilder,
    current_season,
    gender_config,
    normalize_gender,
    normalize_season,
    season_forms,
    seed_path,
)
from ncaa_soccer.parsing import SeasonVerifier

ROSTER_MARKUP = (
    "li.sidearm-roster-player, li.roster-list-item, li.player-list-item, "
    ".roster-card-item, .roster-card, .s-person-card, table.sidearm-table, "
    ".roster-table-cell-name, .table__roster-name, table[data-sortby], "
    ".roster-view, .roster-players-list"
)


def load(path=TEAMS_FILE):
    path = Path(path)
    if not path.exists():
        return []
    teams = json.loads(path.read_text())
    keys = [
        (normalize_gender(team.get("gender", "womens")), int(team["ncaa_id"]))
        for team in teams
    ]
    if len(keys) != len(set(keys)):
        raise ValueError("Duplicate (gender, NCAA institution ID) pairs in directory")
    return teams


def save(teams, path=TEAMS_FILE):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_suffix(".json.tmp")
    temporary.write_text(json.dumps(teams, indent=2, ensure_ascii=False) + "\n")
    temporary.replace(path)
    fields = sorted({key for team in teams for key in team})
    with path.with_suffix(".csv").open("w", newline="") as handle:
        writer = csv.DictWriter(handle, fields, extrasaction="ignore")
        writer.writeheader()
        writer.writerows({
            key: json.dumps(value, ensure_ascii=False) if isinstance(value, (dict, list)) else value
            for key, value in team.items()
        } for team in teams)


def sync_seed(teams, season, gender="W", path=None):
    """Merge the maintained seed directory for one gender into the directory.

    Existing verification data is preserved. The seed supplies the athletics
    base URL, division, conference, and the site's display name.
    """
    gender = normalize_gender(gender)
    season = normalize_season(season)
    seed = Path(path or seed_path(gender))
    if not seed.exists():
        raise ValueError(f"Seed file not found: {seed}")
    with seed.open(newline="", encoding="utf-8-sig") as handle:
        rows = list(csv.DictReader(handle))
    if not rows:
        raise ValueError("Seed directory is empty")

    by_key = {
        (team.get("gender", "womens"), int(team["ncaa_id"])): deepcopy(team)
        for team in teams
    }
    now = datetime.now(timezone.utc).isoformat()
    matched = 0
    for row in rows:
        team_id = int(row["ncaa_id"])
        key = (gender, team_id)
        team = by_key.get(key, {
            "ncaa_id": team_id,
            "gender": gender,
            "team": row["team"],
            "status": "candidate",
        })
        team["gender"] = gender
        team["team"] = row["team"]
        if row.get("url"):
            team["url"] = row["url"].rstrip("/")
        if row.get("division"):
            team["division"] = row["division"]
        if row.get("conference"):
            team["conference"] = row["conference"]

        stats_name = (row.get("stats_name") or "").strip()
        if stats_name:
            team["stats_name"] = stats_name
        aliases = set(team.get("aliases") or [])
        for value in (row["team"], stats_name):
            if value:
                aliases.add(value)
        team["aliases"] = sorted(aliases)
        team.setdefault("source", f"{gender}-soccer seed directory")
        memberships = team.setdefault("memberships", {})
        memberships[season] = {
            "division": row.get("division") or team.get("division") or "I",
            "conference": row.get("conference") or team.get("conference") or "",
            "source": str(seed),
            "retrieved_at": now,
        }
        by_key[key] = team
        matched += 1
    return list(by_key.values()), matched


def page_matches(html, season, url="", gender="W", roster_markup=True):
    """True when a page confirms the sport, gender, and requested season."""
    config = gender_config(gender)
    soup = BeautifulSoup(html, "html.parser")
    headings = " ".join(
        node.get_text(" ", strip=True)
        for node in soup.select("title, h1, h2, h3")
    )
    sport_label = re.compile("|".join(config["sport_aliases"]), re.I)
    sport = bool(sport_label.search(headings)) or bool(
        re.search(config["sport_path"], urlparse(url).path, re.I)
    )
    season_ok = SeasonVerifier.verify_season_on_page(soup, season)
    if not season_ok:
        selected = [
            option.get_text(" ", strip=True)
            for option in soup.select("select[name=season] option[selected], select#season option[selected]")
        ]
        selected += [
            option.get("value", "")
            for option in soup.select("select[name=season] option[selected], select#season option[selected]")
        ]
        forms = season_forms(season)
        season_ok = any(any(form in value for form in forms) for value in selected)
    if not season_ok:
        # A bare /roster page cannot be season-parameterized; accept it only for
        # the current season and only when it does not advertise another year.
        bare = bool(re.search(r"/roster/?$", urlparse(url).path))
        if bare and normalize_season(season) == current_season():
            years = set(re.findall(r"\b20\d{2}\b", headings))
            season_ok = not years or normalize_season(season) in years
    has_roster = (not roster_markup) or bool(soup.select(ROSTER_MARKUP))
    return bool(sport and season_ok and (has_roster or "roster" in headings.lower()))


def detect_scraper(soup):
    if soup.select("li.sidearm-roster-player"):
        return {"type": "standard", "url_format": "default"}
    if soup.select("li.roster-list-item"):
        return {"type": "list", "url_format": "default"}
    if soup.select("li.player-list-item"):
        return {"type": "player_list", "url_format": "default"}
    if soup.select(".roster-card-item"):
        return {"type": "card", "url_format": "default"}
    if soup.select(".roster-card"):
        return {"type": "roster_card", "url_format": "default"}
    if soup.select(".s-person-card"):
        return {"type": "person_card", "url_format": "default"}
    if soup.select("table.sidearm-table"):
        return {"type": "table", "url_format": "default"}
    if soup.select(".roster-table-cell-name, .table__roster-name"):
        return {"type": "roster_table", "url_format": "default"}
    if soup.select("table[data-sortby], .roster-view, .roster-data"):
        return {"type": "roster_table", "url_format": "default"}
    if soup.select("table"):
        return {"type": "table", "url_format": "default"}
    return {"type": "auto", "url_format": "default"}


def _is_sport_landing(href, sport_path) -> bool:
    """True for a sport's landing page, not a roster or schedule sub-page."""
    path = urlparse(href).path.rstrip("/")
    if not sport_path.search(path):
        return False
    tail = path.rsplit("/", 1)[-1].lower()
    return tail == "index" or bool(
        re.search(r"(?:soccer|wsoc|woso|msoc|mso|soc|sc)$", tail)
    )


def requests_fetch(session=None):
    """Return a ``(status, text, final_url)`` fetch callable for plain requests."""
    session = session or requests.Session()
    session.headers.update({"User-Agent": "Mozilla/5.0 (compatible; ncaa-soccer/0.3)"})

    def fetch(url):
        try:
            response = session.get(url, timeout=20)
            return response.status_code, response.text, response.url
        except requests.RequestException as exc:
            return 0, str(exc), url

    return fetch


def _candidate_bases(team, fetch):
    """Athletics base URLs to try, including links discovered on the home page."""
    config = gender_config(team.get("gender", "womens"))
    sport_path = re.compile(config["sport_path"], re.I)
    base = (team.get("url") or "").rstrip("/")
    candidates = [base] if base else []
    if not base:
        return candidates
    origin = f"{urlparse(base).scheme}://{urlparse(base).netloc}"
    for initial in dict.fromkeys([base, origin]):
        status, text, final_url = fetch(initial)
        if status != 200 or not text:
            continue
        soup = BeautifulSoup(text, "html.parser")
        for anchor in soup.select("a[href]"):
            href = urljoin(final_url or initial, anchor["href"])
            if _is_sport_landing(href, sport_path):
                candidates.append(href.rstrip("/"))
    return list(dict.fromkeys(candidate for candidate in candidates if candidate))


def verify(team, season, session=None, fetch=None):
    season = normalize_season(season)
    gender = normalize_gender(team.get("gender", "womens"))
    fetch = fetch or requests_fetch(session)
    result = dict(team)
    now = datetime.now(timezone.utc).isoformat()
    result.update(status="unverified", verification_season=season, verified_at=now)
    candidates = _candidate_bases(team, fetch)
    if not candidates:
        result["verification_error"] = "No athletics URL in directory"
        return result

    errors = []
    seen = set()
    for base in candidates:
        for url in URLBuilder.variants(base, season):
            if url in seen:
                continue
            seen.add(url)
            status, text, final_url = fetch(url)
            if status != 200 or not text:
                errors.append(f"{status} {final_url}")
                continue
            if not page_matches(text, season, url=final_url, gender=gender):
                continue
            soup = BeautifulSoup(text, "html.parser")
            scraper = detect_scraper(soup)
            result.update(
                url=base,
                roster_url=final_url,
                status="verified",
                scraper=scraper,
                verification_error="",
            )
            result["verifications"] = {
                **team.get("verifications", {}),
                season: {
                    "url": base,
                    "roster_url": final_url,
                    "scraper": scraper,
                    "verified_at": now,
                },
            }
            cache = CACHE_DIR / "pages" / gender / season / f"{team['ncaa_id']}.html"
            cache.parent.mkdir(parents=True, exist_ok=True)
            cache.write_text(text)
            return result

    result["verification_error"] = (
        "; ".join(dict.fromkeys(errors))[:1200]
        or "No page heading confirms soccer roster and the requested season"
    )
    return result


def select(teams, gender="W", ids=None, division=None, season=None, verified=False):
    gender = normalize_gender(gender)
    teams = [
        team for team in teams
        if normalize_gender(team.get("gender", "womens")) == gender
    ]
    if ids:
        missing = set(ids) - {int(team["ncaa_id"]) for team in teams}
        if missing:
            raise ValueError(f"Unknown team IDs: {sorted(missing)}")
        teams = [team for team in teams if int(team["ncaa_id"]) in ids]
    if division:
        teams = [
            team for team in teams
            if team.get("memberships", {}).get(season, {}).get(
                "division", team.get("division")
            ) == division
        ]
    teams = [
        dict(team, **{
            key: value
            for key, value in team.get("memberships", {}).get(season, {}).items()
            if key in ("division", "conference")
        })
        for team in teams
    ]
    if verified:
        teams = [
            dict(team, **team["verifications"][season]) if season in team.get("verifications", {}) else team
            for team in teams
            if season in team.get("verifications", {})
            or (team.get("status") == "verified" and team.get("verification_season") == season)
        ]
    return teams
