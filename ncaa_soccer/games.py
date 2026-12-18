"""Game (box score + play-by-play) downloads from Sidearm and WMT sites.

Files land in ``<data-dir>/<team-id>-<slug>/<season>/<game-id>.json``. Sidearm
game ids come from the team's stats page and JSON from ``/api/livestats``.
WMT games are discovered through wmt.games (school stats index and games API)
and downloaded from ``api.wmt.games``. Both providers store their native JSON.
"""

from __future__ import annotations

import json
import logging
import re
from dataclasses import dataclass, field
from datetime import date as _date, datetime, timezone
from pathlib import Path
from typing import Callable, List, Optional, Tuple
from urllib.parse import parse_qs, urlparse

import requests
from bs4 import BeautifulSoup

from ncaa_soccer.config import (
    URLBuilder,
    academic_end_year,
    gender_config,
    normalize_gender,
    normalize_season,
    resolve_game_data_dir,
    season_window,
    slugify,
)
from ncaa_soccer.parsing import normalize_name

logger = logging.getLogger(__name__)

WMT_STATS_SITE = "https://wmt.games"
WMT_SCHOOLS_API = "https://wmt.games/api/schools"
WMT_TEAMS_API = "https://wmt.games/api/statistics/teams"
WMT_API = (
    "https://api.wmt.games/api/statistics/games/{id}"
    "?with[0]=actions&with[1]=players&with[2]=plays&with[3]=drives&with[4]=penalties"
)

HEADERS = {"User-Agent": "Mozilla/5.0"}
BROWSER_HEADERS = {
    "User-Agent": "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 "
                  "(KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
    "Accept": "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8",
    "Accept-Language": "en-US,en;q=0.9",
    "DNT": "1",
    "Connection": "keep-alive",
    "Upgrade-Insecure-Requests": "1",
}

SIDEARM_GAME_TYPES = {"soccergame", "wsoccergame", "msoccergame"}
SIDEARM_REGULATION_PERIODS = 2


def _dedupe(values):
    return list(dict.fromkeys(values))


def current_academic_season(today=None):
    d = today or _date.today()
    start = d.year if d.month >= 7 else d.year - 1
    return f"{start}-{(start + 1) % 100:02d}"


def fetch_game_ids_static(base_url, season):
    """Game ids from the stats page's game table or box-score links."""
    base = URLBuilder.clean_base(base_url)
    urls = [
        f"{base}/stats/{season}#game",
        f"{base}/stats/season/{season}",
        f"{base}/stats/{season}",
    ]
    html = None
    last_error = None
    for url in urls:
        try:
            response = requests.get(url, headers=HEADERS, timeout=30)
        except requests.RequestException as exc:
            last_error = exc
            continue
        if response.status_code == 200:
            html = BeautifulSoup(response.text, "html.parser")
            break
    if html is None:
        if last_error:
            raise last_error
        return []

    section = html.find("section", {"id": "game-team"})
    host = urlparse(base_url).netloc.lower().removeprefix("www.")
    sport_path = urlparse(base).path.rstrip("/") + "/"
    ids = []
    for anchor in (section or html).find_all("a", href=True):
        link = urlparse(anchor["href"])
        if link.netloc and link.netloc.lower().removeprefix("www.") != host:
            continue
        if section is None:
            if "boxscore" not in link.path.lower():
                continue
            if "/sports/" in link.path and not link.path.startswith(sport_path):
                continue
        query = parse_qs(link.query)
        match = re.search(r"/boxscore/(\d+)(?:/|$)", link.path, re.I)
        game_id = match.group(1) if match else next(
            iter(query.get("id") or query.get("game_id") or []), None
        )
        if game_id and game_id.isdigit():
            ids.append(game_id)
    return _dedupe(ids)


def fetch_game_ids_playwright(browser, url, page_type="stats"):
    """Game ids from a rendered stats or schedule page."""
    page = browser.new_page()
    try:
        page.goto(url)
        if page_type == "stats":
            try:
                page.click("text=Game-By-Game")
            except Exception:
                pass
        try:
            page.wait_for_selector("a[href*='boxscore']", timeout=10000, state="attached")
        except Exception:
            page.wait_for_timeout(3000)
        ids = []
        for link in page.locator("a[href*='boxscore']").all():
            href = link.get_attribute("href")
            if not href:
                continue
            parts = href.rstrip("/").split("/")
            if parts and parts[-1].isdigit():
                ids.append(parts[-1])
            elif "=" in href and href.split("=")[1].replace("&path", "").isdigit():
                ids.append(href.split("=")[1].replace("&path", ""))
        return ids
    finally:
        page.close()


def fetch_game_json(domain, game_id):
    """Full Sidearm livestats JSON for one game, or None."""
    url = f"https://{domain}/api/livestats?game_id={game_id}&detail=full"
    response = requests.get(url, headers=HEADERS, timeout=30)
    if response.status_code != 200:
        logger.debug("Sidearm game %s at %s returned HTTP %s", game_id, domain, response.status_code)
        return None
    try:
        return response.json()
    except ValueError:
        logger.debug(
            "Sidearm game %s at %s returned non-JSON content (%s, %s bytes)",
            game_id, domain, response.headers.get("Content-Type"), len(response.content),
        )
        return None


def _schedule_links(html, host):
    links = [host + a["href"] for a in html.find_all("a", class_="schedule-event-link--boxscore")]
    if not links:
        links = [host + a["href"] for a in html.find_all("a", href=True) if "/boxscore/" in a["href"]]
    return links


def _schedule_game_ids(base_url, season, sport_path):
    """Game ids from a season schedule page, trusting only links that carry the season."""
    base = URLBuilder.clean_base(base_url)
    for url in (
        f"{base}/schedule/season/{season}/",
        f"{base}/schedule/{season}?path={sport_path}",
        f"{base}/schedule/{season}",
    ):
        try:
            response = requests.get(url, headers=HEADERS, timeout=30)
        except requests.RequestException:
            continue
        if response.status_code != 200:
            continue
        ids = []
        for anchor in BeautifulSoup(response.text, "html.parser").find_all("a", href=True):
            href = anchor["href"]
            if "boxscore" not in href or str(season) not in href:
                continue
            tail = href.rstrip("/").split("/")[-1]
            if tail.isdigit():
                ids.append(tail)
        if ids:
            return ids
    return []


_wmt_school_domain_cache: Optional[dict] = None


def wmt_school_domains():
    """ncaa_school_id -> wmt.games stats domain for partner schools (cached)."""
    global _wmt_school_domain_cache
    if _wmt_school_domain_cache is None:
        try:
            response = requests.get(WMT_SCHOOLS_API, headers=HEADERS, timeout=30)
            data = response.json().get("data") or []
        except (requests.RequestException, ValueError, AttributeError) as exc:
            logger.debug("wmt.games schools index failed: %s", exc)
            data = []
        _wmt_school_domain_cache = {
            int(school["ncaa_school_id"]): school["domain"]
            for school in data
            if school.get("ncaa_school_id") and school.get("domain")
        }
    return _wmt_school_domain_cache


def wmt_api_match_links(team, season):
    """Match-page URLs from wmt.games for a partner school, or []."""
    config = gender_config(team.get("gender", "womens"))
    team_id = int(team["ncaa_id"])
    domain = wmt_school_domains().get(team_id)
    if not domain:
        return []
    year = academic_end_year(season)
    response = requests.get(
        f"{WMT_STATS_SITE}/{domain}/stats", params={"year": year},
        headers=HEADERS, timeout=30,
    )
    response.raise_for_status()
    sport_team_id = None
    for anchor in BeautifulSoup(response.text, "html.parser").find_all("a", href=True):
        match = re.match(rf"/{re.escape(domain)}/stats/season/(\d+)", anchor["href"])
        if not match:
            continue
        label = anchor.get_text(" ", strip=True).lower()
        if config["wmt_label"] in label and config["wmt_anti_label"] not in label:
            sport_team_id = int(match.group(1))
            break
    if not sport_team_id:
        logger.debug("no %s team on wmt.games for %s %s", config["label"], team["team"], season)
        return []

    response = requests.get(
        f"{WMT_TEAMS_API}/{sport_team_id}/games", params={"per_page": 500},
        headers=HEADERS, timeout=60,
    )
    response.raise_for_status()
    games = (response.json() or {}).get("data") or []
    now = datetime.now(timezone.utc)
    links = []
    for game in games:
        if game.get("canceled") or game.get("postponed") or game.get("season_academic_year") != year:
            continue
        try:
            played = datetime.fromisoformat(
                str(game.get("game_date_utc") or game.get("game_date")).replace("Z", "+00:00")
            )
            if played > now:
                continue
        except (ValueError, TypeError):
            logger.debug("wmt.games game %s has no parseable date", game.get("id"))
        links.append(f"{WMT_STATS_SITE}/{domain}/stats/match/full/{game['id']}")
    return links


def wmt_boxscore_links(team, season):
    """Boxscore page URLs for a WMT team's season (schedule-page fallback)."""
    config = gender_config(team.get("gender", "womens"))
    base = URLBuilder.clean_base(team["url"])
    host = base.split("/sports/")[0]
    try:
        links = wmt_api_match_links(team, season)
        if links:
            return _dedupe(links)
    except requests.RequestException as exc:
        logger.debug("wmt.games API discovery failed for %s: %s", team["team"], exc)

    links = []
    fetched = False
    last_status = ""
    for url in (
        f"{base}/schedule/season/{season}/",
        f"{base}/schedule/{season}?path={config['wmt_path']}",
        f"{base}/schedule/{season}",
    ):
        try:
            response = requests.get(url, headers=BROWSER_HEADERS, timeout=30)
        except requests.RequestException as exc:
            last_status = type(exc).__name__
            continue
        fetched = fetched or response.status_code == 200
        if response.status_code != 200:
            last_status = response.status_code
            continue
        page_links = _schedule_links(BeautifulSoup(response.text, "html.parser"), host)
        links = page_links or links
        if page_links:
            break
    if not fetched:
        raise RuntimeError(f"schedule page returned {last_status}")
    return _dedupe(links)


def wmt_game_id(boxscore_url):
    """WMT game id from a boxscore page (anchor to wmt.games, else embedded JS)."""
    match = re.search(r"/stats/match/(?:full/)?(\d+)", boxscore_url)
    if match:
        return match.group(1)
    response = requests.get(boxscore_url, headers=BROWSER_HEADERS, timeout=30)
    soup = BeautifulSoup(response.text, "html.parser")
    tag = [
        anchor for anchor in soup.find_all("a", href=True)
        if "wmt.games" in anchor["href"] and "/stats/match/full/" in anchor["href"]
    ]
    if tag:
        return tag[0]["href"].split("/")[-1]
    matches = re.findall(r"/stats/match/(?:full/)?(\d+)", response.text)
    return matches[0] if matches else None


def fetch_wmt_game_json(game_id):
    """WMT game JSON, or raise GameUnavailable when play-by-play is absent."""
    response = requests.get(WMT_API.format(id=game_id), timeout=60)
    response.raise_for_status()
    game = response.json()
    if not isinstance(game, dict) or not isinstance(game.get("data"), dict):
        raise ValueError("WMT returned no game data")
    plays = (game.get("data") or {}).get("plays") or {}
    if "data" not in plays:
        raise GameUnavailable("WMT has no play-by-play for this game")
    return game


class GameUnavailable(Exception):
    pass


@dataclass
class GameOutcome:
    team_id: int
    team: str
    found: int = 0
    saved: int = 0
    skipped: int = 0
    failed: int = 0
    unavailable: int = 0
    unavailable_refs: List[str] = field(default_factory=list)
    failed_refs: List[str] = field(default_factory=list)
    method: str = ""
    error: Optional[str] = None
    files: List[Path] = field(default_factory=list)

    @property
    def status(self):
        if self.error:
            return "error"
        return "ok" if self.found else "zero"


class _NeedsBrowser(Exception):
    """Internal: requests discovery found nothing; use Playwright."""


class GameScraper:
    """Discover and download game JSON for teams/seasons."""

    def __init__(self, data_dir=None, gender="W", headed=False, skip_existing=False,
                 workers=6, on_team: Optional[Callable[[GameOutcome], None]] = None):
        self.gender = normalize_gender(gender)
        self.data_dir = resolve_game_data_dir(self.gender, data_dir)
        self.headed = headed
        self.skip_existing = skip_existing
        self.workers = workers
        self.on_team = on_team
        self.results: List[GameOutcome] = []
        self._pw = None
        self._browser = None

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        browser, self._browser = self._browser, None
        playwright, self._pw = self._pw, None
        try:
            if browser is not None:
                browser.close()
        finally:
            if playwright is not None:
                playwright.stop()

    def _get_browser(self):
        if self._browser is None:
            from playwright.sync_api import sync_playwright

            playwright = sync_playwright().start()
            try:
                browser = playwright.chromium.launch(headless=not self.headed)
            except BaseException as exc:
                playwright.stop()
                if "Executable doesn't exist" in str(exc):
                    raise RuntimeError(
                        "Playwright Chromium is not installed. "
                        "Run `uv run playwright install chromium`, then retry."
                    ) from exc
                raise
            self._pw, self._browser = playwright, browser
        return self._browser

    def discover(self, team, season):
        """Return (game refs, method) for a team: static first, then Playwright."""
        base_url = URLBuilder.clean_base(team["url"])
        try:
            ids = fetch_game_ids_static(base_url, season)
            if ids:
                return _dedupe(ids), "static"
        except requests.RequestException as exc:
            logger.debug("static stats page failed for %s: %s", team["team"], exc)
        ids = fetch_game_ids_playwright(
            self._get_browser(), f"{base_url.rstrip('/')}/stats/{season}"
        )
        return _dedupe(ids), "playwright"

    def _requests_discovery(self, team, season):
        team_id = int(team["ncaa_id"])
        try:
            wmt_domain = wmt_school_domains().get(team_id)
        except Exception as exc:
            logger.debug("wmt.games schools index unavailable for discovery: %s", exc)
            wmt_domain = None
        if wmt_domain:
            try:
                refs = wmt_boxscore_links(team, season)
                if refs:
                    return _dedupe(refs), "wmt"
            except requests.RequestException as exc:
                logger.debug("wmt.games discovery for %s %s: %s", team["team"], season, exc)
        try:
            ids = fetch_game_ids_static(team["url"], season)
        except requests.RequestException as exc:
            logger.debug("request discovery for %s: %s -> trying browser", team["team"], exc)
            raise _NeedsBrowser(team["team"]) from exc
        if ids:
            return _dedupe(ids), "static"
        config = gender_config(team.get("gender", self.gender))
        refs = _schedule_game_ids(team["url"], season, config["wmt_path"])
        if refs:
            return _dedupe(refs), "static"
        raise _NeedsBrowser(team["team"])

    def _fetch_one(self, team, season, ref, out_dir, domain,
                   method="static") -> Tuple[str, Optional[Path]]:
        cached_id = None
        if method == "wmt":
            match = re.search(r"/stats/match/(?:full/)?(\d+)", str(ref))
            cached_id = match.group(1) if match else None
        else:
            cached_id = str(ref).split("&")[0]
        if self.skip_existing and cached_id and (out_dir / f"{cached_id}.json").exists():
            return "skipped", None
        try:
            if method == "wmt":
                game_id = wmt_game_id(ref)
                game_json = fetch_wmt_game_json(game_id) if game_id is not None else None
            else:
                game_id = str(ref).split("&")[0]
                game_json = fetch_game_json(domain, game_id) if game_id else None
        except GameUnavailable:
            return "unavailable", None
        except (requests.RequestException, ValueError) as exc:
            logger.debug("game %s fetch failed: %s", ref, exc)
            return "failed", None
        if not game_id or game_json is None:
            return "failed", None
        if not valid_game_payload(game_json, team, season):
            logger.warning("Rejected game %s: sport, season, or participants did not match", game_id)
            return "failed", None
        path = out_dir / f"{game_id}.json"
        if self.skip_existing and path.exists():
            return "skipped", None
        out_dir.mkdir(parents=True, exist_ok=True)
        with open(path, "w", encoding="utf-8") as handle:
            json.dump(game_json, handle, ensure_ascii=False, indent=4)
        return "saved", path

    def scrape_all(self, teams, season, on_discovery=None) -> List[GameOutcome]:
        """Pipelined discovery and download; returns outcomes in completion order."""
        outcomes = [GameOutcome(team["ncaa_id"], team["team"]) for team in teams]
        discovered: List[Optional[Tuple[List[str], str]]] = [None] * len(teams)
        count = len(teams)

        def discover_job(index):
            try:
                return index, self._requests_discovery(teams[index], season), None
            except _NeedsBrowser as exc:
                return index, None, ("browser", exc)
            except Exception as exc:
                return index, None, ("error", exc)

        def fetch_job(index):
            refs = discovered[index][0] if discovered[index] else []
            if not refs:
                return index, []
            out_dir = self.data_dir / slugify(teams[index]) / season
            domain = urlparse(teams[index]["url"]).netloc
            return index, [
                (self._fetch_one(teams[index], season, ref, out_dir, domain, discovered[index][1]), ref)
                for ref in refs
            ]

        def finalize(index, per):
            outcome = outcomes[index]
            if discovered[index]:
                outcome.method = discovered[index][1]
                outcome.found = len(per)
            for (status, path), ref in per:
                if status == "saved":
                    outcome.saved += 1
                    outcome.files.append(path)
                elif status == "skipped":
                    outcome.skipped += 1
                elif status == "unavailable":
                    outcome.unavailable += 1
                    outcome.unavailable_refs.append(str(ref))
                else:
                    outcome.failed += 1
                    outcome.failed_refs.append(str(ref))
            self.results.append(outcome)
            if self.on_team is not None:
                self.on_team(outcome)

        from concurrent.futures import (
            FIRST_COMPLETED, ThreadPoolExecutor, as_completed, wait,
        )

        with ThreadPoolExecutor(max_workers=max(1, self.workers)) as pool:
            logger.info("discovering (requests/wmt): %s teams", count)
            pending = {}
            need_browser: List[int] = []
            done_requests = 0
            for future in as_completed([pool.submit(discover_job, i) for i in range(count)]):
                index, refs, error = future.result()
                if error is None:
                    discovered[index] = refs
                elif error[0] == "browser":
                    need_browser.append(index)
                else:
                    exc = error[1]
                    outcomes[index].error = str(exc).splitlines()[0] if str(exc) else type(exc).__name__
                done_requests += 1
                if on_discovery is not None:
                    on_discovery("requests", done_requests, count)

            for index, info in enumerate(discovered):
                if info is not None and info[0]:
                    pending[pool.submit(fetch_job, index)] = index

            if need_browser:
                logger.info("discovering (browser): %s teams, sequential", len(need_browser))
            for offset, index in enumerate(need_browser, 1):
                team = teams[index]
                try:
                    refs, method = self.discover(team, season)
                    discovered[index] = (refs, method)
                except Exception as exc:
                    detail = str(exc).splitlines()[0] if str(exc) else type(exc).__name__
                    outcomes[index].error = (
                        "Browser discovery timed out: " + detail
                        if type(exc).__name__ == "TimeoutError" else detail
                    )
                if discovered[index]:
                    pending[pool.submit(fetch_job, index)] = index
                    if pending:
                        done, _ = wait(set(pending), timeout=0, return_when=FIRST_COMPLETED)
                        for future in done:
                            index_done, per = future.result()
                            finalize(index_done, per)
                            del pending[future]
                if on_discovery is not None:
                    on_discovery(
                        "playwright",
                        done_requests - len(need_browser) + offset,
                        count,
                    )

            if pending:
                done, _ = wait(set(pending))
                for future in done:
                    index, per = future.result()
                    finalize(index, per)
            for index in range(count):
                if discovered[index] is None:
                    finalize(index, [])
        return self.results

    def scrape_team(self, team, season) -> GameOutcome:
        return self.scrape_all([team], season)[0]


def _team_name_variants(team):
    """Accepted participant names, including the form without a parenthetical."""
    values = {team.get("team", ""), team.get("stats_name", ""), *team.get("aliases", [])}
    variants = set()
    for value in values:
        value = (value or "").strip()
        if not value:
            continue
        variants.add(value)
        variants.add(re.sub(r"\s*\([^)]*\)$", "", value).strip())
    return variants


def valid_game_payload(payload, team, season):
    """Reject mismatched data using metadata exposed by the two providers."""
    season = normalize_season(season)
    start, end = season_window(season)
    if not isinstance(payload, dict):
        return False

    if "Game" in payload:
        game = payload["Game"]
        if not isinstance(game, dict):
            return False
        if str(game.get("Type", "")).lower() not in SIDEARM_GAME_TYPES:
            return False
        try:
            periods = int(game.get("PeriodsRegulation"))
        except (TypeError, ValueError):
            return False
        if periods != SIDEARM_REGULATION_PERIODS:
            return False
        try:
            played = datetime.strptime(game["Date"], "%m/%d/%Y").date()
        except (ValueError, KeyError, TypeError):
            return False
        if not (start <= played <= end):
            return False
        names = {
            normalize_name(game.get(side, {}).get("Name") or "")
            for side in ("HomeTeam", "VisitingTeam")
        }
        return any(
            normalize_name(name) in names for name in _team_name_variants(team)
        )

    game = payload.get("data")
    if not isinstance(game, dict):
        return False
    if game.get("season_academic_year") != academic_end_year(season):
        return False
    periods = game.get("periods_regulation")
    if periods is None:
        periods = (game.get("rules") or {}).get("periods_regulation")
    if periods is not None:
        try:
            if int(periods) != SIDEARM_REGULATION_PERIODS:
                return False
        except (TypeError, ValueError):
            return False
    competitors = game.get("competitors", [])
    if any(
        str(competitor.get("schoolId")) == str(team["ncaa_id"])
        for competitor in competitors
    ):
        return True
    competitor_names = {
        normalize_name(competitor.get("name") or competitor.get("schoolName") or "")
        for competitor in competitors
    }
    return any(
        normalize_name(name) in competitor_names for name in _team_name_variants(team)
    )
