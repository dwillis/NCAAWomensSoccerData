"""Roster scraping from Sidearm and WMT athletics sites."""

from __future__ import annotations

import logging
from typing import Dict, List, Optional
from urllib.parse import urljoin

from bs4 import BeautifulSoup

from ncaa_soccer.browser import (
    PROFILE_WAIT_SELECTOR,
    ROSTER_WAIT_SELECTOR,
    build_fetcher,
)
from ncaa_soccer.config import URLBuilder, TeamConfig
from ncaa_soccer.models import Player, TeamResult
from ncaa_soccer.parsing import FieldExtractors, SeasonVerifier, parse_player_profile

logger = logging.getLogger(__name__)


class StandardScraper:
    """Scrape player rosters from the layouts used by soccer sites."""

    PROFILE_FIELDS = ("hometown", "high_school", "previous_school", "height", "position", "year")

    def __init__(self, fetcher=None, fetch_mode: str = "auto",
                 profiles_mode: str = "missing", scrape_profiles: Optional[bool] = None,
                 concurrency: int = 6, per_host: int = 3,
                 delay_min: float = 0.3, delay_max: float = 0.8,
                 content_wait_ms: int = 8000):
        if scrape_profiles is not None:
            profiles_mode = "always" if scrape_profiles else "never"
        self.profiles_mode = profiles_mode
        if fetcher is not None:
            self.fetcher = fetcher
        else:
            self.fetcher = build_fetcher(
                fetch_mode, max_concurrency=concurrency, max_per_host=per_host,
                min_delay=delay_min, max_delay=delay_max,
                content_wait_ms=content_wait_ms,
            )

    def close(self) -> None:
        if self.fetcher:
            self.fetcher.close()

    @classmethod
    def _needs_profile(cls, player: Player) -> bool:
        return any(not getattr(player, field, "") for field in cls.PROFILE_FIELDS)

    @staticmethod
    def _referer_for(url: str) -> Optional[str]:
        return url.split("/sports")[0] if "/sports" in url else None

    def scrape_team(self, team: Dict, season: str) -> TeamResult:
        result = self.scrape_rosters([team], season)[0]
        if result.status == "ok":
            self.enrich_profiles(result.players)
        return result

    def scrape_rosters(self, teams: List[Dict], season: str,
                       division: str = "") -> List[TeamResult]:
        """Fetch and parse rosters for several teams concurrently."""
        entries = []
        for team in teams:
            gender = team.get("gender", "womens")
            cfg = TeamConfig.get_config(gender, team["ncaa_id"])
            fmt = cfg.get("url_format", "default")
            url = team.get("roster_url") or URLBuilder.build_url(team["url"], season, fmt)
            entries.append([team, url, self._referer_for(team["url"]) or team["url"]])
        original_urls = [entry[1] for entry in entries]

        results = list(self.fetcher.fetch_many(
            [(entry[1], entry[2]) for entry in entries],
            wait_selector=ROSTER_WAIT_SELECTOR,
        ))

        variants = {
            entry[0]["ncaa_id"]: URLBuilder.variants(entry[0]["url"], season)
            for entry in entries
        }
        attempts = {entry[0]["ncaa_id"]: 0 for entry in entries}

        def retry_wave(indices):
            items = []
            for index in indices:
                team = entries[index][0]
                options = variants[team["ncaa_id"]]
                attempts[team["ncaa_id"]] += 1
                next_url = options[min(attempts[team["ncaa_id"]], len(options) - 1)]
                items.append((next_url, entries[index][2]))
                entries[index][1] = next_url
            waved = self.fetcher.fetch_many(items, wait_selector=ROSTER_WAIT_SELECTOR)
            for offset, index in enumerate(indices):
                results[index] = waved[offset]

        # Retry 404s through every URL variant.
        while True:
            todo = [
                i for i, (status, _html) in enumerate(results)
                if status == 404 and attempts[entries[i][0]["ncaa_id"]] < len(
                    variants[entries[i][0]["ncaa_id"]]
                ) - 1
            ]
            if not todo:
                break
            retry_wave(todo)

        parsed = [
            self._parse_roster_result(entries[i][0], season, division, *results[i])
            for i in range(len(entries))
        ]

        # Some sites answer the classic URL with 200 but serve the wrong
        # sport/season. Retry empty results with the season-specific form.
        todo = [
            i for i, result in enumerate(parsed)
            if not result.players and results[i][0] == 200
            and "/roster/season/" not in entries[i][1]
        ]
        if todo:
            items = []
            for index in todo:
                team = entries[index][0]
                year_url = URLBuilder.build_url(team["url"], season, "season_path")
                items.append((year_url, entries[index][2]))
                entries[index][1] = year_url
            waved = self.fetcher.fetch_many(items, wait_selector=ROSTER_WAIT_SELECTOR)
            for offset, index in enumerate(todo):
                results[index] = waved[offset]
                parsed[index] = self._parse_roster_result(
                    entries[index][0], season, division, *waved[offset]
                )

        # Bot-protected sites often need the sport page (and its challenge
        # cookie) loaded before the roster URL will render.
        todo = [i for i, result in enumerate(parsed) if not result.players]
        if todo:
            warm_items = [
                (entries[i][0]["url"], entries[i][2]) for i in todo
            ]
            self.fetcher.fetch_many(
                warm_items, wait_selector="a[href*='roster']", wait_ms=10000
            )
            items = []
            for index in todo:
                url = (
                    entries[index][1] if results[index][0] == 200
                    else original_urls[index]
                )
                items.append((url, entries[index][2]))
                entries[index][1] = url
            waved = self.fetcher.fetch_many(items, wait_selector=ROSTER_WAIT_SELECTOR)
            for offset, index in enumerate(todo):
                results[index] = waved[offset]
                parsed[index] = self._parse_roster_result(
                    entries[index][0], season, division, *waved[offset]
                )
        return parsed

    def _parse_roster_result(self, team: Dict, season: str, division: str,
                             status: int, html) -> TeamResult:
        team_name = team["team"]
        if status != 200 or not html:
            return TeamResult(players=[], status="http_error", detail=f"HTTP {status}")
        soup = BeautifulSoup(html, "html.parser")
        if not SeasonVerifier.verify_season_on_page(soup, season):
            logger.warning("%s: page does not confirm season %s; parsing anyway", team_name, season)
        players = self._extract_players(
            soup,
            team["ncaa_id"],
            team_name,
            season,
            division or team.get("division", ""),
            team["url"],
        )
        if not players:
            return TeamResult(players=[], status="empty", detail="no players parsed")
        for player in players:
            FieldExtractors.reclassify_high_school_from_previous(player)
            FieldExtractors.dedupe_school_fields(player)
        logger.info("%s: %s players", team_name, len(players))
        return TeamResult(players=players, status="ok")

    def enrich_profiles(self, players: List[Player]) -> None:
        if self.profiles_mode == "never":
            return
        targets = [
            player for player in players
            if player.url and (self.profiles_mode == "always" or self._needs_profile(player))
        ]
        if not targets:
            return
        logger.info("Enriching %s player profiles", len(targets))
        items = [(player.url, self._referer_for(player.url)) for player in targets]
        results = self.fetcher.fetch_many(items, wait_selector=PROFILE_WAIT_SELECTOR)
        for player, (status, html) in zip(targets, results):
            if status == 200 and html:
                try:
                    parse_player_profile(BeautifulSoup(html, "html.parser"), player)
                except Exception as exc:
                    logger.warning("Profile parse failed for %s: %s", player.name, exc)

    def _extract_players(self, html, team_id: int, team_name: str, season: str,
                         division: str, base_url: str) -> List[Player]:
        roster_items = html.find_all("li", class_="sidearm-roster-player")
        if not roster_items:
            for extractor in (
                self._extract_list_items,
                self._extract_player_list_items,
                self._extract_card_items,
                self._extract_roster_cards,
                self._extract_person_cards,
            ):
                players = extractor(html, team_id, team_name, season, division, base_url)
                if players:
                    return players
            return self._extract_players_from_table(
                html, team_id, team_name, season, division, base_url
            )

        players = []
        for item in roster_items:
            try:
                jersey_elem = item.find("span", class_="sidearm-roster-player-jersey-number")
                jersey = FieldExtractors.clean_text(jersey_elem.get_text()) if jersey_elem else ""

                name_elem = item.find("h3") or item.find("h2")
                if name_elem:
                    name_link = name_elem.find("a", href=True)
                    if name_link:
                        name = FieldExtractors.clean_text(name_link.get_text())
                        profile_url = self._absolute_url(base_url, name_link["href"])
                    else:
                        name = FieldExtractors.clean_text(name_elem.get_text())
                        profile_url = ""
                else:
                    name = ""
                    profile_url = ""

                position = year = hometown = high_school = height = ""
                major = previous_school = ""

                def text(selector):
                    node = item.select_one(selector)
                    return FieldExtractors.clean_text(node.get_text()) if node else ""

                position = FieldExtractors.normalize_position(
                    text(".sidearm-roster-player-position")
                )
                height = FieldExtractors.extract_height(
                    text(".sidearm-roster-player-height")
                ) or text(".sidearm-roster-player-height")
                year = FieldExtractors.normalize_academic_year(
                    text(".sidearm-roster-player-academic-year")
                ) or text(".sidearm-roster-player-academic-year")
                hometown, split_high_school = FieldExtractors.extract_hometown_parts(
                    text(".sidearm-roster-player-hometown")
                )
                high_school = text(".sidearm-roster-player-highschool") or split_high_school
                previous_school = text(".sidearm-roster-player-previous-school")
                major = text(".sidearm-roster-player-major")

                for meta in item.find_all("div", class_="sidearm-roster-player-custom-fields"):
                    label_elem = meta.find("span", class_="sidearm-roster-player-custom-field-label")
                    value_elem = meta.find("span", class_="sidearm-roster-player-custom-field-value")
                    if label_elem and value_elem:
                        label = FieldExtractors.clean_text(label_elem.get_text())
                        value = FieldExtractors.clean_text(value_elem.get_text())
                        field_name = FieldExtractors.match_bio_label(label)
                        if field_name == "position" and not position:
                            position = FieldExtractors.normalize_position(value)
                        elif field_name == "year" and not year:
                            year = FieldExtractors.normalize_academic_year(value)
                        elif field_name == "hometown" and not hometown:
                            hometown, hs = FieldExtractors.extract_hometown_parts(value)
                            if hs and not high_school:
                                high_school = hs
                        elif field_name == "high_school" and not high_school:
                            high_school = value
                        elif field_name == "previous_school" and not previous_school:
                            previous_school = value
                        elif field_name == "height" and not height:
                            height = FieldExtractors.extract_height(value)
                        elif field_name == "major" and not major:
                            major = value

                players.append(Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=name, jersey=jersey, position=position, height=height,
                    year=year, major=major, hometown=hometown,
                    high_school=high_school, previous_school=previous_school,
                    url=profile_url,
                ))
            except Exception as exc:
                logger.warning("Error parsing player in %s: %s", team_name, exc)
        return players

    @staticmethod
    def _absolute_url(base_url: str, href: str) -> str:
        if not href:
            return ""
        return urljoin(base_url if base_url.endswith("/") else base_url + "/", href)

    def _extract_list_items(self, html, team_id, team_name, season, division, base_url):
        players = []
        for item in html.find_all("li", class_="roster-list-item"):
            try:
                jersey_elem = item.find(class_="roster-list-item__jersey-number")
                jersey = FieldExtractors.extract_jersey_number(
                    FieldExtractors.clean_text(jersey_elem.get_text())
                ) if jersey_elem else ""
                if not jersey:
                    continue
                name_link = item.find("a", class_="roster-list-item__title", href=True)
                if not name_link:
                    continue
                player = Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=FieldExtractors.clean_text(name_link.get_text()),
                    jersey=jersey, url=self._absolute_url(base_url, name_link["href"]),
                )
                for field in item.find_all(class_="roster-player-list-profile-field"):
                    modifier = next(
                        (c.split("--", 1)[1] for c in (field.get("class") or []) if "--" in c),
                        "",
                    )
                    if modifier:
                        FieldExtractors.apply_bio_field(
                            player, modifier.replace("-", " "), field.get_text()
                        )
                players.append(player)
            except Exception as exc:
                logger.warning("Error parsing list item in %s: %s", team_name, exc)
        return players

    def _extract_player_list_items(self, html, team_id, team_name, season, division, base_url):
        players = []
        for item in html.find_all("li", class_="player-list-item"):
            try:
                jersey_elem = item.find(class_="player-list-item__jersey-number")
                jersey = FieldExtractors.extract_jersey_number(
                    FieldExtractors.clean_text(jersey_elem.get_text())
                ) if jersey_elem else ""
                if not jersey:
                    continue
                name_link = (
                    item.find("a", class_="player-list-item__title-link", href=True)
                    or item.find("a", class_="player-list-item__title", href=True)
                )
                if not name_link:
                    continue
                player = Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=FieldExtractors.clean_text(name_link.get_text()),
                    jersey=jersey, url=self._absolute_url(base_url, name_link["href"]),
                )
                pos_elem = item.find(class_="player-list-item__position")
                if pos_elem:
                    raw_pos = FieldExtractors.clean_text(pos_elem.get_text())
                    player.position = FieldExtractors.normalize_position(raw_pos)
                for field_el in item.find_all(class_="profile-field-content"):
                    label_el = field_el.find(class_="profile-field-content__title")
                    value_el = field_el.find(class_="profile-field-content__value")
                    if label_el and value_el:
                        FieldExtractors.apply_bio_field(player, label_el.get_text(), value_el.get_text())
                players.append(player)
            except Exception as exc:
                logger.warning("Error parsing player list item in %s: %s", team_name, exc)
        return players

    def _extract_card_items(self, html, team_id, team_name, season, division, base_url):
        players = []
        for item in html.find_all(class_="roster-card-item"):
            try:
                name_link = (
                    item.find("a", class_="roster-card-item__title-link", href=True)
                    or item.find("a", class_="roster-card-item__title--link", href=True)
                    or item.find("a", class_="roster-card-item__title", href=True)
                )
                if not name_link:
                    continue
                jersey_elem = item.find(class_=[
                    "roster-card-item__jersey-number",
                    "roster-card-jersey-number",
                    "roster-card-item__number",
                ])
                jersey = FieldExtractors.extract_jersey_number(
                    FieldExtractors.clean_text(jersey_elem.get_text())
                ) if jersey_elem else ""
                if not jersey:
                    continue
                player = Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=FieldExtractors.clean_text(name_link.get_text()),
                    jersey=jersey, url=self._absolute_url(base_url, name_link["href"]),
                )
                pos_elem = item.find(class_="roster-card-item__position")
                if pos_elem:
                    raw_pos = FieldExtractors.clean_text(pos_elem.get_text())
                    player.position = FieldExtractors.normalize_position(raw_pos)
                for field_el in item.find_all(class_="profile-field-content"):
                    label_el = field_el.find(class_="profile-field-content__title")
                    value_el = field_el.find(class_="profile-field-content__value")
                    if label_el and value_el:
                        FieldExtractors.apply_bio_field(player, label_el.get_text(), value_el.get_text())
                for field_el in item.find_all(class_="roster-player-card-profile-field"):
                    label_el = field_el.find(class_="roster-player-card-profile-field__label")
                    values = field_el.find_all(class_="roster-player-card-profile-field__value")
                    if label_el:
                        for value in values:
                            FieldExtractors.apply_bio_field(player, label_el.get_text(), value.get_text())
                    else:
                        for value in values:
                            self._apply_unlabeled_value(player, value.get_text())
                for box in item.find_all(class_="roster-card-component__profile-box"):
                    for value in box.find_all(["strong", "span"]):
                        self._apply_unlabeled_value(player, value.get_text())
                players.append(player)
            except Exception as exc:
                logger.warning("Error parsing card item in %s: %s", team_name, exc)
        return players

    def _extract_roster_cards(self, html, team_id, team_name, season, division, base_url):
        players = []
        for item in html.find_all(class_="roster-card"):
            try:
                name_link = (
                    item.find("a", class_="roster-card__title-link", href=True)
                    or item.find("a", class_="roster-card__title", href=True)
                    or item.find("a", href=True)
                )
                if not name_link:
                    continue
                jersey_elem = (
                    item.find(class_="roster-card__jersey-number")
                    or item.find(class_="roster-card-jersey-number")
                )
                jersey = FieldExtractors.extract_jersey_number(
                    FieldExtractors.clean_text(jersey_elem.get_text())
                ) if jersey_elem else ""
                if not jersey:
                    continue
                player = Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=FieldExtractors.clean_text(name_link.get_text()),
                    jersey=jersey, url=self._absolute_url(base_url, name_link["href"]),
                )
                pos_elem = item.find(class_="roster-card__position")
                if pos_elem:
                    player.position = FieldExtractors.normalize_position(
                        FieldExtractors.clean_text(pos_elem.get_text())
                    )
                for field_el in item.find_all(class_="roster-player-card-profile-field"):
                    label_el = field_el.find(
                        class_="roster-player-card-profile-field__label"
                    )
                    values = field_el.find_all(
                        class_="roster-player-card-profile-field__value"
                    )
                    if label_el:
                        for value in values:
                            FieldExtractors.apply_bio_field(
                                player, label_el.get_text(), value.get_text()
                            )
                    else:
                        for value in values:
                            self._apply_unlabeled_value(player, value.get_text())
                players.append(player)
            except Exception as exc:
                logger.warning("Error parsing roster card in %s: %s", team_name, exc)
        return players

    @staticmethod
    def _apply_unlabeled_value(player: Player, value: str) -> None:
        value = FieldExtractors.clean_text(value)
        if not value:
            return
        if not player.height and FieldExtractors.extract_height(value):
            player.height = FieldExtractors.extract_height(value)
            return
        if not player.year and FieldExtractors.looks_like_year(value):
            player.year = FieldExtractors.normalize_academic_year(value)
            return
        if not player.position and "," not in value and len(value) <= 20:
            pos = FieldExtractors.normalize_position(value)
            if pos:
                player.position = pos
                return
        if not player.hometown and "," in value:
            hometown, hs = FieldExtractors.extract_hometown_parts(value)
            if hometown:
                player.hometown = hometown
            if hs and not player.high_school:
                player.high_school = hs
            return
        if not player.high_school and player.hometown:
            player.high_school = value

    def _extract_person_cards(self, html, team_id, team_name, season, division, base_url):
        container = html.find(class_="c-rosterpage__players") or html
        players = []
        seen = set()
        for item in container.find_all(class_="s-person-card"):
            try:
                name_link = item.find("a", href=True)
                heading = item.find("h3")
                if not (name_link and heading):
                    continue
                profile_url = self._absolute_url(base_url, name_link["href"])
                if profile_url in seen:
                    continue
                seen.add(profile_url)
                stamp = item.find(class_="s-stamp__text")
                jersey = FieldExtractors.extract_jersey_number(
                    FieldExtractors.clean_text(self._text_without_sr_only(stamp))
                ) if stamp else ""
                if not jersey:
                    continue
                player = Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=FieldExtractors.clean_text(heading.get_text()),
                    jersey=jersey, url=profile_url,
                )
                for label_el in item.find_all(class_="sr-only"):
                    leaf = label_el.parent
                    if leaf is None:
                        continue
                    FieldExtractors.apply_bio_field(
                        player, label_el.get_text(), self._text_without_sr_only(leaf)
                    )
                players.append(player)
            except Exception as exc:
                logger.warning("Error parsing person card in %s: %s", team_name, exc)
        return players

    @staticmethod
    def _text_without_sr_only(element) -> str:
        clone = BeautifulSoup(str(element), "html.parser")
        for sr in clone.find_all(class_="sr-only"):
            sr.decompose()
        return FieldExtractors.clean_text(clone.get_text())

    @staticmethod
    def _row_is_header(row) -> bool:
        return bool(row.find("th")) and not row.find("td")

    def _extract_players_from_table(self, html, team_id: int, team_name: str, season: str,
                                    division: str, base_url: str) -> List[Player]:
        players = []
        table = html.find("table", class_="sidearm-table")
        if table is None:
            table = next(
                (
                    candidate for candidate in html.find_all("table")
                    if candidate.find(class_="roster-table-cell-name")
                    or candidate.find(class_="table__roster-name")
                ),
                None,
            )
        if table is None:
            table = html.find("table")
        if not table:
            return players
        header_row = table.find("thead")
        if header_row:
            header_row = header_row.find("tr") or header_row
        else:
            header_row = table.find("tr")
        if not header_row:
            return players

        headers = [FieldExtractors.clean_text(th.get_text()) for th in header_row.find_all(["th", "td"])]
        headers_lower = [header.lower() for header in headers]
        bio_fields = [FieldExtractors.match_bio_label(header) for header in headers]

        def field_idx(name):
            return next((i for i, field in enumerate(bio_fields) if field == name), None)

        name_idx = next(
            (i for i, header in enumerate(headers_lower)
             if "name" in header or "player" in header), None
        )
        jersey_idx = next(
            (i for i, header in enumerate(headers_lower)
             if "#" in header or "number" in header or "jersey" in header
             or header.rstrip(".") == "no"), None
        )
        pos_idx = field_idx("position")
        year_idx = field_idx("year")
        height_idx = field_idx("height")
        hometown_idx = field_idx("hometown")
        hs_idx = field_idx("high_school")
        prev_idx = field_idx("previous_school")

        tbody = table.find("tbody") or table
        rows = tbody.find_all("tr")
        if rows and self._row_is_header(rows[0]):
            rows = rows[1:]

        for row in rows:
            cols = row.find_all(["td", "th"])
            if len(cols) < 2:
                continue

            def cell_value(index: int) -> str:
                return FieldExtractors.clean_field_labels(
                    FieldExtractors.clean_text(cols[index].get_text())
                )

            try:
                name = profile_url = ""
                if name_idx is not None and name_idx < len(cols):
                    name_cell = cols[name_idx]
                    name_link = name_cell.find("a", href=True)
                    if name_link:
                        name = FieldExtractors.clean_text(name_link.get_text())
                        profile_url = self._absolute_url(base_url, name_link["href"])
                    else:
                        name = FieldExtractors.clean_text(name_cell.get_text())
                jersey = ""
                if jersey_idx is not None and jersey_idx < len(cols):
                    jersey = cell_value(jersey_idx)
                    jersey = FieldExtractors.extract_jersey_number(jersey) or jersey
                position = ""
                if pos_idx is not None and pos_idx < len(cols):
                    position = FieldExtractors.normalize_position(cell_value(pos_idx))
                year = ""
                if year_idx is not None and year_idx < len(cols):
                    year = FieldExtractors.normalize_academic_year(cell_value(year_idx))
                height = ""
                if height_idx is not None and height_idx < len(cols):
                    height_text = cell_value(height_idx)
                    height = FieldExtractors.extract_height(height_text) or height_text
                hometown = high_school = ""
                if hometown_idx is not None and hometown_idx < len(cols):
                    hometown, hs = FieldExtractors.extract_hometown_parts(
                        cell_value(hometown_idx)
                    )
                    if hs:
                        high_school = hs
                if hs_idx is not None and hs_idx < len(cols):
                    high_school = cell_value(hs_idx)
                previous_school = ""
                if prev_idx is not None and prev_idx < len(cols):
                    previous_school = cell_value(prev_idx)
                if not name and not jersey:
                    continue
                players.append(Player(
                    team_id=team_id, team=team_name, season=season, division=division,
                    name=name, jersey=jersey, position=position, height=height,
                    year=year, hometown=hometown, high_school=high_school,
                    previous_school=previous_school, url=profile_url,
                ))
            except Exception as exc:
                logger.warning("Error parsing table row in %s: %s", team_name, exc)
        return players


def fetch(team, season, use_playwright: bool = False, profiles_mode: str = "missing",
          fetcher=None) -> list[Player]:
    """Fetch one team's roster (convenience for callers and tests)."""
    mode = "browser" if use_playwright else "requests"
    scraper = StandardScraper(fetcher=fetcher, fetch_mode=mode, profiles_mode=profiles_mode)
    try:
        result = scraper.scrape_team(team, season)
        if result.status != "ok":
            raise ValueError(result.detail or "No players found")
        return result.players
    finally:
        scraper.close()
