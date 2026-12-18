"""Soccer field parsing shared by roster and profile pages."""

from __future__ import annotations

import re
import unicodedata
from typing import Any, Dict, Optional, Tuple

from ncaa_soccer.config import season_forms


def normalize_name(value: str) -> str:
    """Normalize a school/team name for matching."""
    value = unicodedata.normalize("NFKD", value or "").encode("ascii", "ignore").decode()
    value = value.lower().replace("&", "and").replace("saint", "st").replace("state", "st")
    return re.sub(r"[^a-z0-9]", "", value)


class FieldExtractors:
    """Common utilities for extracting player fields from text and HTML."""

    _YEAR_FORMS = {
        "freshman", "sophomore", "junior", "senior", "graduate",
        "redshirt freshman", "redshirt sophomore", "redshirt junior",
        "redshirt senior",
    }

    @staticmethod
    def clean_text(text: str) -> str:
        if not text:
            return ""
        return re.sub(r"\s+", " ", text).strip()

    @staticmethod
    def clean_field_labels(text: str) -> str:
        """Strip a leading label such as ``Hometown:`` from a value."""
        text = FieldExtractors.clean_text(text)
        return re.sub(
            r"^(?:position|pos\.?|height|ht\.?|class|cl\.?|year|yr\.?|major|"
            r"hometown(?:\s*/\s*(?:last|high)\s*school)?|high school|hs|"
            r"previous school|last school|academic year)\s*:\s*",
            "",
            text,
            flags=re.I,
        )

    @staticmethod
    def school_value_key(value: str) -> str:
        return re.sub(r"\W+", "", FieldExtractors.clean_text(value).casefold())

    @staticmethod
    def school_values_match(first: str, second: str) -> bool:
        first_key = FieldExtractors.school_value_key(first)
        return bool(first_key) and first_key == FieldExtractors.school_value_key(second)

    @staticmethod
    def dedupe_school_fields(store) -> bool:
        """Clear ``previous_school`` when it duplicates ``high_school``."""
        is_dict = isinstance(store, dict)
        high_school = ((store.get("high_school") or "") if is_dict
                       else (getattr(store, "high_school", "") or ""))
        previous_school = ((store.get("previous_school") or "") if is_dict
                           else (getattr(store, "previous_school", "") or ""))
        if not FieldExtractors.school_values_match(high_school, previous_school):
            return False
        if is_dict:
            store["previous_school"] = ""
        else:
            setattr(store, "previous_school", "")
        return True

    @staticmethod
    def reclassify_high_school_from_previous(store) -> bool:
        """Move an explicitly high-school-like ``previous_school`` value."""
        is_dict = isinstance(store, dict)

        def get(field_name: str) -> str:
            return ((store.get(field_name) or "") if is_dict
                    else (getattr(store, field_name, "") or ""))

        def put(field_name: str, value: str) -> None:
            if is_dict:
                store[field_name] = value
            else:
                setattr(store, field_name, value)

        if get("high_school") or not get("previous_school"):
            return False
        value = FieldExtractors.clean_text(get("previous_school"))
        marker = (
            r"(?:\bH\.?S\.?\b|High School|Secondary School|Grammar School|"
            r"Preparatory School|Prep School|Academy|Gymnasium|Lyceum|"
            r"\bSchool(?:\s+of\b|\b))"
        )
        if not re.search(marker, value, re.IGNORECASE):
            return False

        slash = re.match(rf"^(.+?{marker})\s*/\s*(.+)$", value, re.IGNORECASE)
        if slash:
            put("high_school", FieldExtractors.clean_text(slash.group(1)))
            put("previous_school", FieldExtractors.clean_text(slash.group(2)))
            return True

        transfer_suffix = re.match(
            rf"^(.+?{marker})\s+\(((?:UC\s+.+)|(?:.*University.*))\)$",
            value,
            re.IGNORECASE,
        )
        if transfer_suffix:
            put("high_school", FieldExtractors.clean_text(transfer_suffix.group(1)))
            put("previous_school", FieldExtractors.clean_text(transfer_suffix.group(2)))
            return True

        put("high_school", value)
        put("previous_school", "")
        return True

    @staticmethod
    def extract_jersey_number(text: str) -> str:
        if not text:
            return ""
        patterns = [
            r"Jersey Number[:\s]+(\d+)",
            r"#(\d{1,2})\b",
            r"No\.?[:\s]*(\d{1,2})\b",
            r"\b(\d{1,2})\s+(?=[A-Z])",
            r"^\s*(\d{1,2})\s*$",
        ]
        for pattern in patterns:
            match = re.search(pattern, text)
            if match:
                return match.group(1)
        return ""

    @staticmethod
    def extract_height(text: str) -> str:
        if not text:
            return ""
        patterns = [
            r"(\d+['\′]\s*\d+[\"\″']{1,2}(?:\s*/\s*\d+\.\d+m)?)",
            r"(\d+['\′]\s*\d+[\"\″']{1,2})",
            r"\b([4-7]-\d{1,2})\b",
            r"(\d+\.\d+m)",
            r"Height:\s*([^\,\n]+)",
        ]
        for pattern in patterns:
            match = re.search(pattern, text)
            if match:
                return match.group(1).strip()
        return ""

    @staticmethod
    def normalize_position(value: str) -> str:
        """Normalize one position or a slash-separated multi-position code."""
        value = FieldExtractors.clean_text(value)
        if not value:
            return ""
        if "/" in value:
            parts = [
                FieldExtractors.extract_position(part) or FieldExtractors.clean_text(part)
                for part in value.split("/")
            ]
            return "/".join(part for part in parts if part)
        return FieldExtractors.extract_position(value)

    @staticmethod
    def extract_position(text: str) -> str:
        """Normalize soccer positions to GK, D, M, or F."""
        if not text:
            return ""
        text = text.strip()
        match = re.search(
            r"\b(GK|G|GOALKEEPER|GOALIE|"
            r"D|DEF|DF|DEFENSE|DEFENDER|B|BACK|CB|LB|RB|LCB|RCB|FB|LWB|RWB|"
            r"M|MF|MID|MIDFIELDER|MIDFIELD|CM|CDM|CAM|DM|AM|LM|RM|"
            r"F|FW|FOR|FORWARD|ST|STRIKER|A|ATT|ATTACK|ATTACKER|W|WING|WINGER|"
            r"LW|RW|O|OFFENSE)\b",
            text,
            re.IGNORECASE,
        )
        if match:
            pos = match.group(1).upper()
            if pos in ("GK", "G", "GOALKEEPER", "GOALIE"):
                return "GK"
            if pos in (
                "D", "DEF", "DF", "DEFENSE", "DEFENDER", "B", "BACK",
                "CB", "LB", "RB", "LCB", "RCB", "FB", "LWB", "RWB",
            ):
                return "D"
            if pos in (
                "M", "MF", "MID", "MIDFIELDER", "MIDFIELD",
                "CM", "CDM", "CAM", "DM", "AM", "LM", "RM",
            ):
                return "M"
            if pos in (
                "F", "FW", "FOR", "FORWARD", "ST", "STRIKER", "A", "ATT",
                "ATTACK", "ATTACKER", "W", "WING", "WINGER", "LW", "RW",
                "O", "OFFENSE",
            ):
                return "F"
            return pos

        upper = text.upper()
        if "GOALKEEPER" in upper or "GOALIE" in upper or "KEEPER" in upper:
            return "GK"
        if "DEFENSE" in upper or "DEFENDER" in upper or "DEFENCE" in upper or "BACK" in upper:
            return "D"
        if "MIDFIELDER" in upper or "MIDFIELD" in upper:
            return "M"
        if (
            "FORWARD" in upper or "STRIKER" in upper
            or "ATTACK" in upper or "OFFENSE" in upper
        ):
            return "F"
        return ""

    @staticmethod
    def normalize_academic_year(year_text: str) -> str:
        if not year_text:
            return ""
        year_map = {
            "1": "Freshman", "2": "Sophomore", "3": "Junior",
            "4": "Senior", "5": "Graduate",
            "Fr": "Freshman", "Fr.": "Freshman", "FR": "Freshman",
            "So": "Sophomore", "So.": "Sophomore", "SO": "Sophomore",
            "Jr": "Junior", "Jr.": "Junior", "JR": "Junior",
            "Sr": "Senior", "Sr.": "Senior", "SR": "Senior",
            "Gr": "Graduate", "Gr.": "Graduate", "GR": "Graduate",
            "R-Fr": "Redshirt Freshman", "R-Fr.": "Redshirt Freshman",
            "R-So": "Redshirt Sophomore", "R-So.": "Redshirt Sophomore",
            "R-Jr": "Redshirt Junior", "R-Jr.": "Redshirt Junior",
            "R-Sr": "Redshirt Senior", "R-Sr.": "Redshirt Senior",
            "1st": "Freshman", "First": "Freshman",
            "2nd": "Sophomore", "Second": "Sophomore",
            "3rd": "Junior", "Third": "Junior",
            "4th": "Senior", "Fourth": "Senior",
            "5th": "Graduate", "Fifth": "Graduate",
        }
        if year_text in year_map:
            return year_map[year_text]
        key = year_text.strip().rstrip(".")
        for k, v in year_map.items():
            if k.rstrip(".").lower() == key.lower():
                return v
        stripped = re.sub(r"\s*years?\s*$", "", key, flags=re.IGNORECASE).strip()
        if stripped and stripped.lower() != key.lower():
            for k, v in year_map.items():
                if k.rstrip(".").lower() == stripped.lower():
                    return v
        return year_text

    @staticmethod
    def looks_like_year(text: str) -> bool:
        if not text:
            return False
        cleaned = FieldExtractors.clean_text(text)
        if cleaned.lower() in FieldExtractors._YEAR_FORMS:
            return True
        return FieldExtractors.normalize_academic_year(cleaned) != cleaned

    @staticmethod
    def extract_hometown_parts(hometown_text: str) -> Tuple[str, str]:
        if not hometown_text:
            return ("", "")
        match = re.match(r"([^/]+?)\s*/\s*(.+)", hometown_text)
        if match:
            return (match.group(1).strip(), match.group(2).strip())
        match = re.match(r"(.+?)\s*\(([^)]+)\)\s*$", hometown_text)
        if match:
            return (match.group(1).strip(), match.group(2).strip())
        return (hometown_text.strip(), "")

    @staticmethod
    def match_bio_label(label: str) -> Optional[str]:
        if not label:
            return None
        norm = re.sub(r"[^a-z0-9 ]", " ", label.lower())
        words = set(norm.split())

        def has(*tokens: str) -> bool:
            return any(t in words for t in tokens)

        if has("hometown") or "home town" in norm:
            return "hometown"
        if "previous school" in norm or "last school" in norm or has("transfer"):
            return "previous_school"
        if "high school" in norm or has("hs"):
            return "high_school"
        if has("position", "positions", "pos"):
            return "position"
        if has("height", "heights", "ht"):
            return "height"
        if has("class", "classes", "year", "years", "yr", "yrs", "eligibility", "cl"):
            return "year"
        if has("major", "majors", "academic"):
            return "major"
        return None

    @staticmethod
    def _dict_key(store: Dict[str, Any], field_name: str) -> str:
        if field_name == "year":
            for key in ("academic_year", "class", "year"):
                if key in store:
                    return key
            return "class"
        return field_name

    @staticmethod
    def apply_bio_field(store, label: str, value: str) -> bool:
        """Fill an empty field from a labeled bio pair. Never overwrites."""
        value = FieldExtractors.clean_text(value)
        if not value or value == "-":
            return False
        field_name = FieldExtractors.match_bio_label(label)
        if not field_name:
            return False

        is_dict = isinstance(store, dict)

        def get(f: str) -> str:
            key = FieldExtractors._dict_key(store, f) if is_dict else f
            return (store.get(key) or "") if is_dict else (getattr(store, f, "") or "")

        def put(f: str, v: str) -> None:
            key = FieldExtractors._dict_key(store, f) if is_dict else f
            if is_dict:
                store[key] = v
            else:
                setattr(store, f, v)

        if field_name == "position":
            if not get("position"):
                put("position", FieldExtractors.normalize_position(value))
                return True
        elif field_name == "height":
            if not get("height"):
                put("height", FieldExtractors.extract_height(value) or value)
                return True
        elif field_name == "year":
            if not get("year"):
                put("year", FieldExtractors.normalize_academic_year(value))
                return True
        elif field_name == "major":
            if not get("major"):
                put("major", value)
                return True
        elif field_name == "hometown":
            changed = False
            hometown, hs = FieldExtractors.extract_hometown_parts(value)
            if hometown and not get("hometown"):
                put("hometown", hometown)
                changed = True
            if hs and not get("high_school"):
                put("high_school", hs)
                if FieldExtractors.school_values_match(hs, get("previous_school")):
                    put("previous_school", "")
                changed = True
            return changed
        elif field_name == "high_school":
            if not get("high_school"):
                put("high_school", value)
                if FieldExtractors.school_values_match(value, get("previous_school")):
                    put("previous_school", "")
                return True
        elif field_name == "previous_school":
            if not get("previous_school"):
                if FieldExtractors.school_values_match(value, get("high_school")):
                    return False
                put("previous_school", value)
                return True
        return False


def _extract_bio_high_school_candidate(html) -> Optional[Tuple[str, str]]:
    """Return a conservative high-school candidate from a labeled bio section."""
    for heading in html.find_all(["strong", "b", "h3", "h4", "h5"]):
        label = FieldExtractors.clean_text(heading.get_text())
        if not re.match(r"^high school(?:\s*/\s*club)?\s*:", label, re.IGNORECASE):
            continue
        text = FieldExtractors.clean_text(heading.parent.get_text(" ", strip=True))
        text = re.sub(r"^high school(?:\s*/\s*club)?\s*:\s*", "", text, flags=re.IGNORECASE)
        patterns = (
            r"\b(?:at|attended|graduated from)\s+"
            r"([A-Z][^.…;]{1,80}?(?:High School|Secondary School|Grammar School|"
            r"Prep(?:aratory)? School|Academy|Gymnasium|College))\b",
            r"\bwith\s+([A-Z][A-Za-z0-9&.\'’ -]{2,60}?)(?=\s*(?:…|\.\.\.|;|"
            r",?\s+(?:where|and was|named|was)))",
        )
        for pattern in patterns:
            match = re.search(pattern, text)
            if match:
                candidate = FieldExtractors.clean_text(match.group(1)).strip(" ,.;:-")
                if candidate and not candidate.lower().startswith(("the team", "her team")):
                    return candidate, text[:500]
    return None


def parse_player_profile(html, store, audit: Optional[Dict[str, Any]] = None) -> bool:
    """Extract bio fields from a parsed player profile page into a store."""
    changed = False

    bio_section = html.find("div", class_="sidearm-roster-player-bio")
    if bio_section:
        for item in bio_section.find_all("div", class_="sidearm-roster-player-bio-item"):
            label_elem = item.find("span", class_="sidearm-roster-player-bio-label")
            value_elem = item.find("span", class_="sidearm-roster-player-bio-value")
            if label_elem and value_elem:
                if FieldExtractors.apply_bio_field(store, label_elem.get_text(), value_elem.get_text()):
                    changed = True

    for dl_section in html.find_all("dl"):
        for dt in dl_section.find_all("dt"):
            dd = dt.find_next_sibling("dd")
            if dd and FieldExtractors.apply_bio_field(store, dt.get_text(), dd.get_text()):
                changed = True

    for table in html.find_all("table", class_="sidearm-table"):
        for row in table.find_all("tr"):
            cells = row.find_all(["th", "td"])
            if len(cells) >= 2:
                if FieldExtractors.apply_bio_field(store, cells[0].get_text(), cells[1].get_text()):
                    changed = True

    for label_elem in html.find_all("span", class_="sidearm-roster-player-field-label"):
        value_elem = label_elem.find_next_sibling()
        if value_elem and FieldExtractors.apply_bio_field(
                store, label_elem.get_text(), value_elem.get_text()):
            changed = True

    # Newer Sidearm profile layouts use a title/value pair inside
    # span.profile-field-content or a small label plus a value span.
    for field_el in html.find_all(class_="profile-field-content"):
        label_el = field_el.find(class_="profile-field-content__title")
        value_el = field_el.find(class_="profile-field-content__value")
        if label_el and value_el:
            if FieldExtractors.apply_bio_field(store, label_el.get_text(), value_el.get_text()):
                changed = True

    for label_el in html.find_all(class_="profile-fields-item__label"):
        value_el = label_el.find_next_sibling(class_="profile-fields-item__value")
        if value_el is None:
            parent = label_el.parent
            value_el = parent.find(class_="profile-fields-item__value") if parent else None
        if value_el and FieldExtractors.apply_bio_field(
                store, label_el.get_text(), value_el.get_text()):
            changed = True

    is_dict = isinstance(store, dict)
    current_high_school = ((store.get("high_school") or "") if is_dict
                           else (getattr(store, "high_school", "") or ""))
    if not current_high_school:
        candidate = _extract_bio_high_school_candidate(html)
        if candidate:
            value, evidence = candidate
            if FieldExtractors.apply_bio_field(store, "High School", value):
                changed = True
                if audit is not None:
                    audit.setdefault("low_confidence_fields", {})["high_school"] = {
                        "value": value,
                        "source": "profile_biography",
                        "evidence": evidence,
                    }

    if FieldExtractors.reclassify_high_school_from_previous(store):
        changed = True
    if FieldExtractors.dedupe_school_fields(store):
        changed = True
    return changed


class SeasonVerifier:
    """Confirm the season on a team-site roster page."""

    @staticmethod
    def verify_season_on_page(html, season: str) -> bool:
        candidates = []
        if getattr(html, "title", None) and html.title.get_text():
            candidates.append(html.title.get_text())
        for tag in html.find_all(["h1", "h2", "h3"]):
            candidates.append(tag.get_text())
        text = " ".join(candidates)
        if not text.strip():
            text = html.get_text()
        forms = season_forms(season)
        if any(form in text for form in forms):
            return True
        return False
