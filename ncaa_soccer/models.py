"""Soccer roster and game data models."""

from __future__ import annotations

from dataclasses import asdict, dataclass, field
from typing import Any, Dict, Optional


@dataclass
class Player:
    team_id: int
    team: str
    season: str
    division: str = ""
    player_id: Optional[str] = None
    name: str = ""
    jersey: str = ""
    position: str = ""
    height: str = ""
    year: str = ""
    major: str = ""
    hometown: str = ""
    high_school: str = ""
    previous_school: str = ""
    url: str = ""

    def to_dict(self) -> Dict[str, Any]:
        data = asdict(self)
        data["academic_year"] = data.pop("year", "")
        return data


@dataclass
class TeamResult:
    """Outcome of scraping one team's roster."""

    players: list[Player] = field(default_factory=list)
    status: str = "empty"  # ok | empty | http_error | error
    detail: str = ""
