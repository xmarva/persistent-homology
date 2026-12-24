"""Interactive map: one HTML file with the results inside, basemap loaded from the web."""

from __future__ import annotations

import json
from importlib.resources import files
from pathlib import Path

import numpy as np

from .analysis import Analysis, NewSite


def write_map(
    path: str | Path, result: Analysis, added: list[NewSite], title: str, top: int = 10, attribution: str = ""
) -> None:
    def rows(points, *columns) -> list[list]:
        return np.column_stack([points.lon.round(5), points.lat.round(5), *columns]).tolist()

    digits = 2 if result.unit == "km²" else 0
    data = {
        "title": title,
        "unit": result.unit,
        "reach": result.reach,
        "total": round(result.total, digits),
        "beyond": round(result.beyond, digits),
        "attribution": attribution,
        "homes": rows(result.homes, result.distance.round()),
        "sites": [[lon, lat, name] for (lon, lat), name in zip(rows(result.sites), result.sites.name)],
        "gaps": [[g.lon, g.lat, round(g.weight, digits), round(g.farthest_m), g.place] for g in result.gaps[:top]],
        "smaller": [len(result.gaps[top:]), round(sum(g.weight for g in result.gaps[top:]), digits)],
        "critical": [[c.site, round(c.weight, digits)] for c in result.critical_sites()],
        "added": [[s.lon, s.lat, round(s.weight, digits), s.place] for s in added],
    }
    # "<" cannot appear in the script block, or a name such as "</script>" would end it.
    text = json.dumps(data, ensure_ascii=False, separators=(",", ":")).replace("<", "\\u003c")
    page = files(__package__).joinpath("map.html").read_text(encoding="utf-8")
    Path(path).write_text(page.replace("__DATA__", text), encoding="utf-8")
