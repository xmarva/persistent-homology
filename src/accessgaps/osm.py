"""Sites, homes and neighbourhood names from OpenStreetMap."""

from __future__ import annotations

import gzip
import hashlib
import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

import numpy as np

from .geo import Points

NOMINATIM = "https://nominatim.openstreetmap.org/search"
OVERPASS = "https://overpass-api.de/api/interpreter"
USER_AGENT = "accessgaps/0.1"
ATTRIBUTION = "© OpenStreetMap contributors (ODbL)"

HOUSES = {"house", "detached", "semidetached_house", "terrace", "bungalow", "farm"}
BLOCKS = {"apartments", "residential", "dormitory"}
GROSS_M2_PER_HOME = 100  # floor area incl. stairs and walls; see README, "How homes are counted"
DEFAULT_LEVELS = 2
DEFAULT_FOOTPRINT_M2 = 200


class OSMError(RuntimeError):
    """OpenStreetMap could not answer, or has nothing for this request."""


def _get(url: str, form: dict[str, str] | None = None, refresh: bool = False) -> object:
    """Fetch JSON, retrying when the server is busy and caching the answer on disk."""
    body = urllib.parse.urlencode(form).encode() if form else None
    root = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache") / "accessgaps"
    cached = root / (hashlib.sha256(url.encode() + b"\0" + (body or b"")).hexdigest() + ".json.gz")
    if cached.exists() and not refresh:
        return json.loads(gzip.decompress(cached.read_bytes()))

    headers = {"User-Agent": USER_AGENT, "Accept-Encoding": "gzip"}
    for wait in (5, 15, 45, None):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, body, headers), timeout=300) as r:
                raw = r.read()
                if r.headers.get("Content-Encoding") == "gzip":
                    raw = gzip.decompress(raw)
            data = json.loads(raw)
            break
        except urllib.error.HTTPError as e:
            busy, reason = e.code in (429, 502, 503, 504), f"HTTP {e.code}"
        except (OSError, ValueError) as e:
            busy, reason = True, str(e)
        host = urllib.parse.urlsplit(url).hostname
        if not busy or wait is None:
            raise OSMError(f"{host} did not answer ({reason}). Try again in a few minutes.")
        print(f"{host} is busy ({reason}), retrying in {wait} s", file=sys.stderr)
        time.sleep(wait)

    # Overpass reports a query that ran out of time or memory with status 200.
    if isinstance(data, dict) and "error" in str(data.get("remark", "")):
        raise OSMError(f"Overpass gave up on the query: {data['remark']}. Try a smaller area.")
    root.mkdir(parents=True, exist_ok=True)
    partial = cached.with_suffix(f".{os.getpid()}")
    partial.write_bytes(gzip.compress(json.dumps(data).encode()))
    partial.replace(cached)
    return data


def _overpass(query: str, refresh: bool) -> list[dict]:
    return _get(OVERPASS, {"data": f"[out:json][timeout:180];{query}"}, refresh)["elements"]


def find_area(place: str, refresh: bool = False) -> tuple[int, tuple[float, float, float, float], str]:
    """Overpass area id, (south, north, west, east) and full name of a city or district."""
    query = urllib.parse.urlencode({"q": place, "format": "jsonv2", "limit": 5})
    for hit in _get(f"{NOMINATIM}?{query}", refresh=refresh):
        base = {"relation": 3_600_000_000, "way": 2_400_000_000}.get(hit["osm_type"])
        if base and hit["category"] in ("boundary", "place"):
            return base + hit["osm_id"], tuple(map(float, hit["boundingbox"])), hit["display_name"]
    raise OSMError(f"OpenStreetMap has no area called {place!r}. Try adding the country.")


def tag_filter(tag: str) -> str:
    """Turn ``amenity=pharmacy`` (or just ``amenity``) into an Overpass filter."""
    key, equals, value = tag.partition("=")
    if not re.fullmatch(r"[\w:.-]+", key) or (equals and not re.fullmatch(r"[^\"\\\n]+", value)):
        raise ValueError(f"{tag!r} is not an OpenStreetMap tag like amenity=pharmacy")
    return f'["{key}"="{value}"]' if equals else f'["{key}"]'


def _position(e: dict) -> tuple[float, float]:
    if "geometry" in e:
        ring = e["geometry"][:-1] or e["geometry"]
        return sum(p["lat"] for p in ring) / len(ring), sum(p["lon"] for p in ring) / len(ring)
    at = e.get("center", e)
    return at["lat"], at["lon"]


def fetch_sites(
    box: tuple[float, float, float, float], tags: list[str], margin_m: float, refresh: bool = False
) -> Points:
    """Everything with any of ``tags``, including ``margin_m`` beyond the box.

    The margin matters: people near the edge of a city use services across the border.
    """
    south, north, west, east = box
    dlat = margin_m / 111_000
    dlon = dlat / max(0.01, float(np.cos(np.radians(max(abs(south), abs(north))))))
    bbox = f"({max(south - dlat, -90):.5f},{max(west - dlon, -180):.5f},{min(north + dlat, 90):.5f},{min(east + dlon, 180):.5f})"
    found = _overpass("(" + "".join(f"nwr{tag_filter(t)}{bbox};" for t in tags) + ");out tags center qt;", refresh)
    if not found:
        raise OSMError(f"OpenStreetMap has nothing tagged {' or '.join(tags)} there")
    at = np.array([_position(e) for e in found])
    return Points(at[:, 0], at[:, 1], name=[e["tags"].get("name", "") for e in found])


def _number(text: str | None) -> float:
    try:
        value = float(text)
    except (TypeError, ValueError):
        return 0.0
    return value if 0 < value < 10_000 else 0.0


def _footprint_m2(e: dict) -> float:
    if "geometry" not in e:
        return DEFAULT_FOOTPRINT_M2
    lat = np.radians([p["lat"] for p in e["geometry"]])
    lon = np.radians([p["lon"] for p in e["geometry"]])
    x, y = (lon - lon[0]) * np.cos(lat[0]) * 6_371_009, (lat - lat[0]) * 6_371_009
    return abs(float(np.dot(x[:-1], y[1:]) - np.dot(x[1:], y[:-1]))) / 2


def count_homes(e: dict) -> float:
    """Homes in a building: the tagged number of flats if there is one, else an estimate."""
    tags = e["tags"]
    if flats := _number(tags.get("building:flats")):
        return flats
    if tags["building"] in HOUSES:
        return 1
    if tags["building"] in BLOCKS:
        levels = _number(tags.get("building:levels")) or DEFAULT_LEVELS
        return max(1, round(_footprint_m2(e) * levels / GROSS_M2_PER_HOME))
    return 0


def fetch_homes(area: int, refresh: bool = False) -> tuple[Points, Points, int]:
    """Residential buildings weighted by homes, neighbourhood names, and the number of
    buildings left out because OpenStreetMap does not say what they are."""
    kinds = "|".join(sorted(HOUSES | BLOCKS))
    found = _overpass(
        f"area({area})->.a;"
        f'(way["building"~"^({kinds})$"](area.a);way["building"]["building:flats"](area.a););out tags geom qt;'
        f'(rel["building"~"^({kinds})$"](area.a);rel["building"]["building:flats"](area.a););out tags center qt;'
        'node["place"~"^(town|village|hamlet|suburb|quarter|neighbourhood)$"]["name"](area.a);out qt;'
        'way["building"="yes"][!"building:flats"](area.a);out count;',
        refresh,
    )
    buildings = [e for e in found if "building" in e["tags"]]
    names = [e for e in found if e["type"] == "node"]
    unknown = sum(int(e["tags"]["total"]) for e in found if e["type"] == "count")
    weight = np.array([count_homes(e) for e in buildings])
    if not weight.sum():
        raise OSMError(
            "OpenStreetMap has no residential buildings there. "
            "Supply your own with: accessgaps csv SITES --homes HOMES"
        )
    at = np.array([_position(e) for e in buildings])
    homes = Points(at[:, 0], at[:, 1], weight).merged()
    places = Points([e["lat"] for e in names], [e["lon"] for e in names], name=[e["tags"]["name"] for e in names])
    return homes, places, unknown
