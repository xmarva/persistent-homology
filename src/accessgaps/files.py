"""Read and write CSV and GeoJSON."""

from __future__ import annotations

import csv
import gzip
import json
from pathlib import Path

from .analysis import Analysis, NewSite
from .geo import Points

COLUMNS = {
    "lat": ("lat", "latitude", "y"),
    "lon": ("lon", "lng", "long", "longitude", "x"),
    "name": ("name", "title", "label"),
    "weight": ("homes", "weight", "population", "people", "count"),
}


def _open(path: Path, mode: str):
    opener = gzip.open if path.suffix == ".gz" else open
    return opener(path, mode + "t", encoding="utf-8-sig" if mode == "r" else "utf-8", newline="")


def read_points(path: str | Path) -> Points:
    """Read a CSV (optionally gzipped) with ``lat`` and ``lon`` columns.

    A ``name`` column and a ``homes``, ``population`` or ``weight`` column are optional.
    """
    path = Path(path)
    with _open(path, "r") as f:
        reader = csv.DictReader(f)
        header = {(h or "").strip().lower(): h for h in reader.fieldnames or []}
        column = {k: next((header[n] for n in names if n in header), None) for k, names in COLUMNS.items()}
        if not (column["lat"] and column["lon"]):
            raise ValueError(f"{path}: needs a 'lat' and a 'lon' column, found {', '.join(header) or 'nothing'}")
        lat, lon, weight, name = [], [], [], []
        for row in reader:
            try:
                lat.append(float(row[column["lat"]]))
                lon.append(float(row[column["lon"]]))
                weight.append(float(row[column["weight"]]) if column["weight"] else 1.0)
            except (TypeError, ValueError):
                raise ValueError(f"{path}, line {reader.line_num}: expected numbers, got {row}") from None
            name.append((row[column["name"]] or "") if column["name"] else "")
    try:
        return Points(lat, lon, weight, name)
    except ValueError as e:
        raise ValueError(f"{path}: {e}") from None


def write_points(path: str | Path, points: Points, columns: list[str]) -> None:
    """Write ``lat``, ``lon`` and any of ``name`` and ``homes``."""
    extra = {"name": points.name, "homes": [f"{w:g}" for w in points.weight]}
    with _open(Path(path), "w") as f:
        out = csv.writer(f)
        out.writerow(["lat", "lon", *columns])
        rows = zip(points.lat, points.lon, *(extra[c] for c in columns))
        out.writerows([f"{lat:.6f}", f"{lon:.6f}", *rest] for lat, lon, *rest in rows)


def write_geojson(path: str | Path, result: Analysis, added: list[NewSite]) -> None:
    """Write gaps and suggested sites as points for QGIS, Leaflet, geojson.io and so on."""

    def feature(lat: float, lon: float, **properties) -> dict:
        at = {"type": "Point", "coordinates": [round(lon, 6), round(lat, 6)]}
        return {"type": "Feature", "geometry": at, "properties": properties}

    unit = "km2" if result.unit == "km²" else result.unit
    features = [
        feature(
            g.lat, g.lon, kind="gap", rank=i, place=g.place, farthest_m=round(g.farthest_m),
            prominence_m=round(g.prominence_m), **{unit: round(g.weight, 2)},
        )
        for i, g in enumerate(result.gaps, 1)
    ] + [
        feature(s.lat, s.lon, kind="suggested_site", rank=i, place=s.place, **{unit: round(s.weight, 2)})
        for i, s in enumerate(added, 1)
    ]
    text = json.dumps({"type": "FeatureCollection", "features": features}, ensure_ascii=False, indent=1)
    Path(path).write_text(text, encoding="utf-8")
