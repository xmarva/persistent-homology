"""Points on the Earth, and a flat map to measure them on."""

from __future__ import annotations

from dataclasses import dataclass, field

import numpy as np

MAX_RADIUS_M = 500_000


@dataclass
class Points:
    """Locations with a weight each (homes, people, km²) and optional names."""

    lat: np.ndarray
    lon: np.ndarray
    weight: np.ndarray | None = None
    name: list[str] = field(default_factory=list)

    def __post_init__(self) -> None:
        self.lat = np.asarray(self.lat, dtype=float)
        self.lon = np.asarray(self.lon, dtype=float)
        n = len(self.lat)
        self.weight = np.ones(n) if self.weight is None else np.asarray(self.weight, dtype=float)
        self.name = list(self.name) or [""] * n
        if not len(self.lon) == len(self.weight) == len(self.name) == n:
            raise ValueError("lat, lon, weight and name must have the same length")
        if not (np.isfinite(self.lat).all() and np.isfinite(self.lon).all()):
            raise ValueError("coordinates must be finite numbers")
        if n and (np.abs(self.lat).max() > 90 or np.abs(self.lon).max() > 180):
            raise ValueError("latitude must be within ±90 and longitude within ±180")
        if not (np.isfinite(self.weight).all() and (self.weight >= 0).all()):
            raise ValueError("weights must be finite and not negative")

    def __len__(self) -> int:
        return len(self.lat)

    def merged(self) -> Points:
        """Add up the weights of points that share a location (to about 10 cm)."""
        key = np.round(np.column_stack([self.lat, self.lon]), 6)
        _, first, inverse = np.unique(key, axis=0, return_index=True, return_inverse=True)
        weight = np.bincount(inverse.ravel(), self.weight, minlength=len(first))
        return Points(self.lat[first], self.lon[first], weight, [self.name[i] for i in first])


class LocalMap:
    """Azimuthal equidistant projection, in metres, centred on the given points."""

    def __init__(self, points: Points) -> None:
        lat, lon = np.radians(points.lat), np.radians(points.lon)
        x, y, z = (np.cos(lat) * np.cos(lon)).mean(), (np.cos(lat) * np.sin(lon)).mean(), np.sin(lat).mean()
        self.lat0, self.lon0 = np.arctan2(z, np.hypot(x, y)), np.arctan2(y, x)
        # Radius of the sphere that fits the WGS84 ellipsoid best at this latitude.
        a, e2 = 6378137.0, 0.00669437999014
        self.radius = a * np.sqrt(1 - e2) / (1 - e2 * np.sin(self.lat0) ** 2)

    def to_xy(self, points: Points) -> np.ndarray:
        lat, dlon = np.radians(points.lat), np.radians(points.lon) - self.lon0
        x = np.cos(lat) * np.sin(dlon)
        y = np.cos(self.lat0) * np.sin(lat) - np.sin(self.lat0) * np.cos(lat) * np.cos(dlon)
        front = np.sin(self.lat0) * np.sin(lat) + np.cos(self.lat0) * np.cos(lat) * np.cos(dlon)
        s = np.hypot(x, y)
        if len(s) and (front.min() <= 0 or s.max() * self.radius > MAX_RADIUS_M):
            raise ValueError("points are spread over more than 1,000 km; analyse one region at a time")
        scale = np.divide(np.arcsin(np.minimum(s, 1)), s, out=np.ones_like(s), where=s > 0)
        return np.column_stack([x, y]) * (self.radius * scale)[:, None]

    def to_points(self, xy: np.ndarray, weight: np.ndarray | None = None) -> Points:
        c = np.hypot(xy[:, 0], xy[:, 1]) / self.radius
        sinc = np.divide(np.sin(c), c, out=np.ones_like(c), where=c > 0)
        x, y = (xy / self.radius * sinc[:, None]).T
        lat = np.arcsin(np.clip(np.cos(c) * np.sin(self.lat0) + y * np.cos(self.lat0), -1, 1))
        lon = self.lon0 + np.arctan2(x, np.cos(self.lat0) * np.cos(c) - y * np.sin(self.lat0))
        return Points(np.degrees(lat), (np.degrees(lon) + 180) % 360 - 180, weight)
