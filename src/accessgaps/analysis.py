"""Who is too far from a service, where they live, and what would help most."""

from __future__ import annotations

import heapq
from dataclasses import dataclass

import numpy as np
from scipy.spatial import ConvexHull, Delaunay, QhullError, cKDTree

from .geo import LocalMap, Points
from .topology import find_peaks, neighbour_edges


@dataclass(frozen=True)
class Gap:
    """One separate area whose homes are all farther than ``reach`` from a service."""

    lat: float  #: a home in the middle of the gap
    lon: float
    weight: float  #: homes (or people, or km²) in the gap
    farthest_m: float  #: distance to a service from the worst-placed home
    prominence_m: float  #: how much closer you must get to a service to leave the gap
    members: np.ndarray  #: indices into ``Analysis.homes``
    place: str = ""  #: nearest named neighbourhood, when known


@dataclass(frozen=True)
class CriticalSite:
    site: int  #: index into ``Analysis.sites``
    weight: float  #: homes that rely on this site alone


@dataclass(frozen=True)
class NewSite:
    lat: float
    lon: float
    weight: float  #: homes newly brought within reach, given the sites added before it
    place: str = ""


@dataclass
class Analysis:
    sites: Points
    homes: Points
    reach: float
    unit: str
    distance: np.ndarray  #: metres from each home to its nearest site
    gaps: list[Gap]
    places: Points | None
    _map: LocalMap

    @property
    def total(self) -> float:
        return float(self.homes.weight.sum())

    @property
    def beyond(self) -> float:
        """Homes farther than ``reach`` from every site."""
        return float(self.homes.weight[self.distance > self.reach].sum())

    @property
    def share_within(self) -> float:
        return 1 - self.beyond / self.total

    def critical_sites(self, limit: int = 5) -> list[CriticalSite]:
        """Sites whose closure would push the most homes out of reach."""
        d, nearest = cKDTree(self._map.to_xy(self.sites)).query(self._map.to_xy(self.homes), k=2)
        alone = (d[:, 0] <= self.reach) & (d[:, 1] > self.reach)
        weight = np.bincount(nearest[alone, 0], self.homes.weight[alone], minlength=len(self.sites))
        best = np.argsort(-weight, kind="stable")[:limit]
        return [CriticalSite(int(i), float(weight[i])) for i in best if weight[i] > 0]

    def suggest(self, count: int) -> list[NewSite]:
        """Greedily pick homes to put new sites next to, to bring the most homes within reach.

        Candidates are existing homes, thinned to one per ``reach / 10`` square. Among
        those candidates the greedy choice covers at least 63% of what the best possible
        choice would (Nemhauser, Wolsey and Fisher, 1978).
        """
        xy, weight = self._map.to_xy(self.homes), self.homes.weight
        needy = np.flatnonzero((self.distance > self.reach) & (weight > 0))
        if count < 1 or not len(needy):
            return []
        tree = cKDTree(xy[needy])
        near = np.flatnonzero(tree.query(xy, distance_upper_bound=self.reach)[0] <= self.reach)
        near = near[np.argsort(-weight[near], kind="stable")]
        cell = np.floor(xy[near] / (self.reach / 10)).astype(int)
        near = near[np.unique(cell, axis=0, return_index=True)[1]]

        left = weight[needy].copy()

        def gain(home: int) -> float:
            return float(left[tree.query_ball_point(xy[home], self.reach)].sum())

        # Gains only shrink as homes get covered, so a stale value is an upper bound.
        queue = [(-gain(h), int(h)) for h in near]
        heapq.heapify(queue)
        chosen: list[NewSite] = []
        while queue and len(chosen) < count:
            _, home = heapq.heappop(queue)
            now = gain(home)
            if queue and now < -queue[0][0]:
                heapq.heappush(queue, (-now, home))
                continue
            if now <= 0:
                break
            left[tree.query_ball_point(xy[home], self.reach)] = 0
            lat, lon = float(self.homes.lat[home]), float(self.homes.lon[home])
            chosen.append(NewSite(lat, lon, now, _nearest_place(self.places, self._map, lat, lon)))
        return chosen


def _nearest_place(places: Points | None, local: LocalMap, lat: float, lon: float) -> str:
    if places is None or not len(places):
        return ""
    offset = local.to_xy(places) - local.to_xy(Points([lat], [lon]))
    return places.name[int(np.hypot(*offset.T).argmin())]


def _area_grid(local: LocalMap, sites: Points, cells: int = 20_000) -> tuple[Points, float]:
    """Cover the convex hull of the sites with a square grid, weighted in km²."""
    xy = local.to_xy(sites)
    try:
        area = ConvexHull(xy).volume
    except (QhullError, ValueError):
        raise ValueError("without homes, at least three sites that are not in a line are needed") from None
    step = float(np.sqrt(area / cells))
    axes = [np.arange(lo + step / 2, hi, step) for lo, hi in zip(xy.min(axis=0), xy.max(axis=0))]
    grid = np.stack(np.meshgrid(*axes), axis=-1).reshape(-1, 2)
    grid = grid[Delaunay(xy).find_simplex(grid) >= 0]
    return local.to_points(grid, np.full(len(grid), step**2 / 1e6)), step


def analyse(
    sites: Points,
    homes: Points | None = None,
    *,
    reach: float = 1000,
    min_prominence: float | None = None,
    places: Points | None = None,
    unit: str = "homes",
) -> Analysis:
    """Find the gaps in the coverage of ``homes`` by ``sites``.

    ``reach`` is the farthest a home may be from a site, in metres, and still count as
    served. Two gaps are reported separately if crossing from one to the other brings
    you at least ``min_prominence`` metres closer to a site (default: a quarter of
    ``reach``). Without ``homes``, the area between the sites is analysed instead.
    """
    if not np.isfinite(reach) or reach <= 0:
        raise ValueError("reach must be a positive number of metres")
    if min_prominence is None:
        min_prominence = reach / 4
    if not len(sites):
        raise ValueError("there are no sites to measure the distance to")

    link = reach / 2  # homes farther apart than this are not in the same neighbourhood
    if homes is None:
        local = LocalMap(sites)
        homes, step = _area_grid(local, sites)
        link, unit = max(link, 1.5 * step), "km²"
    else:
        homes = homes.merged()
        if not len(homes) or homes.weight.sum() <= 0:
            raise ValueError("there are no homes to analyse")
        local = LocalMap(homes)

    xy = local.to_xy(homes)
    distance = cKDTree(local.to_xy(sites)).query(xy)[0]
    gaps = []
    for peak in find_peaks(distance, neighbour_edges(xy, link), reach, min_prominence):
        weight = homes.weight[peak.members]
        if weight.sum() <= 0:
            continue
        centre = np.average(xy[peak.members], axis=0, weights=weight)
        middle = peak.members[np.hypot(*(xy[peak.members] - centre).T).argmin()]
        lat, lon = float(homes.lat[middle]), float(homes.lon[middle])
        place = _nearest_place(places, local, lat, lon)
        gaps.append(Gap(lat, lon, float(weight.sum()), peak.height, peak.prominence, peak.members, place))
    gaps.sort(key=lambda g: (-g.weight, -g.farthest_m))
    return Analysis(sites, homes, float(reach), unit, distance, gaps, places, local)
