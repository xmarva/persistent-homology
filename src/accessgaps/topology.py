"""Persistent homology of "how far is the nearest service?".

Treat the distance from each home to its nearest service as a height. Badly served
areas are then mountains, and every separate mountain is a separate gap in coverage.

Lower a water level from the highest home downwards. A gap is *born* at its peak and
*dies* at the saddle where it meets a higher one. That is zero-dimensional persistent
homology of the superlevel sets, and peak minus saddle is the gap's prominence. Bumps
with little prominence are folded into the mountain they lean on.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
from scipy.spatial import Delaunay, QhullError


@dataclass(frozen=True)
class Peak:
    vertex: int  #: index of the highest point
    height: float  #: height at which the component is born
    saddle: float  #: height at which it joins a higher peak, or the floor if it never does
    members: np.ndarray  #: points that belong to this peak and to no other

    @property
    def prominence(self) -> float:
        return self.height - self.saddle


def neighbour_edges(xy: np.ndarray, max_length: float) -> np.ndarray:
    """Delaunay edges no longer than ``max_length``, as an (m, 2) index array."""
    n = len(xy)
    if n < 2:
        return np.empty((0, 2), dtype=int)
    try:
        if n < 4:
            raise QhullError("too few points")
        tri = Delaunay(xy)
        s = tri.simplices
        # Qhull leaves out points that all but coincide with another; tie them to it.
        edges = np.vstack([s[:, [0, 1]], s[:, [1, 2]], s[:, [0, 2]], tri.coplanar[:, [0, 2]]])
        edges = np.unique(np.sort(edges, axis=1), axis=0)
    except QhullError:
        if n < 4:
            edges = np.array([(i, j) for i in range(n) for j in range(i + 1, n)])
        else:  # points on a line: each one neighbours the next
            axis = np.linalg.svd(xy - xy.mean(axis=0), full_matrices=False)[2][0]
            order = np.argsort(xy @ axis, kind="stable")
            edges = np.column_stack([order[:-1], order[1:]])
    length = np.linalg.norm(xy[edges[:, 0]] - xy[edges[:, 1]], axis=1)
    return edges[length <= max_length]


def find_peaks(
    height: np.ndarray, edges: np.ndarray, floor: float, min_prominence: float = 0.0
) -> list[Peak]:
    """Split the points above ``floor`` into peaks, highest first.

    This is ToMATo clustering (Chazal, Guibas, Oudot and Skraba, 2013): each point
    follows its highest neighbour uphill, and a peak less prominent than
    ``min_prominence`` is folded into the higher one it runs into. A peak that meets
    nothing higher above the floor is always kept. Every point above the floor belongs
    to exactly one peak, so per-peak totals add up to the overall total.
    """
    height = np.asarray(height, dtype=float)
    n = len(height)
    above = np.flatnonzero(height > floor)
    if not len(above):
        return []

    kept = edges[(height[edges] > floor).all(axis=1)] if len(edges) else np.empty((0, 2), int)
    both = np.vstack([kept, kept[:, ::-1]])
    both = both[np.argsort(both[:, 0], kind="stable")]
    start = np.searchsorted(both[:, 0], np.arange(n + 1))
    neighbour = both[:, 1]

    order = above[np.argsort(-height[above], kind="stable")]
    rank = np.full(n, n)
    rank[order] = np.arange(len(order))  # 0 is the highest; also breaks ties

    # Two forests over the same points. In both, the root of a tree is its highest point.
    component = np.arange(n)  # everything connected so far; gives the saddles
    cluster = np.arange(n)  # the same, but prominent peaks stay apart; gives the members
    saddle: dict[int, float] = {}

    def find(parent: np.ndarray, i: int) -> int:
        while parent[i] != i:
            parent[i] = parent[parent[i]]
            i = parent[i]
        return i

    for v in order:
        higher = [u for u in neighbour[start[v] : start[v + 1]] if rank[u] < rank[v]]
        if not higher:
            continue

        elder, *younger = sorted({find(component, u) for u in higher}, key=rank.__getitem__)
        component[v] = elder
        for peak in younger:
            component[peak] = elder
            saddle[peak] = height[v]

        uphill = cluster[v] = find(cluster, min(higher, key=rank.__getitem__))
        for other in {find(cluster, u) for u in higher} - {uphill}:
            top, low = sorted((uphill, other), key=rank.__getitem__)
            if height[low] - height[v] < min_prominence:
                cluster[low] = uphill = top

    label = np.array([find(cluster, v) for v in above])
    return [
        Peak(int(p), float(height[p]), float(saddle.get(p, floor)), above[label == p])
        for p in sorted(set(label.tolist()), key=rank.__getitem__)
    ]
