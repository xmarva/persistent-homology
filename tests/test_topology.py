import numpy as np
import pytest
from scipy.spatial import cKDTree

from accessgaps.topology import find_peaks, neighbour_edges

LINE = np.array([[i, i + 1] for i in range(8)])


def test_peaks_and_saddles_of_a_skyline():
    #                  0  1  2  3  4  5  6  7  8
    height = np.array([1, 5, 3, 9, 2, 7, 6, 8, 0.5])
    peaks = find_peaks(height, LINE, floor=0)
    assert [(p.vertex, p.height, p.saddle) for p in peaks] == [(3, 9, 0), (7, 8, 2), (5, 7, 6), (1, 5, 3)]


def test_low_prominence_is_folded_into_the_higher_neighbour():
    height = np.array([1, 5, 3, 9, 2, 7, 6, 8, 0.5])
    peaks = find_peaks(height, LINE, floor=0, min_prominence=3)
    assert [(p.vertex, p.members.tolist()) for p in peaks] == [(3, [0, 1, 2, 3, 4]), (7, [5, 6, 7, 8])]


def test_floor_separates_peaks_that_only_meet_below_it():
    height = np.array([1, 5, 3, 9, 2, 7, 6, 8, 0.5])
    peaks = find_peaks(height, LINE, floor=2.5, min_prominence=100)
    assert [(p.vertex, p.saddle) for p in peaks] == [(3, 2.5), (7, 2.5)]


@pytest.mark.parametrize("min_prominence", [0, 0.1, 0.5])
def test_every_point_above_the_floor_has_exactly_one_peak(min_prominence):
    rng = np.random.default_rng(1)
    xy, height = rng.random((800, 2)), rng.random(800)
    peaks = find_peaks(height, neighbour_edges(xy, 0.06), 0.4, min_prominence)
    members = np.concatenate([p.members for p in peaks])
    assert sorted(members) == np.flatnonzero(height > 0.4).tolist()
    for p in peaks:
        assert height[p.members].max() == p.height == height[p.vertex]


def test_same_clusters_as_gudhi_tomato():
    pytest.importorskip("gudhi")
    from gudhi.clustering.tomato import Tomato

    rng = np.random.default_rng(5)
    xy = rng.random((3000, 2))
    height = cKDTree(rng.random((25, 2))).query(xy)[0]
    edges = neighbour_edges(xy, 0.05)
    near = [[i] for i in range(len(xy))]
    for a, b in edges:
        near[a].append(b)
        near[b].append(a)
    theirs = Tomato(graph_type="manual", density_type="manual", merge_threshold=0.02).fit(near, weights=height)

    peaks = find_peaks(height, edges, floor=-1, min_prominence=0.02)
    assert len(peaks) == theirs.n_clusters_ > 10
    assert all(p.prominence >= 0.02 for p in peaks)
    groups = {frozenset(p.members.tolist()) for p in peaks}
    assert groups == {frozenset(np.flatnonzero(theirs.labels_ == c).tolist()) for c in range(theirs.n_clusters_)}


def test_ties_and_plateaus():
    peaks = find_peaks(np.ones(9), LINE, floor=0)
    assert len(peaks) == 1 and len(peaks[0].members) == 9


def test_edges_of_degenerate_point_sets():
    assert neighbour_edges(np.zeros((1, 2)), 1).shape == (0, 2)
    assert neighbour_edges(np.array([[0.0, 0], [3, 4]]), 5).tolist() == [[0, 1]]
    line = np.column_stack([np.array([3.0, 0, 2, 1, 9]), np.zeros(5)])
    assert sorted(map(sorted, neighbour_edges(line, 2).tolist())) == [[0, 2], [1, 3], [2, 3]]
    square_twice = np.array([[0.0, 0], [0, 1], [1, 0], [1, 1], [1, 1]])
    assert set(neighbour_edges(square_twice, 1).ravel()) == {0, 1, 2, 3, 4}


@pytest.mark.parametrize("seed", [0, 1, 2])
def test_matches_gudhi_alpha_complex(seed):
    """By Alexander duality our peaks are the holes (H1) in a union of growing discs.

    GUDHI computes those exactly from the sites alone; we sample distance on a grid.
    """
    gudhi = pytest.importorskip("gudhi")
    sites = np.random.default_rng(seed).random((100, 2)) * 1000
    step, noise = 5, 10

    tree = gudhi.AlphaComplex(points=sites).create_simplex_tree()
    tree.compute_persistence()
    holes = np.sqrt(tree.persistence_intervals_in_dimension(1))
    holes = holes[holes[:, 1] - holes[:, 0] > noise]

    axis = np.arange(-200, 1200 + step, step)
    grid = np.stack(np.meshgrid(axis, axis), axis=-1).reshape(-1, 2).astype(float)
    peaks = find_peaks(cKDTree(sites).query(grid)[0], neighbour_edges(grid, 1.5 * step), 0, noise / 2)
    inside = (np.abs(grid - 500) < 700).all(axis=1)  # peaks on the rim are cut-off slopes
    ours = np.array([(p.saddle, p.height) for p in peaks if inside[p.vertex]])

    assert len(holes) >= 10
    for hole in holes:
        nearest = ours[np.abs(ours - hole).max(axis=1).argmin()]
        assert nearest == pytest.approx(hole, abs=step)
    # ... and nothing that GUDHI does not have, beyond what the grid spacing can blur.
    assert (ours[:, 1] - ours[:, 0] > noise + 2 * step).sum() <= len(holes)
