import numpy as np
import pytest

from accessgaps import Points, analyse
from accessgaps.geo import LocalMap


@pytest.mark.parametrize(
    "a, b, metres",  # geodesics on WGS84, computed with pyproj
    [
        ((49.11, 16.43), (49.29, 16.73), 29643.7),
        ((0.0, 30.0), (0.5, 30.5), 78451.2),
        ((64.0, -22.5), (64.3, -21.5), 59051.4),
        ((-33.9, 151.0), (-33.7, 151.3), 35550.8),
        ((10.0, 179.8), (10.2, -179.8), 49107.1),
    ],
)
def test_distances_match_the_ellipsoid(a, b, metres):
    points = Points([a[0], b[0]], [a[1], b[1]])
    xy = LocalMap(points).to_xy(points)
    assert np.hypot(*(xy[0] - xy[1])) == pytest.approx(metres, rel=0.004)


def test_projection_round_trip():
    rng = np.random.default_rng(0)
    lon = 179.5 + rng.random(50)  # on both sides of the date line
    points = Points(60 + rng.random(50), np.where(lon > 180, lon - 360, lon))
    local = LocalMap(points)
    back = local.to_points(local.to_xy(points))
    assert back.lat == pytest.approx(points.lat) and back.lon == pytest.approx(points.lon)


def town(seed=0, homes=1500, sites=12):
    rng = np.random.default_rng(seed)
    return (
        Points(50 + rng.random(sites) * 0.06, 10 + rng.random(sites) * 0.09),
        Points(50 + rng.random(homes) * 0.06, 10 + rng.random(homes) * 0.09, rng.integers(1, 30, homes)),
    )


def test_two_far_villages_are_two_gaps():
    # Site at the origin; villages of 10 and 5 homes about 3.3 km north and 2.2 km south.
    lat = np.r_[np.full(20, 50.0), np.full(10, 50.03), np.full(5, 49.98)]
    lon = 10 + np.r_[np.arange(20), np.arange(10), np.arange(5)] * 1e-4
    result = analyse(Points([50.0], [10.0]), Points(lat, lon))
    assert [g.weight for g in result.gaps] == [10, 5]
    assert result.gaps[0].farthest_m == pytest.approx(3337, rel=0.005)
    assert result.beyond == 15 and result.share_within == pytest.approx(20 / 35)


def test_gaps_account_for_every_home_out_of_reach():
    result = analyse(*town())
    assert len(result.gaps) > 2
    assert sum(g.weight for g in result.gaps) == pytest.approx(result.beyond)
    assert all((result.distance[g.members] > result.reach).all() for g in result.gaps)


def test_critical_sites_match_closing_each_one():
    sites, homes = town()
    result = analyse(sites, homes)
    lost = []
    for i in range(len(sites)):
        keep = np.arange(len(sites)) != i
        lost.append(analyse(Points(sites.lat[keep], sites.lon[keep]), homes).beyond - result.beyond)
    critical = {c.site: c.weight for c in result.critical_sites(limit=99)}
    assert [critical.get(i, 0) for i in range(len(sites))] == pytest.approx(lost)


def test_suggested_sites_deliver_what_they_promise():
    sites, homes = town()
    result = analyse(sites, homes)
    added = result.suggest(3)
    assert len(added) == 3 and added[0].weight >= added[1].weight >= added[2].weight
    lat, lon = np.r_[sites.lat, [s.lat for s in added]], np.r_[sites.lon, [s.lon for s in added]]
    after = analyse(Points(lat, lon), homes)
    assert result.beyond - after.beyond == pytest.approx(sum(s.weight for s in added))


def test_first_suggestion_is_nearly_the_best_home():
    sites, homes = town(seed=3)
    result = analyse(sites, homes)
    xy, out = result._map.to_xy(result.homes), result.distance > result.reach
    gains = [result.homes.weight[out & (np.hypot(*(xy - p).T) <= result.reach)].sum() for p in xy]
    assert result.suggest(1)[0].weight >= 0.95 * max(gains)  # candidates are thinned


def test_suggest_stops_when_everyone_is_served():
    result = analyse(Points([50.0], [10.0]), Points([50.0, 50.03], [10.0, 10.0]))
    assert len(result.suggest(10)) == 1
    assert analyse(Points([50.0], [10.0]), Points([50.0], [10.0])).suggest(3) == []


def test_without_homes_the_area_between_sites_is_used():
    ring = np.linspace(0, 2 * np.pi, 24, endpoint=False)
    sites = Points(50 + 0.03 * np.sin(ring), 10 + 0.0467 * np.cos(ring))  # radius about 3.3 km
    result = analyse(sites, reach=1000)
    assert result.unit == "km²" and len(result.gaps) == 1
    assert result.gaps[0].farthest_m == pytest.approx(3337, rel=0.02)
    assert (result.gaps[0].lat, result.gaps[0].lon) == pytest.approx((50, 10), abs=0.001)


def test_homes_at_the_same_address_are_added_up():
    result = analyse(Points([50.0], [10.0]), Points([50.03] * 3, [10.0] * 3, [1, 2, 3]))
    assert len(result.homes) == 1 and result.gaps[0].weight == 6


@pytest.mark.parametrize(
    "sites, homes, options, message",
    [
        (Points([], []), Points([1], [1]), {}, "no sites"),
        (Points([1], [1]), Points([], []), {}, "no homes"),
        (Points([1], [1]), Points([1], [1], [0]), {}, "no homes"),
        (Points([1], [1]), Points([1], [1]), {"reach": 0}, "reach"),
        (Points([1, 1], [1, 2]), None, {}, "at least three sites"),
        (Points([1], [1]), Points([1, 40], [1, 60]), {}, "one region"),
    ],
)
def test_unusable_input_is_explained(sites, homes, options, message):
    with pytest.raises(ValueError, match=message):
        analyse(sites, homes, **options)
