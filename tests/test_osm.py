import gzip
import io
import json
import urllib.error

import pytest

from accessgaps import osm


def building(kind="apartments", side=0.0002, **tags):
    ring = [(0, 0), (0, side), (side, side), (side, 0), (0, 0)]  # about 22 m × 22 m at the equator
    tags = {"building": kind, **{k.replace("_", ":"): v for k, v in tags.items()}}
    return {"type": "way", "tags": tags, "geometry": [{"lat": a, "lon": b} for a, b in ring]}


@pytest.mark.parametrize(
    "element, homes",
    [
        (building(building_flats="24", building_levels="3"), 24),
        (building(building_levels="8"), 40),  # 495 m² × 8 storeys / 100
        (building(building_flats="many"), 10),
        (building("house", building_levels="3"), 1),
        (building("yes"), 0),
        (building("yes", building_flats="6"), 6),
        ({"type": "relation", "tags": {"building": "apartments", "building:levels": "5"}}, 10),
    ],
)
def test_count_homes(element, homes):
    assert osm.count_homes(element) == homes


def test_tag_filter():
    assert osm.tag_filter("amenity=pharmacy") == '["amenity"="pharmacy"]'
    assert osm.tag_filter("shop") == '["shop"]'
    assert osm.tag_filter("name=Dr. Max") == '["name"="Dr. Max"]'
    for bad in ("", "=x", "amenity=", 'a="];out;', "a b=c"):
        with pytest.raises(ValueError):
            osm.tag_filter(bad)


@pytest.fixture
def server(monkeypatch, tmp_path):
    """Replace the network with a list of answers, and record the requests."""
    monkeypatch.setenv("XDG_CACHE_HOME", str(tmp_path))
    monkeypatch.setattr(osm.time, "sleep", lambda s: None)
    answers, requests = [], []

    def urlopen(request, timeout):
        requests.append(request)
        answer = answers.pop(0)
        if isinstance(answer, int):
            raise urllib.error.HTTPError(request.full_url, answer, "", {}, None)
        reply = io.BytesIO(gzip.compress(json.dumps(answer).encode()))
        reply.headers = {"Content-Encoding": "gzip"}
        return reply

    monkeypatch.setattr(osm.urllib.request, "urlopen", urlopen)
    return answers, requests


def test_busy_server_is_retried_and_the_answer_cached(server):
    answers, requests = server
    answers += [504, 429, {"elements": [1]}]
    assert osm._overpass("x;", False) == osm._overpass("x;", False) == [1]
    assert len(requests) == 3
    answers.append({"elements": [2]})
    assert osm._overpass("x;", True) == [2]


def test_errors_are_explained_and_not_cached(server):
    answers, _ = server
    answers.append(400)
    with pytest.raises(osm.OSMError, match="HTTP 400"):
        osm._overpass("x;", False)
    answers.append({"elements": [], "remark": "runtime error: Query timed out"})
    with pytest.raises(osm.OSMError, match="smaller area"):
        osm._overpass("x;", False)
    answers.append({"elements": [3]})
    assert osm._overpass("x;", False) == [3]


def test_find_area_skips_points(server):
    answers, _ = server
    hit = {"category": "place", "boundingbox": ["1", "2", "3", "4"], "display_name": "Town"}
    answers.append([{**hit, "osm_type": "node", "osm_id": 1}, {**hit, "osm_type": "relation", "osm_id": 2}])
    assert osm.find_area("Town") == (3_600_000_002, (1, 2, 3, 4), "Town")
    answers.append([])
    with pytest.raises(osm.OSMError, match="Nowhere"):
        osm.find_area("Nowhere")


def test_sites_are_also_looked_for_across_the_border(server):
    answers, requests = server
    answers.append({"elements": [
        {"type": "node", "lat": 60.0, "lon": 10.0, "tags": {"name": "A"}},
        {"type": "way", "center": {"lat": 60.1, "lon": 10.1}, "tags": {}},
    ]})
    sites = osm.fetch_sites((60, 60.2, 10, 10.2), ["amenity=pharmacy", "healthcare=pharmacy"], 11_100)
    assert sites.name == ["A", ""] and sites.lat.tolist() == [60.0, 60.1]
    assert "%2859.90000%2C9.79878%2C60.30000%2C10.40122%29" in requests[0].data.decode()


def test_fetch_homes_separates_buildings_from_names(server):
    answers, _ = server
    town = {"type": "node", "lat": 1, "lon": 2, "tags": {"place": "town", "name": "Town"}}
    count = {"type": "count", "id": 0, "tags": {"ways": "7", "total": "7"}}
    answers.append({"elements": [building("house"), building(building_flats="9", side=0.001), town, count]})
    homes, places, unknown = osm.fetch_homes(1)
    assert sorted(homes.weight) == [1, 9] and places.name == ["Town"] and unknown == 7
    answers.append({"elements": [town]})
    with pytest.raises(osm.OSMError, match="--homes"):
        osm.fetch_homes(2)
