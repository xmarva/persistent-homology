import json
import re
from pathlib import Path

import pytest

from accessgaps import osm
from accessgaps.cli import main
from accessgaps.files import read_points

BRNO = Path(__file__).parent.parent / "examples" / "brno"


@pytest.fixture
def data(tmp_path):
    (tmp_path / "sites.csv").write_text("name,Latitude,LNG\n</script><b>x,50,10\n", encoding="utf-8-sig")
    (tmp_path / "homes.csv").write_text("lat,lon,population\n50,10,5\n50.03,10,7\n")
    return tmp_path


def test_report_map_and_geojson(data, capsys):
    out = [str(data / "a.html"), str(data / "a.geojson")]
    assert main(["csv", str(data / "sites.csv"), "--homes", str(data / "homes.csv"), "--add", "1", "-o", out[0], "-o", out[1]]) == 0
    text = capsys.readouterr().out
    assert "41.7% of homes are within 1 km" in text and "from 41.7% to 100.0%" in text

    page = Path(out[0]).read_text(encoding="utf-8")
    assert page.count("</script>") == 2  # the name in sites.csv did not end the script
    found = json.loads(re.search(r"const D = (.*);\n", page)[1])
    assert found["beyond"] == 7 and found["sites"][0][2] == "</script><b>x"

    gap, new = json.loads(Path(out[1]).read_text())["features"]
    assert gap["geometry"]["coordinates"] == [10, 50.03] and gap["properties"]["homes"] == 7
    assert new["properties"]["kind"] == "suggested_site"


def test_sites_alone_are_enough(capsys):
    assert main(["csv", str(BRNO / "pharmacies.csv"), "--reach", "2000"]) == 0
    assert "57.1% of the area is within 2 km of a site. 281.8 km² are not." in capsys.readouterr().out


def test_brno_example(capsys):
    """The run shown in the README."""
    args = ["csv", str(BRNO / "pharmacies.csv"), "--homes", str(BRNO / "homes.csv.gz"), "--add", "5"]
    assert main(args) == 0
    text = capsys.readouterr().out
    assert "95.9% of homes are within 1 km of a site. 8,634 homes are not." in text
    assert "Coverage would go from 95.9% to 98.3%." in text


@pytest.mark.parametrize(
    "content, message",
    [("a,b\n1,2\n", "needs a 'lat'"), ("lat,lon\n1,2\n1,x\n", "line 3"), ("lat,lon\n95,2\n", "latitude"), ("", "found nothing")],
)
def test_bad_csv_is_explained(tmp_path, capsys, content, message):
    path = tmp_path / "bad.csv"
    path.write_text(content)
    with pytest.raises(ValueError, match=message):
        read_points(path)
    assert main(["csv", str(path)]) == 1
    assert str(path) in capsys.readouterr().err


def test_osm_command(monkeypatch, tmp_path, capsys):
    homes, sites = read_points(BRNO / "homes.csv.gz"), read_points(BRNO / "pharmacies.csv")
    monkeypatch.setattr(osm, "find_area", lambda *a: (1, (49.1, 49.3, 16.4, 16.7), "Brno"))
    monkeypatch.setattr(osm, "fetch_sites", lambda *a: sites)
    monkeypatch.setattr(osm, "fetch_homes", lambda *a: (homes, sites, 30_000))
    assert main(["osm", "Brno", "amenity=pharmacy", "--save-data", str(tmp_path / "d"), "-o", str(tmp_path / "m.html")]) == 0
    printed = capsys.readouterr()
    assert "8,634 homes are not" in printed.out and "does not say what 30,000 buildings" in printed.err
    assert len(read_points(tmp_path / "d" / "homes.csv.gz")) == len(homes)
    assert osm.ATTRIBUTION in (tmp_path / "m.html").read_text(encoding="utf-8")


def test_unknown_output_format_is_refused_before_any_work(data):
    with pytest.raises(SystemExit):
        main(["csv", "missing.csv", "-o", "map.pdf"])
