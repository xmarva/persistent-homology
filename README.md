# accessgaps

**Find the places a service does not reach, and where one more would help most.**

Which neighbourhoods have no pharmacy within walking distance? Where should the next
defibrillator hang? Which clinic can the city least afford to lose? Name a city and a
service, and `accessgaps` answers from OpenStreetMap data, with no API key and no GIS.

```bash
accessgaps osm "Brno, Czechia" amenity=pharmacy --add 5 -o map.html
```

![Interactive map of Brno: homes more than 1 km from a pharmacy in orange, numbered gaps, and five suggested new sites in green](docs/img/map.png)

## What you get

Real output for Brno, from OpenStreetMap data of 24 December 2026:

```
amenity=pharmacy in Brno, Czechia
172 sites, 211,257 homes

95.9% of homes are within 1 km of a site. 8,634 homes are not.

Largest gaps
   #    homes  farthest  middle of the gap     place
   1    1,465    1.6 km  49.20538, 16.55392    Jundrov
   2    1,039    2.9 km  49.25383, 16.62145    Soběšice
   3    1,000    1.9 km  49.17591, 16.52815    Bosonohy
   ...

Sites to protect (homes left without one within 1 km if it closes)
        4,031            49.21841, 16.55313    Lékárna Komín
        3,509            49.17849, 16.68519    Althaea Rosea
   ...

Best places for 5 more (homes each one brings within 1 km)
   1    1,357            49.20284, 16.55512    Jundrov
   2    1,039            49.25240, 16.62008    Soběšice
   ...
  Coverage would go from 95.9% to 98.3%.
```

- **Largest gaps**: separate areas where every home is too far from the service.
- **Sites to protect**: existing sites that many homes depend on alone.
- **Best places for more**: where a new site brings the most homes within reach.

`-o map.html` writes an interactive map as a single file that opens in any browser
(it loads the basemap from the internet).
`-o gaps.geojson` writes the same results for QGIS and other GIS tools.

## Install

Python 3.10 or newer:

```bash
pip install git+https://github.com/xmarva/persistent-homology
```

## Use it for your city

Any [OpenStreetMap tag](https://wiki.openstreetmap.org/wiki/Map_features) works. Several tags mean "any of these".

| Question | Command |
|---|---|
| Where is a defibrillator too far away? | `accessgaps osm "Brno, Czechia" emergency=defibrillator --reach 500` |
| Which homes have no playground nearby? | `accessgaps osm "Brno, Czechia" leisure=playground --reach 500` |
| Where are the food deserts? | `accessgaps osm "Brno, Czechia" shop=supermarket shop=convenience` |
| Where should 10 chargers go? | `accessgaps osm "Brno, Czechia" amenity=charging_station --add 10` |

`--reach` is the farthest acceptable distance in metres, 1000 by default. Services up to
5 km outside the city limits are included, because people do cross them.

### With your own data

A city's own list of sites or a census grid is usually better than OpenStreetMap:

```bash
accessgaps csv sites.csv --homes homes.csv --reach 800 --add 3 -o map.html
```

`sites.csv` needs the columns `lat` and `lon`, and may have a `name`. `homes.csv` needs `lat`
and `lon`, and may have a `homes`, `population` or `weight` column. Without `--homes`, the
tool looks for gaps in the area between the sites, which suits sensors or weather stations.

To test a closure or a planned opening, add `--save-data brno` to an `osm` run, edit
`brno/sites.csv`, and run it again with `accessgaps csv`.

### From Python

```python
from accessgaps import analyse
from accessgaps.files import read_points

result = analyse(
    read_points("examples/brno/pharmacies.csv"),
    read_points("examples/brno/homes.csv.gz"),
    reach=1000,
)
print(f"{result.share_within:.1%}")  # 95.9%
print(result.gaps[0].weight, result.gaps[0].farthest_m)
print(result.suggest(3))
```

## How it works

![Circles of coverage grow around Brno's pharmacies until only the gaps are left](docs/img/coverage.gif)

Think of the distance to the nearest pharmacy as height above sea level. Badly served areas
are mountains, and the acceptable distance is the waterline. What counts as one mountain?

![Distance along a street drawn as a skyline: a high-prominence peak is its own gap, a low-prominence bump is part of its neighbour](docs/img/prominence.png)

Mountaineers use *prominence*: how far you must descend before you can climb something higher.
[Persistent homology](https://en.wikipedia.org/wiki/Persistent_homology) is the general form of
that idea, and here it decides which gaps are separate and which are bumps on a larger one.
Each home then goes to the peak that lies uphill from it. The algorithm is
[ToMATo](https://doi.org/10.1145/2535927) (Chazal, Guibas, Oudot and Skraba, 2013).

**When it matters.** If few homes are out of reach, simply drawing circles finds nearly the
same gaps: 48 instead of 49 for pharmacies in Brno. If many are, the leftovers run together.
Only 21% of homes in Brno are within 500 m of a mapped defibrillator, and a plain cut-off
turns more than half the city into one useless blob:

![The same homes in Brno twice: a plain cut-off gives one blob of 121,232 homes, persistence splits it into neighbourhoods](docs/img/split.png)

**Suggestions** are picked one at a time, each bringing the most homes within reach. That is
[guaranteed](https://doi.org/10.1007/BF01588971) to cover at least 63% as many homes as the
best possible choice from the same candidate spots, and is usually much closer.

### How homes are counted

If OpenStreetMap has the number of flats in a building (`building:flats`), that number is used.
A house counts as one home. Other residential buildings are estimated at one home per 100 m²
of floor area. For the 16,000 buildings in Brno tagged `residential` that have a known number
of flats, the estimate is within 1% in total, and typically about 20% off for a single building.
For those tagged `apartments` it comes out 9% too low in total.

## Before you act on the results

- **Distances are straight lines.** Rivers, railways and hills make real walks longer, so set
  `--reach` below the walking distance you have in mind.
- **A gap on the map can be a gap in the data.** Defibrillators in particular are often missing
  from OpenStreetMap. Check a gap locally before drawing conclusions.
- **Homes can be missing too.** In some cities most buildings have no type. The tool warns you
  when that is so. Use your own `--homes` file there.
- **Only distance is considered**, not opening hours, capacity, prices or wheelchair access.
- A suggested spot is an existing home at a good location, not a vetted site.

## Development

```bash
git clone https://github.com/xmarva/persistent-homology && cd persistent-homology
pip install -e ".[test,docs]"
pytest
python docs/make_images.py
```

The tests compare the topology with [GUDHI](https://gudhi.inria.fr): the gaps match the holes
of its alpha complex to within the sampling grid, and the grouping matches its ToMATo
clustering exactly.

The project began as a Wolfram Language sketch, kept in [`legacy/wolfram`](legacy/wolfram).

## Data

Maps and examples use data © [OpenStreetMap](https://www.openstreetmap.org/copyright)
contributors, available under the Open Database License. The basemap is by
[OpenFreeMap](https://openfreemap.org). The tool queries the public Nominatim and Overpass
servers and caches the answers in `~/.cache/accessgaps`; `--refresh` downloads them again.

## License

The code is under the [MIT License](LICENSE). The data in `examples/brno` is under the ODbL, as above.
