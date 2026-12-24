"""Command line: ``accessgaps osm "Brno, Czechia" amenity=pharmacy``."""

from __future__ import annotations

import argparse
import sys
from pathlib import Path

from . import __version__, osm
from .analysis import Analysis, NewSite, analyse
from .files import read_points, write_geojson, write_points
from .html import write_map


def _metres(m: float) -> str:
    return f"{m / 1000:.1f} km".replace(".0 ", " ") if m >= 1000 else f"{m:.0f} m"


def _amount(weight: float, unit: str) -> str:
    return f"{weight:,.1f}" if unit == "km²" else f"{weight:,.0f}"


def report(result: Analysis, added: list[NewSite], title: str, top: int = 10) -> str:
    """The whole answer as plain text."""
    unit, reach = result.unit, _metres(result.reach)
    lines = [
        title,
        f"{len(result.sites):,} sites, {_amount(result.total, unit)} {unit}",
        "",
        f"{result.share_within:.1%} of {'the area is' if unit == 'km²' else unit + ' are'} within {reach} of a site. "
        f"{_amount(result.beyond, unit)} {unit} are not.",
    ]
    if result.gaps:
        lines += ["", "Largest gaps", f"  {'#':>2}  {unit:>7}  {'farthest':>8}  {'middle of the gap':<20}  place"]
        for i, g in enumerate(result.gaps[:top], 1):
            at = f"{g.lat:.5f}, {g.lon:.5f}"
            lines.append(f"  {i:>2}  {_amount(g.weight, unit):>7}  {_metres(g.farthest_m):>8}  {at:<20}  {g.place}".rstrip())
        if rest := result.gaps[top:]:
            lines.append(f"  and {len(rest)} smaller, {_amount(sum(g.weight for g in rest), unit)} {unit} in all")
    if critical := result.critical_sites():
        lines += ["", f"Sites to protect ({unit} left without one within {reach} if it closes)"]
        for c in critical:
            s = result.sites
            at = f"{s.lat[c.site]:.5f}, {s.lon[c.site]:.5f}"
            lines.append(f"      {_amount(c.weight, unit):>7}  {'':>8}  {at:<20}  {s.name[c.site]}".rstrip())
    if added:
        lines += ["", f"Best places for {len(added)} more ({unit} each one brings within {reach})"]
        for i, s in enumerate(added, 1):
            at = f"{s.lat:.5f}, {s.lon:.5f}"
            lines.append(f"  {i:>2}  {_amount(s.weight, unit):>7}  {'':>8}  {at:<20}  {s.place}".rstrip())
        after = 1 - (result.beyond - sum(s.weight for s in added)) / result.total
        lines.append(f"  Coverage would go from {result.share_within:.1%} to {after:.1%}.")
    return "\n".join(lines)


def _parser() -> argparse.ArgumentParser:
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--reach", type=float, default=1000, metavar="M", help="farthest acceptable distance in metres, as the crow flies (default: 1000)")
    common.add_argument("--add", type=int, default=0, metavar="N", help="suggest the best places for N new sites")
    common.add_argument("--top", type=int, default=10, metavar="N", help="number of gaps to list (default: 10)")
    common.add_argument("--min-prominence", type=float, metavar="M", help="how separate two gaps must be to be listed separately (default: a quarter of --reach)")
    common.add_argument("-o", "--output", action="append", default=[], type=Path, metavar="FILE", help="write an interactive map (.html) or the results (.geojson); repeatable")

    parser = argparse.ArgumentParser(prog="accessgaps", description="Find the places a service does not reach.")
    parser.add_argument("--version", action="version", version=__version__)
    commands = parser.add_subparsers(dest="command", required=True)

    p = commands.add_parser("osm", parents=[common], help="analyse a city with OpenStreetMap data")
    p.add_argument("place", help='a city or district, such as "Brno, Czechia"')
    p.add_argument("tag", nargs="+", help="what to look for, such as amenity=pharmacy; several tags mean any of them")
    p.add_argument("--save-data", type=Path, metavar="DIR", help="also save sites.csv and homes.csv.gz, to edit and rerun with 'accessgaps csv'")
    p.add_argument("--refresh", action="store_true", help="download again instead of using the cached copy")

    p = commands.add_parser("csv", parents=[common], help="analyse your own data")
    p.add_argument("sites", type=Path, help="CSV with lat, lon and optionally name")
    p.add_argument("--homes", type=Path, help="CSV with lat, lon and optionally homes, population or weight; without it, the area between the sites is analysed")
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = _parser()
    args = parser.parse_args(argv)
    for path in args.output:
        if path.suffix.lower() not in (".html", ".geojson"):
            parser.error(f"{path}: output must end in .html or .geojson")

    try:
        attribution = ""
        if args.command == "osm":
            for tag in args.tag:
                osm.tag_filter(tag)
            area, box, full_name = osm.find_area(args.place, args.refresh)
            print(f"Loading {full_name} from OpenStreetMap", file=sys.stderr)
            sites = osm.fetch_sites(box, args.tag, max(5000, 2 * args.reach), args.refresh)
            homes, places, unknown = osm.fetch_homes(area, args.refresh)
            if unknown > len(homes) / 2:
                print(
                    f"Warning: OpenStreetMap does not say what {unknown:,} buildings here are, against {len(homes):,} "
                    "marked as homes. Any homes among them are not counted, so the numbers may be far too low.",
                    file=sys.stderr,
                )
            if args.save_data:
                args.save_data.mkdir(parents=True, exist_ok=True)
                write_points(args.save_data / "sites.csv", sites, ["name"])
                write_points(args.save_data / "homes.csv.gz", homes, ["homes"])
            title, attribution = f"{', '.join(args.tag)} in {args.place}", osm.ATTRIBUTION
        else:
            sites, places = read_points(args.sites), None
            homes = read_points(args.homes) if args.homes else None
            title = args.sites.stem

        result = analyse(sites, homes, reach=args.reach, min_prominence=args.min_prominence, places=places)
        added = result.suggest(args.add)
        print(report(result, added, title, args.top))
        for path in args.output:
            if path.suffix.lower() == ".html":
                write_map(path, result, added, title, args.top, attribution)
            else:
                write_geojson(path, result, added)
            print(f"Wrote {path}", file=sys.stderr)
    except (ValueError, OSError, osm.OSMError) as e:
        print(f"accessgaps: {e}", file=sys.stderr)
        return 1
    return 0
