"""Draw the README images from the data in examples/brno.

    pip install -e ".[docs]" && python docs/make_images.py
"""

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.animation import FuncAnimation, PillowWriter
from scipy.interpolate import PchipInterpolator

from accessgaps import Points, analyse
from accessgaps.files import read_points

ROOT = Path(__file__).parent.parent
OUT = ROOT / "docs" / "img"
INK, MUTED, SERVED = "#191919", "#666666", "#cfcfcf"
BLUE, ORANGE, AQUA, DARK = "#257de0", "#f47230", "#00b894", "#8f2f06"
CREDIT = "Data © OpenStreetMap contributors"
plt.rcParams.update({"font.family": ["Helvetica Neue", "Arial", "DejaVu Sans"], "text.color": INK, "font.size": 11})


def city_axes(ax, xy):
    ax.set_aspect("equal")
    ax.set_axis_off()
    (x0, y0), (x1, y1) = xy.min(axis=0), xy.max(axis=0)
    ax.set(xlim=(x0 - 300, x1 + 300), ylim=(y0 - 300, y1 + 300))


def pin(ax, xy, text, color=INK):
    ax.annotate(text, xy, ha="center", va="center", color="white", fontsize=9, fontweight="bold",
                bbox={"boxstyle": "circle,pad=0.3", "fc": color, "ec": "white", "lw": 1.5}, zorder=5)


def coverage_gif(homes):
    """Discs grow around every pharmacy; the homes still coloured last are the gaps."""
    result = analyse(read_points(ROOT / "examples/brno/pharmacies.csv"), homes)
    xy, d, w = result._map.to_xy(result.homes), result.distance, result.homes.weight
    sites = result._map.to_xy(result.sites)
    fig, ax = plt.subplots(figsize=(6.4, 6.4), dpi=100)
    fig.subplots_adjust(0, 0, 1, 0.9)
    city_axes(ax, xy)
    dots = ax.scatter(*xy.T, s=1.6, linewidths=0, c=ORANGE)
    ax.scatter(*sites.T, s=16, c=BLUE, edgecolors="white", linewidths=0.6, zorder=4)
    title = fig.text(0.03, 0.945, "", fontsize=16, fontweight="bold", va="center")
    fig.text(0.03, 0.905, "Brno: homes that no pharmacy (blue) reaches yet are orange", fontsize=11, color=MUTED, va="center")
    fig.text(0.98, 0.015, CREDIT, fontsize=8, color=MUTED, ha="right")
    pins = []

    def draw(radius):
        dots.set_color(np.where(d <= radius, SERVED, ORANGE))
        title.set_text(f"Within {radius:,.0f} m: {w[d <= radius].sum() / w.sum():.1%} of homes")
        if radius == 1000 and not pins:
            for i, g in enumerate(result.gaps[:5], 1):
                pins.append(pin(ax, result._map.to_xy(Points([g.lat], [g.lon]))[0] + (-450, 0), str(i), DARK))

    radii = [*range(0, 1000, 40), *[1000] * 25]
    FuncAnimation(fig, draw, frames=radii, init_func=lambda: None).save(OUT / "coverage.gif", PillowWriter(fps=8))
    plt.close(fig)


def skyline():
    """What prominence means, on an invented street."""
    x = np.linspace(0, 10, 1000)
    at = [0, 0.8, 1.9, 3.0, 4.3, 5.2, 5.6, 6.7, 8.2, 9.3, 10]
    y = PchipInterpolator(at, [560, 760, 1560, 1130, 1780, 1330, 1410, 640, 1430, 700, 480])(x)
    fig, ax = plt.subplots(figsize=(9, 3.9), dpi=160)
    ax.fill_between(x, 0, np.minimum(y, 1000), color="#ececec", lw=0)
    ax.fill_between(x, 1000, y, where=y > 1000, color=ORANGE, lw=0)
    ax.plot(x, y, color=INK, lw=1.5)
    ax.axhline(1000, color=MUTED, lw=0.8)
    ax.text(10.08, 1000, "acceptable\ndistance", color=MUTED, fontsize=9, va="center")
    for px, py, name in ((1.9, 1560, "gap 2"), (4.3, 1780, "gap 1"), (8.2, 1430, "gap 3")):
        ax.annotate(name, (px, py), xytext=(0, 6), textcoords="offset points", ha="center", fontweight="bold")
    ax.plot([1.9, 3.0], [1130, 1130], color=INK, lw=0.8)
    ax.annotate("", (1.9, 1560), xytext=(1.9, 1130), arrowprops={"arrowstyle": "<->", "lw": 1, "shrinkA": 0, "shrinkB": 0})
    ax.annotate("high prominence:\na gap of its own", (1.9, 1330), xytext=(0.05, 1500), fontsize=9, va="center",
                arrowprops={"arrowstyle": "-", "color": MUTED, "lw": 0.7})
    ax.annotate("low prominence:\npart of gap 1", (5.6, 1410), xytext=(5.9, 1640), fontsize=9, va="center",
                arrowprops={"arrowstyle": "-", "color": MUTED, "lw": 0.7})
    ax.set(xlim=(0, 10), ylim=(0, 1950), xticks=[], yticks=[0, 500, 1000, 1500])
    ax.set_ylabel("metres to the nearest pharmacy", color=MUTED)
    ax.set_xlabel("walking along a street (illustration, not real data)", color=MUTED)
    ax.tick_params(length=0, labelcolor=MUTED)
    ax.spines[["top", "right", "left"]].set_visible(False)
    fig.tight_layout()
    fig.savefig(OUT / "prominence.png")
    plt.close(fig)


def split(homes):
    """The same homes grouped by a plain cut-off and by persistence."""
    sites = read_points(ROOT / "examples/brno/defibrillators.csv")
    plain = analyse(sites, homes, reach=500, min_prominence=1e9)
    ours = analyse(sites, homes, reach=500)
    xy = ours._map.to_xy(ours.homes)
    fig, axes = plt.subplots(1, 2, figsize=(11, 5.9), dpi=130)
    fig.subplots_adjust(0.01, 0.03, 0.99, 0.9, 0.02)
    for ax, r, shown, heading in (
        (axes[0], plain, 1, "Plain 500 m cut-off"),
        (axes[1], ours, 3, "Split by persistence"),
    ):
        city_axes(ax, xy)
        color = np.where(r.distance <= r.reach, "#e6e6e6", "#a8a8a8").astype("<U7")
        for g, c in zip(r.gaps[:shown], (ORANGE, BLUE, AQUA)):
            color[g.members] = c
        ax.scatter(*xy.T, s=1.8, linewidths=0, c=color)
        ax.scatter(*ours._map.to_xy(sites).T, s=14, marker="s", c=INK, edgecolors="white", linewidths=0.5, zorder=4)
        for i, g in enumerate(r.gaps[: 1 if r is plain else 8], 1):
            pin(ax, ours._map.to_xy(Points([g.lat], [g.lon]))[0], str(i))
        ax.set_title(heading, loc="left", fontsize=14, fontweight="bold", pad=22)
        sub = (f"The largest gap is one blob of {r.gaps[0].weight:,.0f} homes" if r is plain
               else "It falls into neighbourhoods: " + ", ".join(f"{g.weight:,.0f}" for g in r.gaps[:3]) + " homes …")
        ax.text(0, 1.025, sub, transform=ax.transAxes, color=MUTED)
    fig.text(0.99, 0.012, "Black squares: defibrillators. Dark grey: other homes beyond 500 m. " + CREDIT, ha="right", fontsize=8.5, color=MUTED)
    fig.savefig(OUT / "split.png")
    plt.close(fig)
    print("plain", len(plain.gaps), [round(g.weight) for g in plain.gaps[:4]], "| ours", len(ours.gaps), [round(g.weight) for g in ours.gaps[:10]])


if __name__ == "__main__":
    homes = read_points(ROOT / "examples/brno/homes.csv.gz")
    skyline()
    split(homes)
    coverage_gif(homes)
