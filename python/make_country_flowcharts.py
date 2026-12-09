"""One participant flowchart per survey, in the JIAS 2025 PRISMA style.

Model: Journal of the International AIDS Society 2025, Haw et al.,
Figure 1 (page 6). White boxes, thin black rules, centered text,
a vertical spine, and a solid arrow into each exclusion box.

Countries: Ethiopia 2024, Zambia 2024, Rwanda 2025. Ages are 30-49
years for women living with HIV and for women without HIV, the same
rule as the thesis. Congo is not included.
"""

from __future__ import annotations

import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import Rectangle
from PIL import Image

ROOT = Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else Path(__file__).resolve().parent.parent
COUNTS = ROOT / "outputs" / "tables" / "country_flow_counts.csv"
OUT = ROOT / "outputs" / "figures"

FIG_W = 6.50
FIG_H = 7.35
DPI = 300
FONT = "Arial"
INK = "#000000"

ORDER = [
    ("Ethiopia", "Ethiopia", "ethiopia"),
    ("Zambia", "Zambia", "zambia"),
    ("Rwanda", "Rwanda", "rwanda"),
]

# Known Draft 2 counts, used only as a check.
EXPECTED = {
    "Ethiopia": dict(n_ir=21395, n_tested=13760, n_aged=5647, n_neg=5504, n_pos=143),
    "Zambia": dict(n_ir=13951, n_tested=13443, n_aged=5601, n_neg=4538, n_pos=1063),
    "Rwanda": dict(n_ir=14283, n_tested=7125, n_aged=3418, n_neg=3258, n_pos=160),
}


def fmt(n: int) -> str:
    return f"{n:,}"


def load_all() -> dict[str, dict]:
    import csv

    if not COUNTS.exists():
        raise SystemExit(f"Missing {COUNTS}. Run R/04_participant_flow.R first.")
    out = {}
    with COUNTS.open(newline="", encoding="utf-8") as handle:
        for row in csv.DictReader(handle):
            out[row["country"]] = {
                "year": int(row["year"]),
                "n_ir": int(row["n_ir"]),
                "n_tested": int(row["n_tested"]),
                "n_hiv_missing": int(row["n_hiv_missing"]),
                "n_age_out": int(row["n_age_out"]),
                "n_aged": int(row["n_aged"]),
                "n_analytic": int(row["n_analytic"]),
                "n_neg": int(row["n_neg"]),
                "n_pos": int(row["n_pos"]),
            }
    return out


def xin(inches: float) -> float:
    return inches / FIG_W


def yin(inches: float) -> float:
    return inches / FIG_H


def lines_h(n_lines: int, size: float) -> float:
    if n_lines <= 0:
        return 0.0
    return (n_lines * size * 1.22) / 72.0 + 0.16


def rect(ax, x, y, w, h):
    ax.add_patch(
        Rectangle(
            (x, y),
            w,
            h,
            facecolor="white",
            edgecolor=INK,
            linewidth=0.8,
            joinstyle="miter",
            transform=ax.transAxes,
            zorder=2,
        )
    )


def centered(ax, x, y, w, h, text, size):
    ax.text(
        x + w / 2,
        y + h / 2,
        text,
        ha="center",
        va="center",
        fontsize=size,
        fontname=FONT,
        color=INK,
        linespacing=1.22,
        transform=ax.transAxes,
        zorder=4,
        clip_on=False,
    )


def v_arrow(ax, x, y_top, y_bottom):
    ax.annotate(
        "",
        xy=(x, y_bottom + 0.002),
        xytext=(x, y_top - 0.002),
        xycoords="axes fraction",
        textcoords="axes fraction",
        arrowprops=dict(
            arrowstyle="-|>",
            mutation_scale=8,
            lw=0.8,
            color=INK,
            shrinkA=0,
            shrinkB=0,
        ),
        zorder=3,
    )


def h_arrow(ax, x0, x1, y):
    ax.annotate(
        "",
        xy=(x1 - 0.002, y),
        xytext=(x0, y),
        xycoords="axes fraction",
        textcoords="axes fraction",
        arrowprops=dict(
            arrowstyle="-|>",
            mutation_scale=8,
            lw=0.8,
            color=INK,
            shrinkA=0,
            shrinkB=0,
        ),
        zorder=3,
    )


def h_line(ax, x0, x1, y):
    ax.plot(
        [x0, x1],
        [y, y],
        color=INK,
        lw=0.8,
        solid_capstyle="butt",
        transform=ax.transAxes,
        zorder=3,
        clip_on=False,
    )


def box(ax, x, y, w, h, lines, size=9):
    rect(ax, x, y, w, h)
    centered(ax, x, y, w, h, "\n".join(lines), size)
    return {"x": x, "y": y, "w": w, "h": h}


def draw_country(short: str, c: dict, path: Path) -> None:
    plt.rcParams.update(
        {
            "font.family": "sans-serif",
            "font.sans-serif": ["Arial", "Helvetica", "DejaVu Sans"],
            "pdf.fonttype": 42,
            "ps.fonttype": 42,
        }
    )
    fig, ax = plt.subplots(figsize=(FIG_W, FIG_H), dpi=DPI)
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.set_axis_off()
    fig.patch.set_facecolor("white")
    ax.set_facecolor("white")
    fig.subplots_adjust(left=0, right=1, top=1, bottom=0)

    main_w = xin(3.55)
    side_w = xin(2.35)
    gutter = xin(0.22)
    left = xin(0.18)
    side_x = left + main_w + gutter
    spine = left + main_w / 2
    size = 9.0
    side_size = 8.5

    start_lines = [f"{short} {c['year']}", f"{fmt(c['n_ir'])} interviewed"]
    hiv_lines = [f"{fmt(c['n_tested'])} with an HIV result"]
    an_lines = ["Analytic sample", fmt(c["n_analytic"])]
    ex1_lines = [
        f"{fmt(c['n_hiv_missing'])} excluded",
        "Not selected, or missing",
        "or indeterminate",
    ]
    ex2_lines = [
        f"{fmt(c['n_age_out'])} excluded",
        "Age outside 30-49 years",
    ]

    h_start = yin(lines_h(len(start_lines), size))
    h_hiv = yin(lines_h(len(hiv_lines), size))
    h_an = yin(lines_h(len(an_lines), size))
    h_ex1 = yin(lines_h(len(ex1_lines), side_size))
    h_ex2 = yin(lines_h(len(ex2_lines), side_size))
    h_status = yin(lines_h(2, size))

    gap1 = max(yin(0.50), h_ex1 + yin(0.08))
    gap2 = max(yin(0.50), h_ex2 + yin(0.08))
    gap3 = yin(0.46)

    top = 1 - yin(0.22)
    y_start = top - h_start
    y_hiv = y_start - gap1 - h_hiv
    y_an = y_hiv - gap2 - h_an
    y_status = y_an - gap3 - h_status

    start = box(ax, left, y_start, main_w, h_start, start_lines, size)
    hiv = box(ax, left, y_hiv, main_w, h_hiv, hiv_lines, size)
    analytic = box(ax, left, y_an, main_w, h_an, an_lines, size)

    def link(upper, lower, side_lines=None, side_h=None):
        v_arrow(ax, spine, upper["y"], lower["y"] + lower["h"])
        if side_lines is None:
            return
        y_mid = (upper["y"] + lower["y"] + lower["h"]) / 2
        side_y = y_mid - side_h / 2
        box(ax, side_x, side_y, side_w, side_h, side_lines, side_size)
        h_arrow(ax, spine, side_x, y_mid)

    link(start, hiv, ex1_lines, h_ex1)
    link(hiv, analytic, ex2_lines, h_ex2)

    hiv_gap = xin(0.14)
    hiv_w = (main_w - hiv_gap) / 2
    neg_x = left
    pos_x = left + hiv_w + hiv_gap
    bar = y_status + h_status + (analytic["y"] - (y_status + h_status)) * 0.48
    ax.plot(
        [spine, spine],
        [analytic["y"], bar],
        color=INK,
        lw=0.8,
        transform=ax.transAxes,
        zorder=3,
        clip_on=False,
    )
    h_line(ax, neg_x + hiv_w / 2, pos_x + hiv_w / 2, bar)
    v_arrow(ax, neg_x + hiv_w / 2, bar, y_status + h_status)
    v_arrow(ax, pos_x + hiv_w / 2, bar, y_status + h_status)
    box(ax, neg_x, y_status, hiv_w, h_status, ["HIV-negative", fmt(c["n_neg"])], size)
    box(ax, pos_x, y_status, hiv_w, h_status, ["HIV-positive", fmt(c["n_pos"])], size)

    fig.savefig(path, dpi=DPI, facecolor="white")
    plt.close(fig)
    image = Image.open(path).convert("RGB")
    pixels = np.asarray(image)
    inked = np.where(~(pixels >= 250).all(axis=2).all(axis=1))[0]
    if inked.size:
        last = int(inked[-1])
        pad = int(0.12 * DPI)
        image = image.crop((0, 0, image.width, min(image.height, last + 1 + pad)))
        image.save(path, dpi=(DPI, DPI))
    image.save(path.with_suffix(".tiff"), dpi=(DPI, DPI), compression="tiff_lzw")


def main() -> None:
    counts = load_all()
    for name, expected in EXPECTED.items():
        got = counts[name]
        for key, value in expected.items():
            if got[key] != value:
                raise SystemExit(f"{name} {key} is {got[key]}, expected {value}")
    OUT.mkdir(parents=True, exist_ok=True)
    for name, short, stem in ORDER:
        path = OUT / f"appendix_flow_{stem}.png"
        draw_country(short, counts[name], path)
        c = counts[name]
        print(
            f"{short} {c['year']} ir={c['n_ir']} tested={c['n_tested']} "
            f"aged={c['n_aged']} neg={c['n_neg']} pos={c['n_pos']} -> {path.name}"
        )


if __name__ == "__main__":
    main()
