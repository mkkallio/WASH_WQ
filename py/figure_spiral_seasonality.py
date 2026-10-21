"""
figure_spiral_seasonality.py
Generates the 4-row × 5-column spiral seasonality figure.

Rows    : Combined WQ | Organic (BOD) | Pathogen (FC) | Salinity (TDS)
Columns : Africa | Americas | Asia | Europe | Oceania

Each spiral shows the population-weighted mean WQ class (1–5) per month,
coloured by year (violet 1990 → gold 2019). The radial scale is shared
across all continents within each indicator row.

Weight = exposed population = pop × (Unimproved + Surface water) / 100

Usage:
    python figure_spiral_seasonality.py

Outputs: TIFF (600 DPI), PNG (300 DPI), SVG, PDF
"""

import os
import sys
import warnings

import matplotlib
matplotlib.use("Agg")
import matplotlib.colors as mcolors
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.collections import LineCollection
from matplotlib.gridspec import GridSpec
from matplotlib.patches import Annulus, Circle

warnings.filterwarnings("ignore")


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 1 — DATA DIRECTORY SETUP
#  ─────────────────────────────────────────────────────────────────────────────
#  This script requires two CSV files:
#
#    • admin_monthly_wq.csv          — monthly WQ classes per ADM1 unit
#    • wash_adm1_with_exposed_pop.csv — annual exposed-population per ADM1 unit
#
#  Both files must be in the SAME folder. Set that folder path below.
#
#  You have three options:
#
#  OPTION A (recommended for one-off runs):
#    Leave DATA_DIR = "" and the script will ask you to type or paste
#    the folder path when it runs.
#
#  OPTION B (hardcode — fastest if you run repeatedly):
#    Replace the empty string with the full path to your data folder, e.g.:
#      Windows : DATA_DIR = r"C:\Users\yourname\Documents\WaterQuality"
#      macOS   : DATA_DIR = "/Users/yourname/Documents/WaterQuality"
#      Linux   : DATA_DIR = "/home/yourname/data/WaterQuality"
#
#  OPTION C (environment variable):
#    Set the environment variable WQ_DATA_DIR before running, e.g.:
#      export WQ_DATA_DIR="/path/to/data"   (macOS/Linux)
#      set    WQ_DATA_DIR="C:\path\to\data" (Windows)
# ══════════════════════════════════════════════════════════════════════════════

DATA_DIR = ""   # ← OPTION B: paste your path here, or leave "" for prompt


# ── Resolve DATA_DIR (Options A / B / C, in priority order) ───────────────────
def _resolve_data_dir(hardcoded: str) -> str:
    """Return a valid, existing data directory through B → C → A fallback."""

    # Option B: hardcoded path
    if hardcoded.strip():
        path = hardcoded.strip()
        if os.path.isdir(path):
            return path
        print(f"\n[ERROR] Hardcoded DATA_DIR does not exist:\n  {path}")
        print("Please fix the path in the SECTION 1 block and re-run.\n")
        sys.exit(1)

    # Option C: environment variable
    env_path = os.environ.get("WQ_DATA_DIR", "").strip()
    if env_path:
        if os.path.isdir(env_path):
            return env_path
        print(f"\n[ERROR] WQ_DATA_DIR environment variable points to a "
              f"non-existent folder:\n  {env_path}\n")
        sys.exit(1)

    # Option A: interactive prompt
    print("\n" + "═" * 60)
    print("  Water Quality Spiral Figure — Data Directory Setup")
    print("═" * 60)
    print("\nThis script needs two CSV files in the same folder:")
    print("  • admin_monthly_wq.csv")
    print("  • wash_adm1_with_exposed_pop.csv")
    print()

    while True:
        raw = input("Enter the full path to that folder and press Enter:\n> ").strip()

        # Strip surrounding quotes that Windows/macOS drag-and-drop sometimes adds
        raw = raw.strip('"').strip("'")

        if not raw:
            print("  [!] Path cannot be empty. Please try again.\n")
            continue
        if not os.path.isdir(raw):
            print(f"  [!] Folder not found: {raw}\n"
                  "  Make sure the path is correct and the folder exists.\n")
            continue

        # Check that both required files are present
        missing = [f for f in ("admin_monthly_wq.csv",
                               "wash_adm1_with_exposed_pop.csv")
                   if not os.path.isfile(os.path.join(raw, f))]
        if missing:
            print(f"  [!] The following required file(s) are missing from that folder:")
            for m in missing:
                print(f"       – {m}")
            print("  Please check the folder and try again.\n")
            continue

        print(f"\n  ✓ Data folder confirmed: {raw}\n")
        return raw


DATA_DIR = _resolve_data_dir(DATA_DIR)

WQ_PATH   = os.path.join(DATA_DIR, "admin_monthly_wq.csv")
WASH_PATH = os.path.join(DATA_DIR, "wash_adm1_with_exposed_pop.csv")
OUT_DIR   = DATA_DIR   # outputs go to the same folder; change if you prefer


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 2 — INDICATORS & LAYOUT
# ══════════════════════════════════════════════════════════════════════════════

INDICATORS = [
    {"label": "Combined WQ", "short": "WQ",  "col": "combined_class"},
    {"label": "Organic",     "short": "BOD", "col": "organic_class"},
    {"label": "Pathogen",    "short": "FC",  "col": "pathogen_class"},
    {"label": "Salinity",    "short": "TDS", "col": "salinity_class"},
]

CONTINENTS = ["Africa", "Americas", "Asia", "Europe", "Oceania"]
R_MIN, R_MAX = 0.12, 0.88   # inner/outer radial bounds (axes-normalised)


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 3 — STYLE
# ══════════════════════════════════════════════════════════════════════════════

BG, FG, FG2, GRID = "#ffffff", "#111111", "#555555", "#e0e0e0"


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 4 — YEAR COLOUR MAP  (violet 1990 → gold 2019)
# ══════════════════════════════════════════════════════════════════════════════

YEAR_MIN, YEAR_MAX = 1990, 2019
YEARS   = list(range(YEAR_MIN, YEAR_MAX + 1))
N_YEARS = len(YEARS)

_STOPS     = ["#2D0057", "#7B1FA2", "#CE93D8", "#FFF9C4", "#FFD600", "#FF6F00"]
_base_cmap = mcolors.LinearSegmentedColormap.from_list("viol_gold", _STOPS, N=256)
YEAR_COLORS = {yr: _base_cmap(i / (N_YEARS - 1)) for i, yr in enumerate(YEARS)}

# BoundaryNorm / ListedColormap — used by the companion legend script
YEAR_BOUNDARIES = list(range(YEAR_MIN, YEAR_MAX + 2))
YEAR_CMAP       = mcolors.ListedColormap([YEAR_COLORS[yr] for yr in YEARS])
YEAR_NORM       = mcolors.BoundaryNorm(YEAR_BOUNDARIES, N_YEARS)


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 5 — HELPERS
# ══════════════════════════════════════════════════════════════════════════════

def month_angle(m_idx):
    """Jan at 12 o'clock, clockwise. Returns angle in radians."""
    return np.pi / 2 - m_idx / 12 * 2 * np.pi

def year_rgba(year, alpha=1.0):
    yr = int(np.clip(year, YEAR_MIN, YEAR_MAX))
    c  = YEAR_COLORS[yr]
    return (c[0], c[1], c[2], alpha)


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 6 — CONTINENT → ISO3 MAPPING
# ══════════════════════════════════════════════════════════════════════════════

CONTINENT_MAP = {
    "Africa": {
        "AGO","BDI","BEN","BFA","BWA","CAF","CIV","CMR","COD","COG","COM",
        "CPV","DJI","DZA","EGY","ERI","ESH","ETH","GAB","GHA","GIN","GMB",
        "GNB","GNQ","KEN","LBR","LBY","LSO","MAR","MDG","MLI","MOZ","MRT",
        "MUS","MWI","MYT","NAM","NER","NGA","REU","RWA","SDN","SEN","SHN",
        "SLE","SOM","SSD","STP","SWZ","SYC","TCD","TGO","TUN","TZA","UGA",
        "ZAF","ZMB","ZWE","ATF",
    },
    "Americas": {
        "AIA","ARG","ATG","BES","BHS","BLM","BLZ","BMU","BOL","BRA","BRB",
        "CAN","CHL","COL","CRI","CUB","CYM","DMA","DOM","ECU","GLP","GRD",
        "GTM","GUF","GUY","HND","HTI","JAM","KNA","LCA","MEX","MSR","MTQ",
        "NIC","PAN","PER","PRI","PRY","SLV","SPM","SUR","TCA","TTO","URY",
        "USA","VCT","VEN","VGB","VIR","UMI",
    },
    "Asia": {
        "AFG","ARE","ARM","AZE","BGD","BHR","BRN","BTN","CHN","CYP","GEO",
        "IDN","IMN","IND","IRN","IRQ","ISR","JOR","JPN","KAZ","KGZ","KHM",
        "KOR","KWT","LAO","LBN","LBR","LBY","LKA","MDV","MMR","MNG","MYS",
        "NPL","OMN","PAK","PHL","PRK","PSE","QAT","RUS","SAU","SGP","SYR",
        "THA","TJK","TKM","TLS","TUR","TWN","UZB","VNM","XAD","YEM",
    },
    "Europe": {
        "ALA","ALB","AND","AUT","BEL","BGR","BIH","BLR","CHE","CZE","DEU",
        "DNK","ESP","EST","FIN","FRA","FRO","GBR","GGY","GRC","GRL","HRV",
        "HUN","IRL","ISL","ITA","JEY","LIE","LTU","LUX","LVA","MDA","MKD",
        "MLT","MNE","NLD","NOR","POL","PRT","ROU","SJM","SMR","SRB","SVK",
        "SVN","SWE","UKR","XKO",
    },
    "Oceania": {
        "ASM","AUS","COK","FJI","FSM","GUM","KIR","MHL","MNP","NCL","NRU",
        "NZL","PLW","PNG","PYF","SLB","TKL","TON","TUV","VUT","WLF","WSM",
    },
}
ISO3_TO_CONTINENT = {
    iso3: cont for cont, codes in CONTINENT_MAP.items() for iso3 in codes
}


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 7 — LOAD DATA
# ══════════════════════════════════════════════════════════════════════════════

print("Loading WQ data …")
df = pd.read_csv(WQ_PATH, encoding="latin-1")
df = df[(df["year"] >= YEAR_MIN) & (df["year"] <= YEAR_MAX)].copy()
df["continent"] = df["iso3"].map(ISO3_TO_CONTINENT)

print("Loading WASH exposure data …")
wash = pd.read_csv(WASH_PATH, encoding="latin-1")
wash = wash[(wash["year"] >= YEAR_MIN) & (wash["year"] <= YEAR_MAX)].copy()
wash = wash.rename(columns={"pop_unimproved_surface": "exposed_pop"})
wash = wash[["adm_id", "year", "exposed_pop"]]

# Annual WASH weight broadcast across all 12 months per admin-year
df = df.merge(wash, on=["adm_id", "year"], how="left")
print(f"  NaN exposed_pop: {df['exposed_pop'].isna().sum():,} / {len(df):,}")

# Cache adm_id sets per continent
CONT_ADM_IDS = {}
for cont in CONTINENTS:
    ids = set(df.loc[df["continent"] == cont, "adm_id"].unique())
    CONT_ADM_IDS[cont] = ids
    print(f"  {cont}: {len(ids):,} ADM1 units")


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 8 — WEIGHTED AGGREGATION
# ══════════════════════════════════════════════════════════════════════════════

def compute_weighted(indicator_col, adm_ids):
    """
    Exposed-population-weighted mean WQ class per (year, month).
    Returns (values, years, months) arrays, or None if no data.
    """
    sub = df[df["adm_id"].isin(adm_ids)].dropna(
        subset=[indicator_col, "exposed_pop"]
    )
    sub = sub[sub["exposed_pop"] > 0]
    if sub.empty:
        return None

    records = []
    for (yr, mo), g in sub.groupby(["year", "month"]):
        v, w = g[indicator_col].values, g["exposed_pop"].values
        mk   = ~np.isnan(v) & (w > 0)
        wm   = (np.sum(v[mk] * w[mk]) / np.sum(w[mk])
                if mk.sum() > 0 else np.nan)
        records.append((yr, mo, wm))

    arr   = np.array(records, dtype=float)
    order = np.lexsort((arr[:, 1], arr[:, 0]))
    arr   = arr[order]
    return arr[:, 2], arr[:, 0].astype(int), arr[:, 1].astype(int)


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 9 — GLOBAL RADIAL SCALE PER INDICATOR
# ══════════════════════════════════════════════════════════════════════════════

print("\nComputing global value ranges …")
GLOBAL_RANGE = {}
for ind in INDICATORS:
    all_vals = []
    for cont in CONTINENTS:
        r = compute_weighted(ind["col"], CONT_ADM_IDS[cont])
        if r is not None:
            all_vals.extend(r[0].tolist())
    finite = [v for v in all_vals if not np.isnan(v)]
    GLOBAL_RANGE[ind["short"]] = (
        (min(finite), max(finite)) if finite else (0.0, 1.0)
    )
    print(f"  {ind['short']}: {GLOBAL_RANGE[ind['short']]}")


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 10 — DRAW ONE SPIRAL PANEL
# ══════════════════════════════════════════════════════════════════════════════

def draw_spiral(ax, short, indicator_col, continent):
    ax.set_facecolor(BG)
    ax.set_aspect("equal")
    ax.axis("off")
    lim = R_MAX + 0.05
    ax.set_xlim(-lim, lim)
    ax.set_ylim(-lim, lim)

    # Grid spokes and reference circles
    for m in range(12):
        a = month_angle(m)
        ax.plot([0, np.cos(a) * R_MAX], [0, np.sin(a) * R_MAX],
                color=GRID, linewidth=0.3, zorder=1)
    for ri in range(6):
        r = R_MIN + ri / 5 * (R_MAX - R_MIN)
        ax.add_patch(Circle((0, 0), r, fill=False, edgecolor=GRID,
                            linewidth=0.25, linestyle="--", zorder=1))

    result = compute_weighted(indicator_col, CONT_ADM_IDS[continent])
    if result is None:
        ax.text(0, 0, "No data", ha="center", va="center",
                fontsize=9, color=FG2)
        return

    wm, years, months = result
    vmin, vmax = GLOBAL_RANGE[short]
    if np.isnan(vmin) or vmin == vmax:
        return

    # Grey annulus above the C3 threshold (unsafe zone)
    C3_VAL   = 3.0
    r_c3     = float(np.clip(
        R_MIN + (C3_VAL - vmin) / (vmax - vmin) * (R_MAX - R_MIN),
        R_MIN, R_MAX
    ))
    c3_inside = vmin < C3_VAL < vmax

    if c3_inside:
        ax.add_patch(Annulus((0, 0), R_MAX, R_MAX - r_c3,
                             facecolor="#999999", edgecolor="none",
                             alpha=0.13, zorder=2))
    elif C3_VAL <= vmin:
        ax.add_patch(Circle((0, 0), R_MAX, facecolor="#999999",
                            edgecolor="none", alpha=0.08, zorder=2))

    # Spiral line segments coloured by year; opacity ramps 0.15 → 1.0
    r_norm = R_MIN + np.clip(
        (wm - vmin) / (vmax - vmin), 0, 1
    ) * (R_MAX - R_MIN)
    ang  = np.array([month_angle(m - 1) for m in months])
    pts  = np.column_stack([r_norm * np.cos(ang), r_norm * np.sin(ang)])
    segs = np.array([[pts[k], pts[k + 1]] for k in range(len(pts) - 1)])
    alphas = np.linspace(0.15, 1.0, len(segs))
    rgba   = np.array([
        (*year_rgba(int(years[k + 1]))[:3], alphas[k])
        for k in range(len(segs))
    ])
    lc = LineCollection(segs, linewidth=0.5, zorder=5,
                        capstyle="round", joinstyle="round")
    lc.set_color(rgba)
    ax.add_collection(lc)

    # Class boundary rings and labels
    lab_ang = np.radians(240)
    lx, ly  = np.cos(lab_ang), np.sin(lab_ang)
    offset  = (R_MAX - R_MIN) * 0.07

    for bval in [2.0, 4.0, 5.0]:
        if vmin < bval < vmax:
            r_b = R_MIN + (bval - vmin) / (vmax - vmin) * (R_MAX - R_MIN)
            ax.add_patch(Circle((0, 0), r_b, fill=False,
                                edgecolor="#777777", linewidth=0.3,
                                linestyle="--", zorder=7, alpha=0.75))
            ax.text(lx * (r_b + offset), ly * (r_b + offset),
                    f"C{int(bval)}",
                    ha="center", va="center", fontsize=5,
                    color="#777777", zorder=9,
                    bbox=dict(boxstyle="round,pad=0.06", fc="white",
                              ec="none", alpha=0.80))

    if c3_inside:
        ax.add_patch(Circle((0, 0), r_c3, fill=False,
                            edgecolor="#555555", linewidth=0.5,
                            linestyle="--", zorder=6, alpha=0.85))
        ax.text(lx * (r_c3 + offset), ly * (r_c3 + offset), "C3",
                ha="center", va="center", fontsize=5,
                color="#555555", zorder=10,
                bbox=dict(boxstyle="round,pad=0.05", fc="white",
                          ec="none", alpha=0.85))

    ax.add_patch(Circle((0, 0), 0.010, color="#999999", zorder=9))


# ══════════════════════════════════════════════════════════════════════════════
#  SECTION 11 — BUILD AND SAVE FIGURE
# ══════════════════════════════════════════════════════════════════════════════

print("\nBuilding figure …")
N_ROWS, N_COLS = 4, 5
FIG_W = 7.09   # 180 mm — Nature Portfolio two-column width
FIG_H = FIG_W * N_ROWS / N_COLS

fig = plt.figure(figsize=(FIG_W, FIG_H), facecolor=BG)
gs  = GridSpec(N_ROWS, N_COLS,
               left=0.10, right=0.98, top=0.95, bottom=0.04,
               wspace=0.0, hspace=0.0)

for r_idx, ind in enumerate(INDICATORS):
    for c_idx, cont in enumerate(CONTINENTS):
        ax = fig.add_subplot(gs[r_idx, c_idx])
        print(f"  {ind['short']} × {cont}")
        draw_spiral(ax, ind["short"], ind["col"], cont)

# Column and row labels
_col_w = (0.98 - 0.10) / N_COLS
for c_idx, cont in enumerate(CONTINENTS):
    fig.text(0.10 + (c_idx + 0.5) * _col_w, 0.962, cont,
             ha="center", va="bottom",
             fontsize=7, fontweight="bold", color=FG)

_row_h = (0.95 - 0.04) / N_ROWS
for r_idx, ind in enumerate(INDICATORS):
    fig.text(0.09, 0.95 - (r_idx + 0.5) * _row_h, ind["label"],
             ha="right", va="center",
             fontsize=7, fontweight="bold", color=FG, rotation=90)

os.makedirs(OUT_DIR, exist_ok=True)
stem = os.path.join(OUT_DIR, "wq_spiral_4row_5col_v19_global")

try:
    fig.savefig(stem + ".tiff", dpi=600, bbox_inches="tight",
                facecolor=BG, format="tiff",
                pil_kwargs={"compression": "tiff_lzw"})
    print(f"  TIFF → {stem}.tiff")
except Exception as e:
    print(f"  TIFF failed ({e}); skipping.")

fig.savefig(stem + ".png", dpi=300, bbox_inches="tight", facecolor=BG)
print(f"  PNG  → {stem}.png")
fig.savefig(stem + ".svg", bbox_inches="tight", facecolor=BG)
print(f"  SVG  → {stem}.svg")
fig.savefig(stem + ".pdf", bbox_inches="tight", facecolor=BG)
print(f"  PDF  → {stem}.pdf")

plt.close(fig)
print("\nDone. All outputs saved to:", OUT_DIR)