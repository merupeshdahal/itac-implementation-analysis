"""
fig1_program_history.py

Figure 1 of the paper: recommendation volume (a), implementation rate (b) and
real industrial energy prices (c) by assessment fiscal year, 1981 to 2022.

Run from the repository root:

    python3 scripts/fig1_program_history.py

WHY INDEXED AND NOT TWO Y-AXES

Electricity is priced in cents per kilowatthour and natural gas in dollars per
thousand cubic feet. Two y-scales on one panel make the crossing point of the
lines an artifact of the axis choice. Both series are converted to real 2024
dollars and indexed to 1981 = 100, so they share one axis and one unit.

DEFLATION

CPI-U annual averages, BLS series CUUR0000SA0, base 2024, the same deflator
the analysis dataset uses for recommendation dollars. The overlapping years are
asserted equal to reference/python/build_analysis_dataset.py at run time.

Inputs:  raw_data/mer_T09_08_electricity_price_by_sector.csv  (EIA MER 9.8, MSN ESICUUS)
         raw_data/mer_T09_10_natural_gas_prices.csv           (EIA MER 9.10, MSN NGINUUS)
         processed_data/analysis_recommendation_level_full1981.csv
           (the full-history variant; built by R/paper1/09_robustness.R, or
            by this script through the reference builder if it is missing)
Outputs: outputs/figures/figB_program_history.{png,pdf}
         outputs/tables/table10b_energy_prices_history_1981.csv
"""
import importlib.util
import os
import subprocess
import sys

import matplotlib
import numpy as np
import pandas as pd

matplotlib.use("Agg")
import matplotlib.pyplot as plt

BLUE, ORANGE, GRAY = "#3B6FB6", "#E1701A", "#8A8F98"
INK = "#222222"
plt.rcParams.update({
    "figure.dpi": 200, "savefig.dpi": 300, "font.size": 9,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": "#E3E5E8", "grid.linewidth": 0.6,
    "axes.axisbelow": True, "font.family": "DejaVu Sans",
    "text.color": INK, "axes.labelcolor": INK,
    "xtick.color": INK, "ytick.color": INK,
})

# CPI-U annual average, 1982-84 = 100, BLS series CUUR0000SA0.
CPI = {
    1981: 90.900, 1982: 96.500, 1983: 99.600, 1984: 103.900, 1985: 107.600,
    1986: 109.600, 1987: 113.600, 1988: 118.300, 1989: 124.000, 1990: 130.700,
    1991: 136.200, 1992: 140.300, 1993: 144.500, 1994: 148.200, 1995: 152.400,
    1996: 156.900, 1997: 160.500, 1998: 163.000, 1999: 166.600, 2000: 172.200,
    2001: 177.100, 2002: 179.900, 2003: 184.000, 2004: 188.900, 2005: 195.300,
    2006: 201.600, 2007: 207.342, 2008: 215.303, 2009: 214.537, 2010: 218.056,
    2011: 224.939, 2012: 229.594, 2013: 232.957, 2014: 236.736, 2015: 237.017,
    2016: 240.007, 2017: 245.120, 2018: 251.107, 2019: 255.657, 2020: 258.811,
    2021: 270.970, 2022: 292.655, 2023: 304.702, 2024: 313.689,
}
BASE_YEAR = 2024

# The build script is the authority for the overlap; assert agreement so the
# two deflators cannot silently diverge.
spec = importlib.util.spec_from_file_location(
    "builder", "reference/python/build_analysis_dataset.py")
builder = importlib.util.module_from_spec(spec)
spec.loader.exec_module(builder)
for yr, val in builder.CPI.items():
    if yr in CPI and abs(CPI[yr] - val) > 1e-9:
        raise SystemExit(
            f"CPI mismatch for {yr}: this script {CPI[yr]}, "
            f"build_analysis_dataset.py {val}"
        )
print(f"CPI agrees with build_analysis_dataset.py on "
      f"{len(set(CPI) & set(builder.CPI))} overlapping years")


def real_2024(nominal, year):
    return nominal * CPI[BASE_YEAR] / year.map(CPI)


def annual_series(path, msn, label):
    """Annual observations of one MER series, deflated to 2024 dollars.

    In Monthly Energy Review CSVs a YYYYMM ending in 13 is that year's annual
    average; every other value is a month. Missing observations arrive as the
    literal string "Not Available", so Value is coerced rather than cast.
    """
    df = pd.read_csv(path)
    s = df[(df["MSN"] == msn)
           & (df["YYYYMM"].astype(str).str.endswith("13"))].copy()
    s["year"] = s["YYYYMM"].astype(str).str[:4].astype(int)
    s["nominal"] = pd.to_numeric(s["Value"], errors="coerce")
    s = s[(s["year"] >= 1981) & (s["year"] <= 2022)][["year", "nominal"]]

    gaps = s.loc[s["nominal"].isna(), "year"].tolist()
    if gaps:
        raise SystemExit(f"{label}: missing annual values for {gaps}")
    if len(s) != 42:
        raise SystemExit(f"{label}: expected 42 annual values, got {len(s)}")

    s = s.sort_values("year").reset_index(drop=True)
    s["real"] = real_2024(s["nominal"], s["year"])
    s["index_1981"] = s["real"] / s["real"].iloc[0] * 100.0
    s["unit"] = df.loc[df["MSN"] == msn, "Unit"].iloc[0].strip()
    s["series"] = label
    return s


elec = annual_series("raw_data/mer_T09_08_electricity_price_by_sector.csv",
                     "ESICUUS", "Electricity")
gas = annual_series("raw_data/mer_T09_10_natural_gas_prices.csv",
                    "NGINUUS", "Natural gas")

for s in (elec, gas):
    lo, hi = s["real"].min(), s["real"].max()
    print(f"{s['series'].iloc[0]:14s} real 2024 {lo:6.2f} to {hi:6.2f}  "
          f"1981 {s['real'].iloc[0]:6.2f} -> 2022 {s['real'].iloc[-1]:6.2f}  "
          f"({s['real'].iloc[-1] / s['real'].iloc[0] * 100 - 100:+.0f}%)  "
          f"[{s['unit'].iloc[0]}]")

# ---------------------------------------------------------------- ITAC history
hist_path = "processed_data/analysis_recommendation_level_full1981.csv"
if not os.path.exists(hist_path):
    print("building the full-history variant (not cached) ...")
    env = dict(os.environ, ITAC_OUT_SUFFIX="_full1981", ITAC_WINDOW_MIN="1981")
    subprocess.run([sys.executable, "reference/python/build_analysis_dataset.py"],
                   env=env, check=True)

df = pd.read_csv(hist_path, usecols=["assessment_year", "implemented"])
g = (df.groupby("assessment_year")["implemented"]
       .agg(["size", "mean"]).reset_index())
g = g[(g["assessment_year"] >= 1981) & (g["assessment_year"] <= 2022)]
program_mean = g["mean"].mul(g["size"]).sum() / g["size"].sum() * 100

late = g[g["assessment_year"] >= 1992]
late_mean = late["mean"].mul(late["size"]).sum() / late["size"].sum() * 100
early = g[(g["assessment_year"] >= 1984) & (g["assessment_year"] <= 1991)]
early_lo, early_hi = early["mean"].min() * 100, early["mean"].max() * 100

# ---------------------------------------------------------------------- figure
fig, (ax1, ax2, ax3) = plt.subplots(
    3, 1, figsize=(6.8, 7.0), sharex=True, height_ratios=[1.0, 1.1, 1.2])

# (a) recommendation volume
ax1.bar(g["assessment_year"], g["size"], color=BLUE, width=0.8, alpha=0.85)
ax1.set_ylabel("Recommendations")
ax1.set_title("(a) Recommendation volume", loc="left", fontsize=9.5,
              color=INK, pad=4)

# (b) implementation rate, y-axis fixed at 20-80 percent.
# The series is not flat across the whole history, so a single full-period
# average line would misrepresent it. The post-1992 average is drawn over the
# years it actually describes, with the regime break marked.
ax2.plot(g["assessment_year"], g["mean"] * 100, color=ORANGE, lw=2.0)
ax2.axvline(1991.5, color=GRAY, lw=0.9, ls=":")
ax2.hlines(late_mean, 1992, 2022, color=GRAY, lw=1.2, ls="--")
ax2.annotate(f"1992-2022 average {late_mean:.0f}%",
             xy=(2000, late_mean), xytext=(0, -13),
             textcoords="offset points", fontsize=7.5, color="#5A5F68",
             ha="center")
ax2.annotate(f"1984-1991\n{early_lo:.0f}-{early_hi:.0f}%",
             xy=(1987.5, 66), fontsize=7.5, color="#5A5F68", ha="center")
ax2.set_ylabel("Implementation rate (%)")
ax2.set_ylim(20, 80)
ax2.set_yticks([20, 30, 40, 50, 60, 70, 80])
ax2.set_title("(b) Implementation rate", loc="left", fontsize=9.5,
              color=INK, pad=4)

# (c) real industrial energy prices, indexed, one axis
ax3.axhline(100, color=GRAY, lw=0.9, ls=":")
for s, colour in ((elec, BLUE), (gas, ORANGE)):
    ax3.plot(s["year"], s["index_1981"], color=colour, lw=2.0)
ax3.set_ylabel("Real price, index\n(1981 = 100)")
ax3.set_xlabel("Assessment fiscal year")
ax3.set_title("(c) Real industrial energy prices", loc="left", fontsize=9.5,
              color=INK, pad=4)

# Direct labels inside the axes, so identity never rests on colour alone and
# the shared x-axis needs no right-hand margin (a margin here would leave dead
# space in panels (a) and (b)). Each label sits where its own series is far
# from the other: the gas spike of 2008, and the flat electricity stretch.
ax3.annotate("Natural gas", xy=(2008, gas.loc[gas.year == 2008, "index_1981"].iloc[0]),
             xytext=(0, 8), textcoords="offset points",
             fontsize=8.5, color=ORANGE, ha="center")
ax3.annotate("Electricity", xy=(2013, elec.loc[elec.year == 2013, "index_1981"].iloc[0]),
             xytext=(0, 9), textcoords="offset points",
             fontsize=8.5, color=BLUE, ha="center")

ax3.set_xlim(1980.3, 2022.7)
ax3.set_xticks(range(1985, 2023, 5))
for ax in (ax1, ax2, ax3):
    ax.tick_params(length=3)

fig.align_ylabels()
fig.tight_layout(h_pad=1.6)
fig.savefig("outputs/figures/figB_program_history.png", bbox_inches="tight")
fig.savefig("outputs/figures/figB_program_history.pdf", bbox_inches="tight")
plt.close(fig)

# ------------------------------------------------------------------ price table
out = pd.concat([elec, gas], ignore_index=True)[
    ["series", "year", "nominal", "real", "index_1981", "unit"]].round(4)
out.to_csv("outputs/tables/table10b_energy_prices_history_1981.csv", index=False)

print("\nwrote outputs/figures/figB_program_history.{png,pdf}")
print("wrote outputs/tables/table10b_energy_prices_history_1981.csv")
print(f"\nimplementation rate band 1981-2022: "
      f"{g['mean'].min() * 100:.1f}% to {g['mean'].max() * 100:.1f}%, "
      f"volume-weighted average {program_mean:.1f}%")
