"""
06_descriptive_statistics.py -- Phase B: descriptives + Figure 3 funnel plot.

Inputs : processed_data/analysis_recommendation_level.csv
Outputs: outputs/tables/table3_descriptive_statistics.csv
         outputs/tables/table4_center_summary.csv
         outputs/tables/desc_by_arc_type.csv
         outputs/tables/desc_by_sector.csv
         outputs/tables/desc_by_year.csv
         outputs/figures/fig3_funnel_plot.png (+ .pdf)

The R mirror is scripts/06_descriptive_statistics.R (canonical pipeline).
"""
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

# Publication style: recessive grid, no chartjunk, CVD-safe blue/orange accents.
BLUE, ORANGE, GRAY = "#3B6FB6", "#E1701A", "#8A8F98"
plt.rcParams.update({
    "figure.dpi": 200, "savefig.dpi": 300, "font.size": 9,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": "#E3E5E8", "grid.linewidth": 0.6,
    "axes.axisbelow": True, "font.family": "DejaVu Sans",
})

df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
N = len(df)

# ---------------- Table 3: descriptive statistics ----------------
cont = {
    "Recommended annual savings (real 2024 $)": "total_annual_savings_real",
    "Recommended cost (real 2024 $)": "recommended_cost_real",
    "Payback (years)": "payback_years",
    "Facility sales ($)": "sales",
    "Facility employees": "employees",
    "Plant area (sq ft)": "plant_area",
    "Facility energy cost ($)": "energy_cost",
    "Recommendations per assessment": "recc_count",
    "Center prior assessments": "center_prior_assessments",
    "Center age at assessment (years)": "center_age_at_assessment",
}
rows = []
for label, c in cont.items():
    s = df[c]
    miss_col = {"sales": "sales_missing", "employees": "employees_missing",
                "plant_area": "plant_area_missing", "energy_cost": "energy_cost_missing",
                "recommended_cost_real": "rec_cost_missing",
                "payback_years": "payback_missing",
                "total_annual_savings_real": "savings_missing"}.get(c)
    pct_miss = df[miss_col].mean() * 100 if miss_col in df.columns else 0.0
    rows.append([label, s.mean(), s.median(), s.std(), s.quantile(.25), s.quantile(.75), pct_miss])
t3 = pd.DataFrame(rows, columns=["variable", "mean", "median", "sd", "p25", "p75", "pct_missing_before_imputation"])
t3.iloc[:, 1:] = t3.iloc[:, 1:].round(2)
t3.to_csv("outputs/tables/table3_descriptive_statistics.csv", index=False)

# ---------------- Table 4: center summary (already built; enrich with SE) ----
cs = pd.read_csv("processed_data/center_summary.csv")
cs["se"] = np.sqrt(cs["raw_impl_rate"] * (1 - cs["raw_impl_rate"]) / cs["recommendations"])
cs.to_csv("outputs/tables/table4_center_summary.csv", index=False)

# ---------------- Slice descriptives ----------------
def slice_table(by, out):
    g = df.groupby(by).agg(
        recommendations=("implemented", "size"),
        impl_rate=("implemented", "mean"),
        median_cost=("recommended_cost_real", "median"),
        median_savings=("total_annual_savings_real", "median"),
        median_payback=("payback_years", "median"),
        dollar_capture=("total_annual_savings_real",
                        lambda s: (s * df.loc[s.index, "implemented"]).sum() / s.sum()),
    ).round(3).sort_values("recommendations", ascending=False)
    g.to_csv(out)
    return g

by_arc = slice_table("arc_type", "outputs/tables/desc_by_arc_type.csv")
by_sec = slice_table("sector_group", "outputs/tables/desc_by_sector.csv")
by_year = df.groupby("assessment_year").agg(
    recommendations=("implemented", "size"), impl_rate=("implemented", "mean")).round(3)
by_year.to_csv("outputs/tables/desc_by_year.csv")

# ---------------- Figure 3: funnel plot ----------------
pbar = df["implemented"].mean()
n_grid = np.linspace(max(cs["recommendations"].min() * 0.8, 30), cs["recommendations"].max() * 1.08, 400)
se_grid = np.sqrt(pbar * (1 - pbar) / n_grid)

fig, ax = plt.subplots(figsize=(7.0, 4.6))
ax.fill_between(n_grid, pbar - 3.09 * se_grid, pbar + 3.09 * se_grid,
                color=GRAY, alpha=0.10, label="99.8% limits")
ax.fill_between(n_grid, pbar - 1.96 * se_grid, pbar + 1.96 * se_grid,
                color=GRAY, alpha=0.16, label="95% limits")
ax.axhline(pbar, color=GRAY, lw=1.2, ls="--")
ax.annotate(f"program mean {pbar:.1%}", xy=(n_grid[-1], pbar), ha="right",
            va="bottom", fontsize=8, color="#555")

outside = np.abs(cs["raw_impl_rate"] - pbar) > 3.09 * cs["se"]
ax.scatter(cs.loc[~outside, "recommendations"], cs.loc[~outside, "raw_impl_rate"],
           s=26, color=BLUE, alpha=0.85, edgecolor="white", linewidth=0.6, zorder=3,
           label="center (within limits)")
ax.scatter(cs.loc[outside, "recommendations"], cs.loc[outside, "raw_impl_rate"],
           s=30, color=ORANGE, alpha=0.95, edgecolor="white", linewidth=0.6, zorder=4,
           label="center (outside 99.8% limits)")

ax.set_xlabel("Known-status recommendations per center (FY2010–2022)")
ax.set_ylabel("Raw implementation rate")
ax.set_title("Raw implementation rate by center, with binomial control limits", fontsize=10)
ax.legend(frameon=False, fontsize=7.5, loc="lower right")
ax.set_ylim(0.10, 0.80)
fig.tight_layout()
fig.savefig("outputs/figures/fig3_funnel_plot.png")
fig.savefig("outputs/figures/fig3_funnel_plot.pdf")
plt.close(fig)

n_out = int(outside.sum())
print("PHASE B DESCRIPTIVES COMPLETE")
print(f"  N = {N:,} | centers = {len(cs)} | program mean impl rate = {pbar:.3f}")
print(f"  Raw center rates: {cs['raw_impl_rate'].min():.3f} to {cs['raw_impl_rate'].max():.3f}")
print(f"  Centers outside 99.8% binomial limits: {n_out} of {len(cs)}")
print(f"  Dollar capture overall: "
      f"{(df['total_annual_savings_real']*df['implemented']).sum()/df['total_annual_savings_real'].sum():.3f}")
print("  By ARC type:")
print(by_arc[["recommendations", "impl_rate", "dollar_capture"]].to_string())
