"""
09_robustness.py -- Phase E: does the center effect survive design changes?

Checks (plan section 12):
  R1 full-history sample 1981-2022 (63 centers; pre-2010 dollars nominal,
     absorbed by log scale + year effects)
  R2 pending recommendations counted as not implemented
  R3 center-size thresholds 50 and 250 (main = 100)
  R4 manufacturing only (NAICS 31-33)
  R5 top-1% outliers excluded
  R6 linear probability model with center-clustered SEs (model-form check)

Each variant refits the M4 specification (full fixed effects, center random
intercept). Outputs: outputs/tables/table8_robustness.csv,
outputs/figures/fig8_robustness.png, cached fits in outputs/models/.
"""
import json
import os
import subprocess
import sys

import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import statsmodels.api as sm

import importlib.util
spec = importlib.util.spec_from_file_location("m07", "scripts/07_models.py")
m07 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m07)

BLUE, ORANGE, GRAY = "#3B6FB6", "#E1701A", "#8A8F98"
plt.rcParams.update({
    "figure.dpi": 200, "savefig.dpi": 300, "font.size": 9,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": "#E3E5E8", "grid.linewidth": 0.6,
    "axes.axisbelow": True, "font.family": "DejaVu Sans",
})


def build_variant(suffix, env_extra):
    out = f"processed_data/analysis_recommendation_level{suffix}.csv"
    if not os.path.exists(out):
        env = dict(os.environ, ITAC_OUT_SUFFIX=suffix, **env_extra)
        subprocess.run([sys.executable, "scripts/build_analysis_dataset.py"],
                       env=env, check=True, capture_output=True)
    return pd.read_csv(out)


def fit_variant(tag, df):
    b = m07.build_design(df)
    X = pd.concat([b["econ_cs"], b["rectype"], b["facility"], b["timegeo"]], axis=1)
    res = m07.fit_model(f"robust_{tag}", df["implemented"].to_numpy(), X,
                        [("center", df["CENTER"])])
    s2c = res["vc_sd_components"]["center"] ** 2
    return {
        "variant": tag, "n": len(df),
        "centers": df["CENTER"].nunique(),
        "impl_rate": df["implemented"].mean(),
        "sd_center": np.sqrt(s2c),
        "icc_center": s2c / (s2c + np.pi ** 2 / 3),
        "mor": float(np.exp(np.sqrt(2 * s2c) * 0.6745)),
        "re": res["re"]["center"],
    }


rows = []
main_df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
rows.append(fit_variant("main_FY2010_2022", main_df))

rows.append(fit_variant("full_1981_2022",
                        build_variant("_full1981", {"ITAC_WINDOW_MIN": "1981"})))
rows.append(fit_variant("pending_as_N",
                        build_variant("_pendN", {"ITAC_PENDING_AS_N": "1"})))
rows.append(fit_variant("threshold_50",
                        build_variant("_min50", {"ITAC_CENTER_MIN": "50"})))
rows.append(fit_variant("threshold_250",
                        build_variant("_min250", {"ITAC_CENTER_MIN": "250"})))
rows.append(fit_variant("manufacturing_only",
                        main_df[main_df["sector_group"] == "31-33"]))
rows.append(fit_variant("outliers_excluded",
                        main_df[main_df["outlier_top1pct"] == 0]))

# R6: LPM with center dummies, cluster-robust (center) SEs -- model-form check
b = m07.build_design(main_df)
X = pd.concat([b["econ_cs"], b["rectype"], b["facility"], b["timegeo"],
               pd.get_dummies(main_df["CENTER"], prefix="ctr", drop_first=True,
                              dtype=float)], axis=1)
Xc = sm.add_constant(X).astype(float)
lpm = sm.OLS(main_df["implemented"].astype(float), Xc).fit(
    cov_type="cluster", cov_kwds={"groups": main_df["CENTER"]})
ctr_cols = [c for c in Xc.columns if c.startswith("ctr_")]
lpm_sd = lpm.params[ctr_cols].std()
lpm_range = lpm.params[ctr_cols].max() - lpm.params[ctr_cols].min()

# center-effect stability: correlation of REs with the main model, shared centers
def re_series(row):
    r = row["re"]
    return pd.Series(r["mean"], index=r["labels"])

base = re_series(rows[0])
stab = []
for row in rows[1:]:
    other = re_series(row)
    shared = base.index.intersection(other.index)
    stab.append(np.corrcoef(base[shared], other[shared])[0, 1])

t8 = pd.DataFrame([{k: v for k, v in r.items() if k != "re"} for r in rows]).round(4)
t8["re_corr_with_main"] = [1.0] + [round(s, 3) for s in stab]
lpm_row = pd.DataFrame([{
    "variant": "LPM_clustered (model form)", "n": len(main_df),
    "centers": main_df["CENTER"].nunique(), "impl_rate": main_df["implemented"].mean(),
    "sd_center": round(lpm_sd, 4), "icc_center": np.nan, "mor": np.nan,
    "re_corr_with_main": round(np.corrcoef(
        base[[c.replace("ctr_", "") for c in ctr_cols if c.replace("ctr_", "") in base.index]],
        lpm.params[[c for c in ctr_cols if c.replace("ctr_", "") in base.index]])[0, 1], 3),
}])
t8 = pd.concat([t8, lpm_row], ignore_index=True)
t8.to_csv("outputs/tables/table8_robustness.csv", index=False)
print(t8.to_string(index=False))
print(f"\nLPM center-effect range (percentage points): {lpm_range*100:.1f}")

# ---------------- Figure 8: MOR across specifications ----------------
plot = t8[t8["mor"].notna()].iloc[::-1]
fig, ax = plt.subplots(figsize=(6.6, 3.8))
ypos = np.arange(len(plot))
colors = [ORANGE if v == "main_FY2010_2022" else BLUE for v in plot["variant"]]
ax.scatter(plot["mor"], ypos, s=46, c=colors, edgecolor="white", linewidth=0.7, zorder=3)
for i, (mor, v) in enumerate(zip(plot["mor"], plot["variant"])):
    ax.text(mor + 0.012, i, f"{mor:.2f}", va="center", fontsize=7.5, color="#444")
ax.axvline(1.0, color=GRAY, lw=1.0, ls="--")
ax.set_yticks(ypos, plot["variant"], fontsize=8)
ax.set_xlabel("Median odds ratio for center effect")
ax.set_title("The center effect is stable across design choices", fontsize=10)
ax.set_xlim(0.95, max(plot["mor"]) + 0.12)
fig.tight_layout()
fig.savefig("outputs/figures/fig8_robustness.png")
fig.savefig("outputs/figures/fig8_robustness.pdf")
plt.close(fig)
print("Figure 8 and Table 8 written.")
