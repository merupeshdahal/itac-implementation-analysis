"""
18_paper2_tables.py -- Paper 2 phase F2: manuscript-facing tables.

Assembles the remaining numbers the manuscript cites that were not yet in a
committed artifact:

  paper2_choice_set_descriptives.csv : menu-size distribution facts
  paper2_rq1_count_scaling.csv       : implemented-count vs menu-size fit
  paper2_rq2_standardized.csv        : within-report conditional-logit
                                       effects per SD beside Paper 1 M5
                                       between-firm per-SD odds ratios

All inputs are the committed analysis dataset and model artifacts.
"""
import json
import numpy as np
import pandas as pd
from scipy import stats

df = pd.read_csv("processed_data/analysis_recommendation_level.csv")

# ── choice-set descriptives ───────────────────────────────────────────
g = df.groupby("assessment_id")["implemented"].agg(["size", "sum", "mean"])
desc = pd.DataFrame({
    "metric": ["assessments", "recommendations", "mean_menu_size",
               "median_menu_size", "share_menu_5plus", "share_all_or_nothing",
               "share_none_implemented", "share_all_implemented",
               "share_with_within_variation"],
    "value": [len(g), len(df), round(g["size"].mean(), 2),
              g["size"].median(), round((g["size"] >= 5).mean(), 4),
              round(((g["mean"] == 0) | (g["mean"] == 1)).mean(), 4),
              round((g["mean"] == 0).mean(), 4),
              round((g["mean"] == 1).mean(), 4),
              round(((g["mean"] > 0) & (g["mean"] < 1)).mean(), 4)],
})
desc.to_csv("outputs/tables/paper2_choice_set_descriptives.csv", index=False)
print(desc.to_string(index=False))

# ── implemented-count scaling ─────────────────────────────────────────
slope, intercept, r, p, se = stats.linregress(g["size"], g["sum"])
scal = pd.DataFrame({
    "metric": ["slope", "intercept", "r", "p", "slope_se"],
    "value": [round(slope, 4), round(intercept, 4), round(r, 4),
              p, round(se, 4)],
})
scal.to_csv("outputs/tables/paper2_rq1_count_scaling.csv", index=False)
print(f"\ncount scaling: slope={slope:.3f}, r={r:.3f}")

# ── standardized within-report vs between-firm comparison ────────────
clogit = json.load(open("outputs/models/paper2_rq2_clogit.json"))
m5 = json.load(open("outputs/models/M5.json"))
m5pb = json.load(open("outputs/models/M5PB.json"))

sds = {k: float(df[k].std()) for k in
       ["log_cost", "log_savings", "log_payback", "rec_order"]}
# rec_order in M5 was z-scored after clipping at 25; use the clipped SD
sds["rec_order"] = float(df["rec_order"].clip(upper=25)
                         .fillna(df["rec_order"].median()).std())

between = {
    "log_cost": np.exp(m5["fe"]["log_cost"][0]),
    "log_savings": np.exp(m5["fe"]["log_savings"][0]),
    "log_payback": np.exp(m5pb["fe"]["log_payback"][0]),
    "rec_order": np.exp(m5["fe"]["rec_order"][0]),
}

rows = []
for k in ["log_cost", "log_savings", "log_payback", "rec_order"]:
    c = clogit["coefficients"][k]
    or_per_sd = float(np.exp(c["coef"] * sds[k]))
    rows.append([k, sds[k], c["coef"], c["OR"], round(or_per_sd, 3),
                 round(float(between[k]), 3)])

std_tab = pd.DataFrame(rows, columns=[
    "predictor", "sd", "within_coef_per_unit", "within_OR_per_unit",
    "within_OR_per_sd", "between_OR_per_sd_M5"])
std_tab["sd"] = std_tab["sd"].round(3)
std_tab.to_csv("outputs/tables/paper2_rq2_standardized.csv", index=False)
print("\n" + std_tab.to_string(index=False))
