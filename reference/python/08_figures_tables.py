"""
08_figures_tables.py -- Phase C/D outputs: Tables 5-7, Figures 4-7.

Inputs : outputs/models/*.json (from 07_models.py), processed_data/*.csv
Outputs: outputs/tables/table5_regression_results.csv
         outputs/tables/table6_variance_decomposition.csv
         outputs/tables/table7_dollar_capture.csv
         outputs/figures/fig4_center_caterpillar.png
         outputs/figures/fig5_variance_decomposition.png
         outputs/figures/fig6_marginal_effects.png
         outputs/figures/fig7_dollar_capture.png
"""
import json
import os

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

BLUE, ORANGE, GRAY, DARK = "#3B6FB6", "#E1701A", "#8A8F98", "#2A2E35"
plt.rcParams.update({
    "figure.dpi": 200, "savefig.dpi": 300, "font.size": 9,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": "#E3E5E8", "grid.linewidth": 0.6,
    "axes.axisbelow": True, "font.family": "DejaVu Sans",
})

LOGIT_RESID_VAR = np.pi ** 2 / 3.0


def load(name):
    with open(f"outputs/models/{name}.json") as f:
        return json.load(f)


df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
cs = pd.read_csv("processed_data/center_summary.csv")
models = {n: load(n) for n in ["M0", "M1A", "M1B", "M2", "M3", "M4", "M5", "M5PB",
                               "M7_attractive", "M7_marginal"]
          if os.path.exists(f"outputs/models/{n}.json")}

# ---------------- Table 5: regression results (long format) ----------------
rows = []
for name, r in models.items():
    for term, (coef, sd) in r["fe"].items():
        rows.append([name, term, coef, sd, np.exp(coef)])
    for comp, s in r["vc_sd_components"].items():
        rows.append([name, f"sd({comp})", s, np.nan, np.nan])
t5 = pd.DataFrame(rows, columns=["model", "term", "estimate", "sd", "odds_ratio"]).round(4)
t5.to_csv("outputs/tables/table5_regression_results.csv", index=False)

# ---------------- Table 6: variance decomposition ladder ----------------
rows = []
null_var = models["M0"]["vc_sd_components"]["center"] ** 2
for name in ["M0", "M1A", "M1B", "M2", "M3", "M4", "M5"]:
    if name not in models:
        continue
    r = models[name]
    s2c = r["vc_sd_components"].get("center", 0.0) ** 2
    s2a = r["vc_sd_components"].get("assessment", 0.0) ** 2
    total = s2c + s2a + LOGIT_RESID_VAR
    rows.append([name, s2c, s2a, s2c / total,
                 (s2a / total) if s2a else np.nan,
                 float(np.exp(np.sqrt(2 * s2c) * 0.6745)),
                 100 * (null_var - s2c) / null_var])
t6 = pd.DataFrame(rows, columns=["model", "var_center", "var_assessment",
                                 "icc_center", "icc_assessment", "mor_center",
                                 "pct_center_var_reduction_vs_null"]).round(4)
t6.to_csv("outputs/tables/table6_variance_decomposition.csv", index=False)
print("Table 6:\n", t6.to_string(index=False))

# ---------------- Figure 4: caterpillar (M5 if present else M4) ----------------
src = "M5" if "M5" in models else "M4"
re = models[src]["re"]["center"]
cat = pd.DataFrame({"center": re["labels"], "effect": re["mean"], "sd": re["sd"]})
cat = cat.sort_values("effect").reset_index(drop=True)
# anonymize: C01..C37 in adjusted-rank order (named mapping goes to appendix)
cat["anon"] = [f"C{i+1:02d}" for i in range(len(cat))]
cat[["anon", "center", "effect", "sd"]].to_csv(
    "outputs/appendix/center_effect_named_mapping.csv", index=False)

sig = (cat["effect"] - 1.96 * cat["sd"] > 0) | (cat["effect"] + 1.96 * cat["sd"] < 0)
fig, ax = plt.subplots(figsize=(7.2, 5.4))
ax.axvline(0, color=GRAY, lw=1.0, ls="--")
ax.errorbar(cat["effect"], np.arange(len(cat)), xerr=1.96 * cat["sd"],
            fmt="none", ecolor="#C3C7CC", elinewidth=1.1, capsize=0, zorder=2)
ax.scatter(cat.loc[~sig, "effect"], np.flatnonzero(~sig), s=22, color=BLUE,
           edgecolor="white", linewidth=0.5, zorder=3, label="CI crosses zero")
ax.scatter(cat.loc[sig, "effect"], np.flatnonzero(sig), s=26, color=ORANGE,
           edgecolor="white", linewidth=0.5, zorder=4, label="CI excludes zero")
ax.set_yticks(np.arange(len(cat)), cat["anon"], fontsize=6.5)
ax.set_xlabel("Adjusted center effect (log-odds), full model")
ax.set_title("Adjusted center effects with 95% intervals", fontsize=10)
ax.legend(frameon=False, fontsize=7.5, loc="lower right")
fig.tight_layout()
fig.savefig("outputs/figures/fig4_center_caterpillar.png")
fig.savefig("outputs/figures/fig4_center_caterpillar.pdf")
plt.close(fig)

# ---------------- Figure 5: variance decomposition bars ----------------
lab = {"M0": "Null", "M1B": "+ economics", "M2": "+ rec type",
       "M3": "+ facility", "M4": "+ year/region", "M5": "+ assessment RI"}
sub = t6[t6["model"].isin(lab)].copy()
fig, ax = plt.subplots(figsize=(6.4, 3.6))
x = np.arange(len(sub))
ax.bar(x, sub["var_center"], width=0.62, color=BLUE, label="Center variance")
for i, v in enumerate(sub["var_center"]):
    ax.text(i, v + 0.003, f"{v:.3f}", ha="center", fontsize=7.5, color=DARK)
ax.set_xticks(x, [lab[m] for m in sub["model"]], fontsize=8)
ax.set_ylabel("Center-level variance (latent logit scale)")
ax.set_title("Center variance survives every control block", fontsize=10)
fig.tight_layout()
fig.savefig("outputs/figures/fig5_variance_decomposition.png")
fig.savefig("outputs/figures/fig5_variance_decomposition.pdf")
plt.close(fig)

# ---------------- Figure 6: marginal effects (reference profile) --------------
blocks = m07.build_design(df)


def curve(model_name, var_raw, zcol, grid_raw, block):
    r = models[model_name]
    beta = r["fe"][zcol][0]
    icept = r["fe"]["Intercept"][0]
    raw = np.log1p(grid_raw)
    mu, sdv = df[var_raw].pipe(lambda s: (np.log1p(s).mean(), np.log1p(s).std()))
    z = (raw - mu) / sdv
    return 1 / (1 + np.exp(-(icept + beta * z)))


fig, axes = plt.subplots(1, 3, figsize=(9.6, 3.1), sharey=True)
specs = [
    ("Payback (years)", "payback_years", "log_payback", np.linspace(0.05, 10, 200), "M5PB"),
    ("Recommended cost (2024 $)", "recommended_cost_real", "log_cost",
     np.geomspace(100, 1e6, 200), "M5"),
    ("Annual savings (2024 $)", "total_annual_savings_real", "log_savings",
     np.geomspace(100, 1e6, 200), "M5"),
]
for ax, (label, var, zcol, grid, mname) in zip(axes, specs):
    if mname not in models:
        continue
    p = curve(mname, var, zcol, grid, None)
    ax.plot(grid, p, color=BLUE, lw=2)
    if grid.max() / max(grid.min(), 1e-9) > 100:
        ax.set_xscale("log")
    ax.set_xlabel(label, fontsize=8.5)
axes[0].set_ylabel("Pr(implemented), reference profile")
fig.suptitle("Predicted implementation probability by project economics", fontsize=10, y=1.02)
fig.tight_layout()
fig.savefig("outputs/figures/fig6_marginal_effects.png", bbox_inches="tight")
fig.savefig("outputs/figures/fig6_marginal_effects.pdf", bbox_inches="tight")
plt.close(fig)

# ---------------- Phase D: dollar-weighted model + Figure 7 / Table 7 ---------
X4 = pd.concat([blocks["econ_cs"], blocks["rectype"], blocks["facility"],
                blocks["timegeo"]], axis=1)
cdum = pd.get_dummies(df["CENTER"], prefix="ctr", drop_first=True, dtype=float)
Xfe = sm.add_constant(pd.concat([X4, cdum], axis=1)).astype(float)
y = df["implemented"].astype(float)

w = df["total_annual_savings_real"].clip(lower=1.0)
w = w / w.mean()

fit_u = sm.GLM(y, Xfe, family=sm.families.Binomial()).fit()
fit_w = sm.GLM(y, Xfe, family=sm.families.Binomial(), freq_weights=w).fit()

ctr_cols = [c for c in Xfe.columns if c.startswith("ctr_")]
eff_u = fit_u.params[ctr_cols]
eff_w = fit_w.params[ctr_cols]
sd_u, sd_w = eff_u.std(), eff_w.std()
corr = np.corrcoef(eff_u, eff_w)[0, 1]

t7 = pd.DataFrame({
    "quantity": ["center fixed-effect SD (count model)",
                 "center fixed-effect SD (dollar-weighted model)",
                 "correlation of center effects (count vs dollar)",
                 "overall implementation rate (count)",
                 "overall dollar capture rate"],
    "value": [sd_u, sd_w, corr, df["implemented"].mean(),
              (df["total_annual_savings_real"] * df["implemented"]).sum()
              / df["total_annual_savings_real"].sum()],
}).round(4)
t7.to_csv("outputs/tables/table7_dollar_capture.csv", index=False)
print("\nTable 7:\n", t7.to_string(index=False))

fig, ax = plt.subplots(figsize=(6.2, 4.8))
sizes = 8 + 60 * (cs["recommended_dollars_real"] / cs["recommended_dollars_real"].max())
ax.scatter(cs["raw_impl_rate"], cs["dollar_capture_rate"], s=sizes, color=BLUE,
           alpha=0.75, edgecolor="white", linewidth=0.6)
lims = [0.15, 0.75]
ax.plot(lims, lims, color=GRAY, lw=1.0, ls="--")
ax.annotate("dollar capture = count rate", xy=(lims[1], lims[1]), fontsize=7.5,
            color="#555", ha="right", va="bottom")
ax.set_xlabel("Raw implementation rate (count basis)")
ax.set_ylabel("Dollar capture rate")
ax.set_title("Counting recommendations is not the same as capturing dollars", fontsize=10)
ax.set_xlim(*lims)
ax.set_ylim(0.05, 0.75)
fig.tight_layout()
fig.savefig("outputs/figures/fig7_dollar_capture.png")
fig.savefig("outputs/figures/fig7_dollar_capture.pdf")
plt.close(fig)

below = (cs["dollar_capture_rate"] < cs["raw_impl_rate"]).mean()
print(f"\nCenters with dollar capture BELOW count rate: {below:.0%}")
print("Figures 4-7 and Tables 5-7 written.")
