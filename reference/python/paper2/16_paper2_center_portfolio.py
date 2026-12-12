"""
16_paper2_center_portfolio.py -- Paper 2 phase D2: RQ5 center portfolio styles.

Builds three center-level portfolio-style covariates from pre-outcome report
structure and asks how much of the Paper 1 center effect they absorb:

  mean_report_length : mean recommendations per assessment
  bundle_coherence   : mean per-report Herfindahl of ARC-section shares
  ordering_entropy   : normalized Shannon entropy of the first-position ARC
                       section across the center's reports (high = no
                       consistent ordering convention)

Model: Paper 1 M5 spec (M4 fixed effects + center and assessment random
intercepts, variational Bayes reference estimator) with the three z-scored
portfolio covariates added as center-level fixed effects. The drop in the
center random-effect SD relative to M5 is the share of the center effect
explained by portfolio construction.

Inputs:  processed_data/analysis_recommendation_level.csv
Outputs: outputs/tables/paper2_rq5_center_portfolio.csv
         outputs/tables/paper2_rq5_variance_absorption.csv
         outputs/models/paper2_M5_portfolio.json
         outputs/figures/paper2_fig6_center_portfolio.png|pdf
"""
import importlib.util
import json
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

spec = importlib.util.spec_from_file_location("m07", "scripts/07_models.py")
m07 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m07)

df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
print(f"Recommendations: {len(df):,}")

# ======================================================================
# 1. Center portfolio-style covariates
# ======================================================================
def herfindahl(sections):
    shares = sections.value_counts(normalize=True)
    return float((shares ** 2).sum())

rep = df.groupby("assessment_id").agg(
    center=("CENTER", "first"),
    n_recs=("implemented", "size"),
)
rep["coherence"] = df.groupby("assessment_id")["arc_section"].apply(herfindahl)

first_pos = (df.sort_values("rec_order")
               .groupby("assessment_id")
               .agg(center=("CENTER", "first"),
                    first_section=("arc_section", "first")))

def norm_entropy(sections):
    p = sections.value_counts(normalize=True)
    k = len(p)
    if k <= 1:
        return 0.0
    return float(-(p * np.log(p)).sum() / np.log(k))

center_tab = rep.groupby("center").agg(
    mean_report_length=("n_recs", "mean"),
    bundle_coherence=("coherence", "mean"),
    n_assessments=("n_recs", "size"),
)
center_tab["ordering_entropy"] = first_pos.groupby("center")["first_section"] \
    .apply(norm_entropy)

print("\nCenter portfolio styles:")
print(center_tab.describe().round(3).to_string())
center_tab.round(4).to_csv("outputs/tables/paper2_rq5_center_portfolio.csv")

# ======================================================================
# 2. M5 + portfolio covariates
# ======================================================================
y = df["implemented"].to_numpy()
b = m07.build_design(df)
X4 = pd.concat([b["econ_cs"], b["rectype"], b["facility"], b["timegeo"]],
               axis=1)

port = df["CENTER"].map(center_tab["mean_report_length"]).rename("c_report_length")
port = pd.concat([
    m07.zscore(port),
    m07.zscore(df["CENTER"].map(center_tab["bundle_coherence"]).rename("c_bundle_coherence")),
    m07.zscore(df["CENTER"].map(center_tab["ordering_entropy"]).rename("c_ordering_entropy")),
], axis=1)

X_port = pd.concat([X4, port], axis=1)
print(f"\nFitting M5 + portfolio covariates ({X_port.shape[1]} fixed effects)...")

res = m07.fit_model("paper2_M5_portfolio", y, X_port,
                    [("center", df["CENTER"]), ("assessment", df["assessment_id"])])

m5 = json.load(open("outputs/models/M5.json"))
sd_m5 = m5["vc_sd_components"]["center"]
sd_port = res["vc_sd_components"]["center"]
var_m5, var_port = sd_m5 ** 2, sd_port ** 2
absorbed = 1 - var_port / var_m5

print(f"\nM5 center SD: {sd_m5:.4f}  (variance {var_m5:.4f})")
print(f"M5+portfolio center SD: {sd_port:.4f}  (variance {var_port:.4f})")
print(f"Center variance absorbed by portfolio style: {absorbed:.1%}")

print("\nPortfolio covariate fixed effects (per SD, log-odds):")
port_fe = {}
for k in ["c_report_length", "c_bundle_coherence", "c_ordering_entropy"]:
    coef, se = res["fe"][k]
    port_fe[k] = {"coef": round(coef, 4), "se": round(se, 4),
                  "OR": round(float(np.exp(coef)), 3)}
    print(f"  {k}: coef={coef:.4f} (SE {se:.4f}), OR={np.exp(coef):.3f}")

absorb_tab = pd.DataFrame({
    "metric": ["center_sd_M5", "center_sd_M5_portfolio",
               "center_var_M5", "center_var_M5_portfolio",
               "share_absorbed",
               "or_report_length", "or_bundle_coherence", "or_ordering_entropy"],
    "value": [round(sd_m5, 4), round(sd_port, 4),
              round(var_m5, 4), round(var_port, 4),
              round(absorbed, 4),
              port_fe["c_report_length"]["OR"],
              port_fe["c_bundle_coherence"]["OR"],
              port_fe["c_ordering_entropy"]["OR"]],
})
absorb_tab.to_csv("outputs/tables/paper2_rq5_variance_absorption.csv", index=False)

# ======================================================================
# 3. Figure 6: portfolio styles and the center effect
# ======================================================================
# Center raw implementation rate for the scatter panels
center_rate = df.groupby("CENTER")["implemented"].mean()
ct = center_tab.join(center_rate.rename("impl_rate"))

fig, axes = plt.subplots(1, 3, figsize=(12, 4))
panels = [("mean_report_length", "Mean report length (recs)"),
          ("bundle_coherence", "Bundle coherence (Herfindahl)"),
          ("ordering_entropy", "Ordering entropy (normalized)")]
for ax, (col, label) in zip(axes, panels):
    ax.scatter(ct[col], ct.impl_rate, s=np.sqrt(ct.n_assessments) * 3,
               alpha=0.6, color="#2c5f8a", edgecolor="white", linewidth=0.5)
    rho = ct[[col, "impl_rate"]].corr(method="spearman").iloc[0, 1]
    ax.set_xlabel(label)
    ax.set_title(f"Spearman rho = {rho:.2f}", fontsize=10)
axes[0].set_ylabel("Center implementation rate")
plt.suptitle("Center portfolio styles vs implementation (37 centers, "
             "marker size = assessments)", fontsize=11)
plt.tight_layout()
fig.savefig("outputs/figures/paper2_fig6_center_portfolio.png", dpi=300)
fig.savefig("outputs/figures/paper2_fig6_center_portfolio.pdf")
plt.close()
print("\nFigure 6 saved.")

print("\n" + "=" * 60)
print("PHASE D2 SUMMARY")
print("=" * 60)
print(f"Center variance absorbed by portfolio covariates: {absorbed:.1%}")
for k, v in port_fe.items():
    print(f"  {k}: OR {v['OR']} per SD")
