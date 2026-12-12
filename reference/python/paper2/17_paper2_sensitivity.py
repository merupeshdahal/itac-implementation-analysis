"""
17_paper2_sensitivity.py -- Paper 2 phase E2: sensitivity ladder for RQ2/RQ3.

Reruns the two core Paper 2 results on the Paper 1 robustness samples:

  main       FY2010-2022, threshold 100 (baseline, from B2)
  full_hist  FY1981-2022 (63 centers)
  pending_N  pending recommendations counted as not implemented
  thresh_50  center threshold 50
  thresh_250 center threshold 250
  mfg_only   manufacturing only (NAICS 31-33)

For each sample:
  RQ2: conditional logit within assessment (log cost, log savings,
       log payback, rec order)
  RQ3: same-section peer lift and the propensity-controlled peer logit
       (clustered SE), plus an LPM form check on the main sample

Variant datasets are built on demand by scripts/build_analysis_dataset.py
with the documented env overrides and cached in processed_data/.

Outputs: outputs/tables/paper2_rq_sensitivity.csv
         outputs/figures/paper2_fig7_sensitivity.png|pdf
         outputs/models/paper2_sensitivity.json
"""
import json
import os
import subprocess
import sys

import numpy as np
import pandas as pd
import statsmodels.api as sm
from statsmodels.discrete.conditional_models import ConditionalLogit
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt


def build_variant(suffix, env_extra):
    out = f"processed_data/analysis_recommendation_level{suffix}.csv"
    if not os.path.exists(out):
        print(f"  building {out} ...")
        env = dict(os.environ, ITAC_OUT_SUFFIX=suffix, **env_extra)
        subprocess.run([sys.executable, "scripts/build_analysis_dataset.py"],
                       env=env, check=True, capture_output=True)
    return pd.read_csv(out)


PREDICTORS = ["log_cost", "log_savings", "log_payback", "rec_order"]


def rq2_clogit(df):
    vary = df.groupby("assessment_id")["implemented"].agg(["mean", "size"])
    vary = vary[(vary["mean"] > 0) & (vary["mean"] < 1) & (vary["size"] >= 2)]
    d = df[df.assessment_id.isin(vary.index)].dropna(subset=PREDICTORS)
    d = d.sort_values("assessment_id")
    fit = ConditionalLogit(d["implemented"], d[PREDICTORS],
                           groups=d["assessment_id"]).fit(disp=0)
    return {k: {"coef": round(float(fit.params[k]), 4),
                "se": round(float(fit.bse[k]), 4),
                "OR": round(float(np.exp(fit.params[k])), 3)}
            for k in PREDICTORS} | {"n_obs": int(fit.nobs)}


def rq3_bundling(df, lpm=False):
    peer = df.groupby(["assessment_id", "arc_section"]).agg(
        sec_impl=("implemented", "sum"), sec_n=("implemented", "size"),
    ).reset_index()
    d = df.merge(peer, on=["assessment_id", "arc_section"], how="left")
    d = d[d.sec_n > 1].copy()
    d["any_peer"] = ((d.sec_impl - d.implemented) > 0).astype(int)
    r0 = d.loc[d.any_peer == 0, "implemented"].mean()
    r1 = d.loc[d.any_peer == 1, "implemented"].mean()

    n_per = d.groupby("assessment_id")["implemented"].transform("size")
    a_rate = d.groupby("assessment_id")["implemented"].transform("mean")
    d["ar_excl"] = (a_rate * n_per - d.implemented) / (n_per - 1)

    cols = ["any_peer", "ar_excl", "log_cost", "log_savings", "log_payback"]
    dm = d.dropna(subset=cols)
    X = sm.add_constant(dm[cols])
    y = dm["implemented"]
    kw = dict(cov_type="cluster", cov_kwds={"groups": dm["assessment_id"]})
    fit = (sm.OLS(y, X).fit(**kw) if lpm
           else sm.Logit(y, X).fit(disp=0, **kw))
    return {"rate_no_peer": round(float(r0), 4),
            "rate_peer": round(float(r1), 4),
            "lift": round(float(r1 - r0), 4),
            "peer_coef": round(float(fit.params["any_peer"]), 4),
            "peer_se": round(float(fit.bse["any_peer"]), 4),
            "peer_t": round(float(fit.tvalues["any_peer"]), 1),
            "n_obs": int(fit.nobs)}


VARIANTS = [
    ("main", "", {}),
    ("full_hist", "_full", {"ITAC_WINDOW_MIN": "1981", "ITAC_WINDOW_MAX": "2022"}),
    ("pending_N", "_pendN", {"ITAC_PENDING_AS_N": "1"}),
    ("thresh_50", "_t50", {"ITAC_CENTER_MIN": "50"}),
    ("thresh_250", "_t250", {"ITAC_CENTER_MIN": "250"}),
]

results = {}
rows = []
for tag, suffix, env in VARIANTS:
    print(f"\n=== {tag} ===")
    df = build_variant(suffix, env)
    if tag == "main":
        mfg = df[df["sector_group"] == "31-33"]
    print(f"  n={len(df):,}, centers={df.CENTER.nunique()}")
    rq2 = rq2_clogit(df)
    rq3 = rq3_bundling(df)
    results[tag] = {"n": len(df), "centers": int(df.CENTER.nunique()),
                    "rq2": rq2, "rq3": rq3}
    rows.append([tag, len(df), df.CENTER.nunique(),
                 rq2["log_cost"]["OR"], rq2["log_payback"]["OR"],
                 rq2["rec_order"]["OR"],
                 rq3["lift"], rq3["peer_t"]])
    print(f"  RQ2 cost OR={rq2['log_cost']['OR']}, payback OR={rq2['log_payback']['OR']}")
    print(f"  RQ3 lift={rq3['lift']}, peer t={rq3['peer_t']}")

# Manufacturing-only from the main sample
print("\n=== mfg_only ===")
print(f"  n={len(mfg):,}, centers={mfg.CENTER.nunique()}")
rq2 = rq2_clogit(mfg)
rq3 = rq3_bundling(mfg)
results["mfg_only"] = {"n": len(mfg), "centers": int(mfg.CENTER.nunique()),
                       "rq2": rq2, "rq3": rq3}
rows.append(["mfg_only", len(mfg), mfg.CENTER.nunique(),
             rq2["log_cost"]["OR"], rq2["log_payback"]["OR"],
             rq2["rec_order"]["OR"], rq3["lift"], rq3["peer_t"]])
print(f"  RQ2 cost OR={rq2['log_cost']['OR']}, payback OR={rq2['log_payback']['OR']}")
print(f"  RQ3 lift={rq3['lift']}, peer t={rq3['peer_t']}")

# LPM form check on the main sample (RQ3)
print("\n=== LPM form check (main) ===")
df_main = pd.read_csv("processed_data/analysis_recommendation_level.csv")
rq3_lpm = rq3_bundling(df_main, lpm=True)
results["main_lpm"] = {"rq3": rq3_lpm}
print(f"  RQ3 LPM peer coef={rq3_lpm['peer_coef']}, t={rq3_lpm['peer_t']}")

tab = pd.DataFrame(rows, columns=[
    "variant", "n", "centers", "rq2_cost_OR", "rq2_payback_OR",
    "rq2_order_OR", "rq3_lift", "rq3_peer_t"])
tab.to_csv("outputs/tables/paper2_rq_sensitivity.csv", index=False)
with open("outputs/models/paper2_sensitivity.json", "w") as f:
    json.dump(results, f, indent=2)

# ── Figure 7: sensitivity panel ───────────────────────────────────────
fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(10, 4.5))
labels = tab.variant.tolist()
ypos = np.arange(len(labels))[::-1]

ax1.scatter(tab.rq2_cost_OR, ypos, color="#2c5f8a", label="log(cost)", zorder=3)
ax1.scatter(tab.rq2_payback_OR, ypos, color="#8a2c2c", marker="s",
            label="log(payback)", zorder=3)
ax1.axvline(1.0, color="gray", ls="--", alpha=0.5)
ax1.set_yticks(ypos)
ax1.set_yticklabels(labels)
ax1.set_xlabel("Within-report odds ratio")
ax1.set_title("(a) RQ2 conditional-logit economics")
ax1.legend(frameon=False)

ax2.barh(ypos, tab.rq3_lift, color="#2c5f8a", height=0.55)
for y0, (lift, t) in zip(ypos, zip(tab.rq3_lift, tab.rq3_peer_t)):
    ax2.text(lift + 0.005, y0, f"t={t:.0f}", va="center", fontsize=8)
ax2.set_yticks(ypos)
ax2.set_yticklabels(labels)
ax2.set_xlabel("Peer-implementation lift (percentage points)")
ax2.set_title("(b) RQ3 same-section bundling lift")

plt.tight_layout()
fig.savefig("outputs/figures/paper2_fig7_sensitivity.png", dpi=300)
fig.savefig("outputs/figures/paper2_fig7_sensitivity.pdf")
plt.close()
print("\nFigure 7 saved.")

print("\n" + "=" * 60)
print("PHASE E2 SUMMARY")
print("=" * 60)
print(tab.to_string(index=False))
