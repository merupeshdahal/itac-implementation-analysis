"""
15_paper2_identification.py -- Paper 2 phase C2: identification pressure (RQ4).

Tests whether same-section co-adoption reflects complementarity (shared fixed
costs) or common shocks. Complementarity predicts stronger co-adoption where
joint fixed costs bind: smaller firms, higher-cost pairs. Common shocks
predict uniform co-adoption.

1. Pair-level LPM with assessment fixed effects (demeaned), same_section as
   the co-adoption measure.
2. Heterogeneity splits: firm size (employees median), joint cost (median).
3. Permutation null for the section-level co-adoption lift matrix
   (implementation labels shuffled within assessment).
4. Placebo contrast: same-section vs related cross-section vs unrelated
   cross-section pairs.

Inputs:
  processed_data/paper2_pairs.csv
  processed_data/analysis_recommendation_level.csv

Outputs:
  outputs/tables/paper2_rq4_heterogeneity.csv
  outputs/tables/paper2_rq4_permutation.csv
  outputs/tables/paper2_rq4_placebo.csv
  outputs/figures/paper2_fig5_heterogeneity.png|pdf
  outputs/figures/paper2_fig3_coadoption_heatmap.png|pdf
  outputs/models/paper2_rq4_heterogeneity.json
"""
import json
import numpy as np
import pandas as pd
import statsmodels.api as sm
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

rng = np.random.default_rng(20260725)

pairs = pd.read_csv("processed_data/paper2_pairs.csv")
df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
print(f"Pairs: {len(pairs):,}, Recommendations: {len(df):,}")

# ======================================================================
# 1. Pair-level LPM with assessment fixed effects
# ======================================================================
print("\n" + "=" * 60)
print("Pair-level LPM with assessment FE")
print("=" * 60)

pairs["log_joint_cost"] = np.log1p(pairs.joint_cost)

def fe_lpm(data, rhs_cols, dv="both_implemented"):
    """LPM with assessment fixed effects via within-assessment demeaning."""
    d = data.dropna(subset=rhs_cols + [dv]).copy()
    # Drop assessments contributing a single pair (no within variation)
    counts = d.groupby("assessment_id")[dv].transform("size")
    d = d[counts > 1]
    for c in rhs_cols + [dv]:
        d[f"{c}_dm"] = d[c] - d.groupby("assessment_id")[c].transform("mean")
    X = d[[f"{c}_dm" for c in rhs_cols]]
    y = d[f"{dv}_dm"]
    res = sm.OLS(y, X).fit(cov_type="cluster",
                           cov_kwds={"groups": d["assessment_id"]})
    return res, d

base_res, base_d = fe_lpm(pairs, ["same_section"])
print(f"same_section (FE-LPM): coef={base_res.params.iloc[0]:.4f}, "
      f"t={base_res.tvalues.iloc[0]:.1f}, n={int(base_res.nobs):,}")

# ======================================================================
# 2. Heterogeneity splits
# ======================================================================
print("\n" + "=" * 60)
print("RQ4 heterogeneity splits")
print("=" * 60)

emp_median = pairs.employees.median()
cost_median = pairs.joint_cost.median()

splits = {
    "small_firm": pairs[pairs.employees <= emp_median],
    "large_firm": pairs[pairs.employees > emp_median],
    "high_joint_cost": pairs[pairs.joint_cost > cost_median],
    "low_joint_cost": pairs[pairs.joint_cost <= cost_median],
}

het_rows = []
het_json = {"splits": {}, "medians": {"employees": float(emp_median),
                                       "joint_cost": float(cost_median)}}
for name, sub in splits.items():
    res, d = fe_lpm(sub, ["same_section"])
    coef = float(res.params.iloc[0])
    se = float(res.bse.iloc[0])
    t = float(res.tvalues.iloc[0])
    n = int(res.nobs)
    het_rows.append([name, round(coef, 4), round(se, 4), round(t, 2), n])
    het_json["splits"][name] = {"coef": round(coef, 4), "se": round(se, 4),
                                 "t": round(t, 2), "n": n}
    print(f"{name:18s}: same_section coef={coef:.4f} (SE {se:.4f}, t={t:.1f}, n={n:,})")

# Interaction tests (difference in coefficients, z-test)
def coef_diff_z(a, b):
    ca, cb = het_json["splits"][a], het_json["splits"][b]
    diff = ca["coef"] - cb["coef"]
    se = np.sqrt(ca["se"] ** 2 + cb["se"] ** 2)
    return diff, diff / se

d_size, z_size = coef_diff_z("small_firm", "large_firm")
d_cost, z_cost = coef_diff_z("high_joint_cost", "low_joint_cost")
print(f"\nSmall - large firm difference: {d_size:.4f} (z = {z_size:.2f})")
print(f"High - low joint cost difference: {d_cost:.4f} (z = {z_cost:.2f})")

het_json["contrasts"] = {
    "small_minus_large": {"diff": round(d_size, 4), "z": round(z_size, 2)},
    "highcost_minus_lowcost": {"diff": round(d_cost, 4), "z": round(z_cost, 2)},
}

het_tab = pd.DataFrame(het_rows,
                       columns=["split", "same_section_coef", "se", "t", "n_pairs"])
het_tab.to_csv("outputs/tables/paper2_rq4_heterogeneity.csv", index=False)
with open("outputs/models/paper2_rq4_heterogeneity.json", "w") as f:
    json.dump(het_json, f, indent=2)

# ======================================================================
# 3. Permutation null for the co-adoption lift matrix
# ======================================================================
print("\n" + "=" * 60)
print("Permutation test: section-level co-adoption lift")
print("=" * 60)

# Observed same-section lift on pairs: P(both | same) / P(a)P(b)-style lift is
# already in the cooccurrence file; here we test the FE-LPM coefficient
# against a within-assessment shuffle of implementation labels.

n_perm = 500
work = df[["assessment_id", "SUPERID", "implemented", "arc_section"]].copy()

def pair_stat(recs):
    """FE-LPM same_section coefficient from a recommendation-level frame."""
    p = []
    for aid, grp in recs.groupby("assessment_id"):
        if len(grp) < 2 or len(grp) > 30:
            continue
        vals = grp[["implemented", "arc_section"]].to_numpy()
        n = len(vals)
        for i in range(n):
            for j in range(i + 1, n):
                p.append((aid,
                          int(vals[i][0] and vals[j][0]),
                          int(vals[i][1] == vals[j][1])))
    pp = pd.DataFrame(p, columns=["assessment_id", "both", "same"])
    counts = pp.groupby("assessment_id")["both"].transform("size")
    pp = pp[counts > 1]
    for c in ["both", "same"]:
        pp[f"{c}_dm"] = pp[c] - pp.groupby("assessment_id")[c].transform("mean")
    denom = (pp.same_dm ** 2).sum()
    if denom == 0:
        return 0.0
    return float((pp.same_dm * pp.both_dm).sum() / denom)

obs_stat = pair_stat(work)
print(f"Observed FE same-section coefficient: {obs_stat:.4f}")

perm_stats = []
shuffled = work.copy()
for i in range(n_perm):
    shuffled["implemented"] = work.groupby("assessment_id")["implemented"] \
        .transform(lambda s: s.sample(frac=1, random_state=int(rng.integers(1e9))).to_numpy())
    perm_stats.append(pair_stat(shuffled))
    if (i + 1) % 100 == 0:
        print(f"  permutation {i+1}/{n_perm}")

perm_stats = np.array(perm_stats)
p_perm = float((perm_stats >= obs_stat).mean())
print(f"Permutation null: mean={perm_stats.mean():.4f}, "
      f"sd={perm_stats.std():.4f}, max={perm_stats.max():.4f}")
print(f"Permutation p-value: {p_perm:.4f} "
      f"({(perm_stats >= obs_stat).sum()} of {n_perm} >= observed)")

perm_tab = pd.DataFrame({
    "metric": ["observed_coef", "perm_mean", "perm_sd", "perm_max",
               "perm_p", "n_permutations"],
    "value": [round(obs_stat, 4), round(float(perm_stats.mean()), 4),
              round(float(perm_stats.std()), 4),
              round(float(perm_stats.max()), 4), p_perm, n_perm],
})
perm_tab.to_csv("outputs/tables/paper2_rq4_permutation.csv", index=False)

# ======================================================================
# 4. Placebo contrast: related vs unrelated cross-section pairs
# ======================================================================
print("\n" + "=" * 60)
print("Placebo: same-section vs related vs unrelated cross-section")
print("=" * 60)

# System families built from the ARC section taxonomy. Same-family
# cross-section pairs share contractors and downtime windows (partial
# complementarity); cross-family pairs are the placebo where fixed-cost
# sharing is implausible.
ENERGY_SYSTEMS = {"Thermal Systems", "Motor Systems", "Combustion Systems",
                  "Electrical Power", "Alternative Energy Usage",
                  "Building and Grounds"}
WASTE_SYSTEMS = {"Waste Disposal", "Recycling",
                 "Post Generation Treatment / Minimization", "Water Use",
                 "Raw Materials"}
PRODUCTION_SYSTEMS = {"Manufacturing Enhancements", "Operations",
                      "Equipment", "Industrial Design", "Maintenance",
                      "Reduction of Downtime", "Labor Optimization",
                      "Space Utilization", "Inventory"}
ADMIN_SYSTEMS = {"Management Practices", "Purchasing", "Ancillary Costs",
                 "Other Administrative Savings"}

def family(section):
    if section in ENERGY_SYSTEMS:
        return "energy"
    if section in WASTE_SYSTEMS:
        return "waste"
    if section in PRODUCTION_SYSTEMS:
        return "production"
    if section in ADMIN_SYSTEMS:
        return "admin"
    return "other"

pairs["family_a"] = pairs.section_a.map(family)
pairs["family_b"] = pairs.section_b.map(family)
pairs["same_family"] = (pairs.family_a == pairs.family_b).astype(int)
pairs["pair_class"] = np.where(
    pairs.same_section == 1, "same_section",
    np.where(pairs.same_family == 1, "related_crosssection",
             "unrelated_crosssection"))

print(pairs.pair_class.value_counts().to_string())

# FE-LPM with the three-way classification (unrelated as base)
pairs["is_same_section"] = (pairs.pair_class == "same_section").astype(int)
pairs["is_related"] = (pairs.pair_class == "related_crosssection").astype(int)

placebo_res, placebo_d = fe_lpm(pairs, ["is_same_section", "is_related"])
print("\nFE-LPM (base = unrelated cross-section pairs):")
print(f"  same_section: coef={placebo_res.params.iloc[0]:.4f}, "
      f"t={placebo_res.tvalues.iloc[0]:.1f}")
print(f"  related cross-section: coef={placebo_res.params.iloc[1]:.4f}, "
      f"t={placebo_res.tvalues.iloc[1]:.1f}")

placebo_tab = pd.DataFrame({
    "term": ["same_section", "related_crosssection"],
    "coef": placebo_res.params.round(4).to_numpy(),
    "se": placebo_res.bse.round(4).to_numpy(),
    "t": placebo_res.tvalues.round(2).to_numpy(),
    "n_pairs": int(placebo_res.nobs),
})
placebo_tab.to_csv("outputs/tables/paper2_rq4_placebo.csv", index=False)

# ======================================================================
# Figure 3: co-adoption heatmap (section level, observed lift)
# ======================================================================
co = pd.read_csv("processed_data/paper2_arc_cooccurrence.csv")
top_sections = (df.arc_section.value_counts().head(10).index.tolist())
mat = pd.DataFrame(np.nan, index=top_sections, columns=top_sections)
for _, row in co.iterrows():
    if row.section_a in top_sections and row.section_b in top_sections:
        mat.loc[row.section_a, row.section_b] = row.lift
        mat.loc[row.section_b, row.section_a] = row.lift

fig, ax = plt.subplots(figsize=(9, 7.5))
im = ax.imshow(mat.to_numpy(dtype=float), cmap="RdBu_r", vmin=0.5, vmax=1.5)
short = [s if len(s) < 22 else s[:20] + ".." for s in top_sections]
ax.set_xticks(range(len(top_sections)))
ax.set_xticklabels(short, rotation=45, ha="right", fontsize=8)
ax.set_yticks(range(len(top_sections)))
ax.set_yticklabels(short, fontsize=8)
for i in range(len(top_sections)):
    for j in range(len(top_sections)):
        v = mat.iloc[i, j]
        if not np.isnan(v):
            ax.text(j, i, f"{v:.2f}", ha="center", va="center", fontsize=7,
                    color="white" if abs(v - 1) > 0.3 else "black")
plt.colorbar(im, label="Co-adoption lift")
ax.set_title("Section-level co-adoption lift (top 10 sections by volume)")
plt.tight_layout()
fig.savefig("outputs/figures/paper2_fig3_coadoption_heatmap.png", dpi=300)
fig.savefig("outputs/figures/paper2_fig3_coadoption_heatmap.pdf")
plt.close()
print("\nFigure 3 saved.")

# ======================================================================
# Figure 5: heterogeneity panel
# ======================================================================
fig, ax = plt.subplots(figsize=(7, 4.5))
names = ["Small firms", "Large firms", "High joint cost", "Low joint cost"]
keys = ["small_firm", "large_firm", "high_joint_cost", "low_joint_cost"]
coefs = [het_json["splits"][k]["coef"] for k in keys]
errs = [1.96 * het_json["splits"][k]["se"] for k in keys]
colors = ["#2c5f8a", "#9fb8cc", "#8a2c2c", "#cc9f9f"]
y = np.arange(len(names))[::-1]
ax.barh(y, coefs, xerr=errs, color=colors, capsize=3, height=0.55)
ax.axvline(x=base_res.params.iloc[0], color="gray", ls="--", alpha=0.6,
           label=f"Pooled ({base_res.params.iloc[0]:.3f})")
ax.set_yticks(y)
ax.set_yticklabels(names)
ax.set_xlabel("Same-section coefficient (FE-LPM, both implemented)")
ax.set_title("Co-adoption strength where fixed costs bind")
ax.legend(frameon=False)
plt.tight_layout()
fig.savefig("outputs/figures/paper2_fig5_heterogeneity.png", dpi=300)
fig.savefig("outputs/figures/paper2_fig5_heterogeneity.pdf")
plt.close()
print("Figure 5 saved.")

# ── Summary ───────────────────────────────────────────────────────────
print("\n" + "=" * 60)
print("PHASE C2 SUMMARY")
print("=" * 60)
print(f"Pooled FE same-section coef: {base_res.params.iloc[0]:.4f} "
      f"(t={base_res.tvalues.iloc[0]:.1f})")
print(f"Small vs large firm: {d_size:+.4f} (z={z_size:.2f})")
print(f"High vs low joint cost: {d_cost:+.4f} (z={z_cost:.2f})")
print(f"Permutation p: {p_perm:.4f}")
print(f"Placebo: same-section {placebo_res.params.iloc[0]:.4f} vs "
      f"related {placebo_res.params.iloc[1]:.4f} (base unrelated)")
