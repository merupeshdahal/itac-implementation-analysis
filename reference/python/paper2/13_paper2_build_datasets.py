"""
13_paper2_build_datasets.py -- Paper 2 phase A2: choice-set and pair datasets.

Inputs : processed_data/analysis_recommendation_level.csv (Paper 1 main sample)
Outputs: processed_data/paper2_pairs.csv          (within-assessment pairs)
         processed_data/paper2_arc_cooccurrence.csv (section-level co-adoption)
         outputs/tables/paper2_menu_size.csv       (RQ1 table)

The recommendation-level choice-set file IS the Paper 1 analysis file
(grouped by assessment_id); no duplicate is written.
"""
import itertools
import numpy as np
import pandas as pd

df = pd.read_csv("processed_data/analysis_recommendation_level.csv")

# ---------------- RQ1: menu-size table ----------------
g = df.groupby("assessment_id").agg(n=("implemented", "size"),
                                    k=("implemented", "sum"))
g["rate"] = g.k / g.n
bins = [(1, 3), (4, 6), (7, 9), (10, 12), (13, 20), (21, 60)]
rows = []
for lo, hi in bins:
    s = g[(g.n >= lo) & (g.n <= hi)]
    rows.append([f"{lo}-{hi}", len(s), s.n.mean(), s.rate.mean(), s.k.mean()])
pd.DataFrame(rows, columns=["menu_size", "assessments", "mean_recs",
                            "per_rec_impl_rate", "mean_implemented"]) \
  .round(3).to_csv("outputs/tables/paper2_menu_size.csv", index=False)

# ---------------- pair-level dataset ----------------
keep = ["SUPERID", "implemented", "arc_section", "arc_group",
        "recommended_cost_real", "total_annual_savings_real", "payback_years",
        "rec_order"]
pairs = []
for aid, grp in df.groupby("assessment_id"):
    if len(grp) < 2 or len(grp) > 30:
        continue
    r = grp[keep].to_records(index=False)
    center = grp["CENTER"].iloc[0]
    year = grp["assessment_year"].iloc[0]
    emp = grp["employees"].iloc[0]
    for a, b in itertools.combinations(range(len(r)), 2):
        ra, rb = r[a], r[b]
        pairs.append((
            aid, center, year, emp,
            ra.SUPERID, rb.SUPERID,
            int(ra.implemented), int(rb.implemented),
            int(ra.implemented and rb.implemented),
            int(ra.arc_section == rb.arc_section),
            int(ra.arc_group == rb.arc_group),
            ra.arc_section, rb.arc_section,
            float(ra.recommended_cost_real + rb.recommended_cost_real),
            float(ra.total_annual_savings_real + rb.total_annual_savings_real),
            abs(int(ra.rec_order or 0) - int(rb.rec_order or 0)),
        ))
pair_df = pd.DataFrame(pairs, columns=[
    "assessment_id", "center", "year", "employees",
    "superid_a", "superid_b", "impl_a", "impl_b", "both_implemented",
    "same_section", "same_group", "section_a", "section_b",
    "joint_cost", "joint_savings", "order_distance"])
pair_df.to_csv("processed_data/paper2_pairs.csv", index=False)

# ---------------- section-level co-adoption lift ----------------
# lift = P(both implemented | co-occur) / [P(impl_a|co-occur) * P(impl_b|co-occur)]
recs = []
for (sa, sb), s in pair_df.assign(
        key=lambda d: d.apply(lambda r: tuple(sorted((r.section_a, r.section_b))), axis=1)
    ).groupby("key"):
    if len(s) < 200:
        continue
    p_both = s.both_implemented.mean()
    p_a, p_b = s.impl_a.mean(), s.impl_b.mean()
    lift = p_both / (p_a * p_b) if p_a * p_b > 0 else np.nan
    recs.append([sa, sb, len(s), p_a, p_b, p_both, lift,
                 int(sa == sb)])
cooc = pd.DataFrame(recs, columns=["section_a", "section_b", "pairs",
                                   "p_impl_a", "p_impl_b", "p_both",
                                   "lift", "same_section"]).round(4)
cooc.sort_values("lift", ascending=False).to_csv(
    "processed_data/paper2_arc_cooccurrence.csv", index=False)

same = cooc[cooc.same_section == 1]["lift"]
cross = cooc[cooc.same_section == 0]["lift"]
print("PAPER 2 PHASE A2 COMPLETE")
print(f"  pairs: {len(pair_df):,} from {pair_df.assessment_id.nunique():,} assessments")
print(f"  section pair cells (>=200 pairs): {len(cooc)}")
print(f"  mean lift same-section: {same.mean():.3f} (n={len(same)})")
print(f"  mean lift cross-section: {cross.mean():.3f} (n={len(cross)})")
print(f"  menu-size table -> outputs/tables/paper2_menu_size.csv")
