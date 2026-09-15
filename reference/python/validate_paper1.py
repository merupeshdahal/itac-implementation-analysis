"""
validate_paper1.py -- one command that checks every headline number in Paper 1
against the committed artifacts.

This is the executable half of docs/PAPER_1_METHODS_AND_VALIDATION.md. Each
check names the claim as it appears in the manuscript, recomputes it from the
analysis dataset or reads it from the artifact that produced it, and reports
PASS or FAIL. Exit code is non-zero if anything fails.

Run:  python scripts/validate_paper1.py
"""
import json
import sys

import numpy as np
import pandas as pd

RESID = np.pi ** 2 / 3.0
results = []


def check(claim, got, want, tol=0.0):
    ok = (abs(got - want) <= tol) if isinstance(want, float) else (got == want)
    results.append((ok, claim, got, want))
    return ok


def mor(sd):
    return float(np.exp(np.sqrt(2) * sd * 0.6745))


def main():
    df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
    cs = pd.read_csv("processed_data/center_summary.csv")
    t8 = pd.read_csv("outputs/tables/table8_robustness.csv")
    M = {n: json.load(open(f"outputs/models/{n}.json"))
         for n in ["M0", "M5", "M7_attractive", "M7_marginal"]}
    sd = lambda m, k="center": M[m]["vc_sd_components"][k]
    fe = lambda m, k: M[m]["fe"][k][0]

    # ---- Section 3: sample -------------------------------------------------
    check("S3.2 sample size 43,479 recommendations", len(df), 43479)
    check("S3.2 5,748 assessments", df.assessment_id.nunique(), 5748)
    check("S3.2 37 centers", df.CENTER.nunique(), 37)
    check("S3.2 implementation rate 45.8%",
          round(df.implemented.mean() * 100, 1), 45.8)
    check("S3.3 median cost $3,843",
          round(df.recommended_cost_real.median()), 3843)
    check("S3.3 median savings $5,085",
          round(df.total_annual_savings_real.median()), 5085)

    tot = df.total_annual_savings_real.sum()
    imp = (df.total_annual_savings_real * df.implemented).sum()
    check("S3.3 recommended savings $1.11bn", round(tot / 1e9, 2), 1.11)
    check("Abstract dollar capture 37% / S5.4 37.2%",
          round(imp / tot * 100, 1), 37.2)

    # ---- Section 5.1: raw spread ------------------------------------------
    check("S5.1 lowest center rate 26.6%",
          round(cs.raw_impl_rate.min() * 100, 1), 26.6)
    check("S5.1 highest center rate 68.1%",
          round(cs.raw_impl_rate.max() * 100, 1), 68.1)
    pbar = df.implemented.mean()
    se = np.sqrt(cs.raw_impl_rate * (1 - cs.raw_impl_rate) / cs.recommendations)
    check("S5.1 25 of 37 centers outside 99.8% limits",
          int((np.abs(cs.raw_impl_rate - pbar) > 3.09 * se).sum()), 25)

    # ---- Section 5.2: variance decomposition ------------------------------
    check("S5.2 null-model center variance 0.151", round(sd("M0") ** 2, 3), 0.151)
    check("S5.2 full-model center variance 0.231", round(sd("M5") ** 2, 3), 0.231)
    check("S5.2 median odds ratio 1.58", round(mor(sd("M5")), 2), 1.58)
    s2c, s2a = sd("M5") ** 2, sd("M5", "assessment") ** 2
    check("S5.2 assessment ICC 0.279",
          round(s2a / (s2c + s2a + RESID), 3), 0.279)
    check("S5.2 center share of latent variance 4.7%",
          round(s2c / (s2c + s2a + RESID) * 100, 1), 4.7)

    # ---- Section 5.3: fixed effects ---------------------------------------
    check("S5.3 cost odds ratio 0.64", round(float(np.exp(fe("M5", "log_cost"))), 2), 0.64)
    check("S5.3 savings odds ratio 1.20", round(float(np.exp(fe("M5", "log_savings"))), 2), 1.20)
    check("S5.3 rebate odds ratio 1.35", round(float(np.exp(fe("M5", "rebate_flag"))), 2), 1.35)
    check("S5.3 report position odds ratio 0.90",
          round(float(np.exp(fe("M5", "rec_order"))), 2), 0.90)
    check("S5.3 center effect per SD 1.62", round(float(np.exp(sd("M5"))), 2), 1.62)
    check("S5.3 cost-to-savings asymmetry about 2.5 to 1",
          round(abs(fe("M5", "log_cost")) / fe("M5", "log_savings"), 1), 2.5)

    # ---- Section 5.4: dollar capture --------------------------------------
    check("S5.4 84% of centers capture below their count rate",
          round((cs.dollar_capture_rate < cs.raw_impl_rate).mean() * 100), 84)
    check("S5.4 capture range low 12%", round(cs.dollar_capture_rate.min() * 100), 12)
    check("S5.4 capture range high 77%", round(cs.dollar_capture_rate.max() * 100), 77)
    check("S5.4 median implemented saving $4,630",
          round(df.loc[df.implemented == 1, "total_annual_savings_real"].median()), 4630)
    check("S5.4 median declined saving $5,494",
          round(df.loc[df.implemented == 0, "total_annual_savings_real"].median()), 5494)

    # ---- Section 5.5: adjusted effects and the H4 split --------------------
    check("S5.5 center SD, attractive recommendations 0.43",
          round(sd("M7_attractive"), 2), 0.43)
    check("S5.5 center SD, marginal recommendations 0.44",
          round(sd("M7_marginal"), 2), 0.44)

    # ---- Section 5.6: sensitivity ladder ----------------------------------
    row = lambda v: t8.loc[t8.variant == v].iloc[0]
    check("S5.6 full history 147,503 records", int(row("full_1981_2022")["n"]), 147503)
    check("S5.6 full history 57 centers", int(row("full_1981_2022")["centers"]), 57)
    check("S5.6 full history MOR 1.40", round(float(row("full_1981_2022")["mor"]), 2), 1.40)
    check("S5.6 full history effects correlate 0.83",
          round(float(row("full_1981_2022")["re_corr_with_main"]), 2), 0.83)
    check("S5.6 manufacturing only MOR 1.48",
          round(float(row("manufacturing_only")["mor"]), 2), 1.48)
    check("S5.6 outliers excluded MOR 1.47",
          round(float(row("outliers_excluded")["mor"]), 2), 1.47)
    lo = min(float(row("threshold_50")["mor"]), float(row("threshold_250")["mor"]))
    hi = max(float(row("threshold_50")["mor"]), float(row("threshold_250")["mor"]))
    check("S5.6 thresholds move MOR within 1.43 to 1.47",
          (round(lo, 2) >= 1.43) and (round(hi, 2) <= 1.47), True)

    # ---- report ------------------------------------------------------------
    width = max(len(c) for _, c, _, _ in results)
    fails = 0
    for ok, claim, got, want in results:
        if not ok:
            fails += 1
        print(f"{'PASS' if ok else 'FAIL'}  {claim:<{width}}  got={got!r:<12} expected={want!r}")
    print(f"\n{len(results) - fails} of {len(results)} checks passed.")
    if fails:
        print("A failure means the manuscript and the artifacts disagree. "
              "Fix the manuscript or rerun the pipeline; never edit a number by hand.")
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
