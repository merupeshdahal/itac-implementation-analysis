"""
07_models.py -- Phase C/D: multilevel logistic models and variance decomposition.

Model ladder (plan section 8):
  M0   null: center random intercept only
  M1A  + log payback (payback specification)
  M1B  + log cost + log savings (cost-savings specification, carried forward)
  M2   + recommendation type (ARC type, rebate, order, resource)
  M3   + facility controls (size, energy cost, sector, missing flags)
  M4   + time and region controls
  M5   full three-level: M4 + assessment random intercept
  M5PB payback variant of M5 (for the payback marginal-effects curve)
  M7A/M7B  H4 split: attractive (payback <= 1y) vs marginal (> 1y), M4 spec

Estimator: variational Bayes mixed logit (statsmodels BinomialBayesMixedGLM).
Continuous predictors are z-scored, so fixed effects are per-SD log-odds and
directly comparable (RQ3). The R pipeline (lme4::glmer, Laplace) is the
canonical estimator; this is the executable reference.

Each fitted model is cached to outputs/models/<name>.json; delete to refit.
Usage: python scripts/07_models.py [stage1|stage2|all]
"""
import json
import os
import sys

import numpy as np
import pandas as pd
from scipy import sparse
from statsmodels.genmod.bayes_mixed_glm import BinomialBayesMixedGLM

RESULTS_DIR = "outputs/models"
os.makedirs(RESULTS_DIR, exist_ok=True)

LOGIT_RESID_VAR = np.pi ** 2 / 3.0


def zscore(s):
    sd = s.std()
    return (s - s.mean()) / sd if sd > 0 else s * 0.0


def build_design(df):
    """Return dict of named fixed-effect blocks (DataFrames), z-scored."""
    blocks = {}
    blocks["econ_pb"] = pd.DataFrame({
        "log_payback": zscore(df["log_payback"]),
        "payback_missing": df["payback_missing"],
    })
    blocks["econ_cs"] = pd.DataFrame({
        "log_cost": zscore(df["log_cost"]),
        "log_savings": zscore(df["log_savings"]),
        "rec_cost_missing": df["rec_cost_missing"],
    })
    rec = pd.DataFrame({
        "rebate_flag": df["rebate_flag"],
        "rec_order": zscore(df["rec_order"].clip(upper=25).fillna(df["rec_order"].median())),
    })
    rec = pd.concat([rec,
                     pd.get_dummies(df["arc_type"], prefix="arc", drop_first=True, dtype=float)],
                    axis=1)
    res = df["primary_resource"].where(
        df["primary_resource"].isin(df["primary_resource"].value_counts().head(5).index), "OTHER")
    rec = pd.concat([rec, pd.get_dummies(res, prefix="res", drop_first=True, dtype=float)], axis=1)
    blocks["rectype"] = rec

    fac = pd.DataFrame({
        "log_sales": zscore(df["log_sales"]),
        "log_employees": zscore(df["log_employees"]),
        "log_plant_area": zscore(df["log_plant_area"]),
        "log_energy_cost": zscore(df["log_energy_cost"]),
        "recc_count": zscore(df["recc_count"]),
        "sales_missing": df["sales_missing"],
        "employees_missing": df["employees_missing"],
        "plant_area_missing": df["plant_area_missing"],
    })
    sec = df["sector_group"].fillna("Missing").where(
        df["sector_group"].fillna("Missing").isin(["31-33"]), "Other")
    fac = pd.concat([fac, pd.get_dummies(sec, prefix="sector", drop_first=True, dtype=float)], axis=1)
    blocks["facility"] = fac

    time_geo = pd.concat([
        pd.get_dummies(df["assessment_year"].astype(int), prefix="fy", drop_first=True, dtype=float),
        pd.get_dummies(df["region"], prefix="reg", drop_first=True, dtype=float),
    ], axis=1)
    blocks["timegeo"] = time_geo
    return blocks


def vc_matrix(labels):
    cats = pd.Categorical(labels)
    mat = sparse.csr_matrix(
        (np.ones(len(cats)), (np.arange(len(cats)), cats.codes)),
        shape=(len(cats), len(cats.categories)))
    return mat, list(cats.categories)


def fit_model(name, y, X, vc_parts, force=False):
    """vc_parts: list of (component_name, labels). Caches to JSON."""
    path = os.path.join(RESULTS_DIR, f"{name}.json")
    if os.path.exists(path) and not force:
        with open(path) as f:
            return json.load(f)

    mats, idents, vc_names, groups = [], [], [], {}
    for k, (comp, labels) in enumerate(vc_parts):
        m, cats = vc_matrix(labels)
        mats.append(m)
        idents.append(np.full(m.shape[1], k))
        vc_names += [f"{comp}:{c}" for c in cats]
        groups[comp] = cats
    exog_vc = sparse.hstack(mats).tocsr()
    ident = np.concatenate(idents)

    exog = np.column_stack([np.ones(len(y)), X.to_numpy(dtype=float)])
    xnames = ["Intercept"] + list(X.columns)

    model = BinomialBayesMixedGLM(np.asarray(y, dtype=float), exog, exog_vc, ident,
                                  vcp_p=2.0, fe_p=2.0,
                                  fep_names=xnames, vc_names=vc_names)
    # BFGS is fine at low dimension but scales badly past ~1k random effects;
    # L-BFGS-B handles the three-level fits (thousands of assessment REs).
    method = "L-BFGS-B" if exog_vc.shape[1] > 1000 else "BFGS"
    fit = model.fit_vb(verbose=False, fit_method=method,
                       minim_opts={"maxiter": 3000})

    k_fe = len(xnames)
    n_comp = len(vc_parts)
    fe_mean = fit.fe_mean.tolist()
    fe_sd = fit.fe_sd.tolist()
    vcp_mean = fit.vcp_mean.tolist()          # posterior mean of log-sd per component
    vc_mean = fit.vc_mean.tolist()            # random-effect posterior means
    vc_sd = fit.vc_sd.tolist()

    out = {
        "name": name, "n": int(len(y)),
        "fe": dict(zip(xnames, zip(fe_mean, fe_sd))),
        "vc_sd_components": {vc_parts[k][0]: float(np.exp(vcp_mean[k])) for k in range(n_comp)},
        "groups": groups,
        "re": {},
    }
    # random effects per component
    start = 0
    for k, (comp, _) in enumerate(vc_parts):
        cats = groups[comp]
        out["re"][comp] = {
            "labels": cats,
            "mean": vc_mean[start:start + len(cats)],
            "sd": vc_sd[start:start + len(cats)],
        }
        start += len(cats)
    with open(path, "w") as f:
        json.dump(out, f)
    return out


def decomposition(res):
    s2c = res["vc_sd_components"].get("center", 0.0) ** 2
    s2a = res["vc_sd_components"].get("assessment", 0.0) ** 2
    total = s2c + s2a + LOGIT_RESID_VAR
    icc_c = s2c / total
    mor = float(np.exp(np.sqrt(2 * s2c) * 0.6745))
    return {"var_center": s2c, "var_assessment": s2a,
            "icc_center": icc_c, "mor_center": mor}


def main():
    stage = sys.argv[1] if len(sys.argv) > 1 else "all"
    df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
    y = df["implemented"].to_numpy()
    b = build_design(df)
    center = df["CENTER"]
    assessment = df["assessment_id"]

    specs = {
        "M0":  pd.DataFrame(index=df.index),
        "M1A": b["econ_pb"],
        "M1B": b["econ_cs"],
        "M2":  pd.concat([b["econ_cs"], b["rectype"]], axis=1),
        "M3":  pd.concat([b["econ_cs"], b["rectype"], b["facility"]], axis=1),
        "M4":  pd.concat([b["econ_cs"], b["rectype"], b["facility"], b["timegeo"]], axis=1),
    }

    results = {}
    if stage in ("stage1", "all"):
        for name, X in specs.items():
            res = fit_model(name, y, X, [("center", center)])
            results[name] = res
            d = decomposition(res)
            print(f"{name}: sd_center={res['vc_sd_components']['center']:.3f} "
                  f"ICC={d['icc_center']:.3f} MOR={d['mor_center']:.3f}")

    if stage in ("stage2", "all"):
        X4 = specs["M4"]
        res5 = fit_model("M5", y, X4, [("center", center), ("assessment", assessment)])
        d5 = decomposition(res5)
        print(f"M5: sd_center={res5['vc_sd_components']['center']:.3f} "
              f"sd_assessment={res5['vc_sd_components']['assessment']:.3f} "
              f"ICC_center={d5['icc_center']:.3f} MOR={d5['mor_center']:.3f}")

        X5pb = pd.concat([b["econ_pb"], b["rectype"], b["facility"], b["timegeo"]], axis=1)
        res5pb = fit_model("M5PB", y, X5pb, [("center", center), ("assessment", assessment)])
        print(f"M5PB: sd_center={res5pb['vc_sd_components']['center']:.3f}")

        # H4 split: attractive (payback <= 1 year) vs marginal (> 1 year), M4 spec
        for tag, mask in (("M7_attractive", df["payback_years"] <= 1.0),
                          ("M7_marginal", df["payback_years"] > 1.0)):
            sub = df[mask]
            bsub = build_design(sub)
            Xsub = pd.concat([bsub["econ_cs"], bsub["rectype"], bsub["facility"],
                              bsub["timegeo"]], axis=1)
            res = fit_model(tag, sub["implemented"].to_numpy(), Xsub,
                            [("center", sub["CENTER"])])
            print(f"{tag}: n={len(sub):,} impl={sub['implemented'].mean():.3f} "
                  f"sd_center={res['vc_sd_components']['center']:.3f}")

    print("done")


if __name__ == "__main__":
    main()
