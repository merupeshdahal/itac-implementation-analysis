"""
19_quadrature_validation.py -- independent check on the variance components.

The paper's headline quantity is a variance component (between-center
variance, and the median odds ratio derived from it). Those estimates came
from a variational Bayes approximation, and variational methods are known to
be least reliable precisely for variance components. This script re-estimates
the same quantity by adaptive Gauss-Hermite quadrature on the exact marginal
likelihood, which is what lme4 approximates with Laplace, so the two should
agree closely.

Two checks:
  A. Null model (center random intercept only): full maximum likelihood over
     the intercept and the center standard deviation. Compared with M0.
  B. Full model: fixed effects held at the M5 estimates, center standard
     deviation re-profiled by quadrature. Compared with M5.

Quadrature is exact up to node count, so agreement here means the reported
variance components are not an artifact of the approximation.

Run: python scripts/19_quadrature_validation.py
"""
import json

import numpy as np
import pandas as pd
from numpy.polynomial.hermite_e import hermegauss
from scipy.optimize import minimize_scalar, minimize

NODES = 80


def gh_nodes(sigma):
    """Nodes and weights for E_u[f(u)], u ~ N(0, sigma^2)."""
    x, w = hermegauss(NODES)
    return sigma * x, w / np.sqrt(2 * np.pi)


def loglik_null(params, s, n):
    b0, log_sd = params
    sd = np.exp(log_sd)
    u, w = gh_nodes(sd)
    eta = b0 + u[None, :]                       # centers x nodes
    lp = -np.logaddexp(0.0, -eta)               # log p
    lq = -np.logaddexp(0.0, eta)                # log(1-p)
    ll_k = s[:, None] * lp + (n - s)[:, None] * lq
    m = ll_k.max(axis=1, keepdims=True)
    inner = np.exp(ll_k - m) @ w
    return -np.sum(m.ravel() + np.log(inner))


def loglik_full_sigma(log_sd, eta_fixed, y, codes, K):
    """Profile the center SD with the fixed-effect part held constant."""
    sd = np.exp(log_sd)
    u, w = gh_nodes(sd)
    ll_k = np.zeros((K, NODES))
    for j in range(NODES):
        eta = eta_fixed + u[j]
        ll = np.where(y == 1, -np.logaddexp(0.0, -eta), -np.logaddexp(0.0, eta))
        ll_k[:, j] = np.bincount(codes, weights=ll, minlength=K)
    m = ll_k.max(axis=1, keepdims=True)
    inner = np.exp(ll_k - m) @ w
    return -np.sum(m.ravel() + np.log(inner))


def mor(sd):
    return float(np.exp(np.sqrt(2) * sd * 0.6745))


def main():
    df = pd.read_csv("processed_data/analysis_recommendation_level.csv")
    g = df.groupby("CENTER")["implemented"].agg(["sum", "size"])
    s, n = g["sum"].to_numpy(float), g["size"].to_numpy(float)

    # ---- A. null model -------------------------------------------------
    res = minimize(loglik_null, x0=[0.0, np.log(0.4)], args=(s, n), method="Nelder-Mead",
                   options={"xatol": 1e-8, "fatol": 1e-8, "maxiter": 2000})
    sd_q = float(np.exp(res.x[1]))
    m0 = json.load(open("outputs/models/M0.json"))
    sd_vb = m0["vc_sd_components"]["center"]

    print("A. Null model, center random intercept only")
    print(f"   quadrature MLE      sd = {sd_q:.4f}   var = {sd_q**2:.4f}   MOR = {mor(sd_q):.3f}")
    print(f"   variational (M0)    sd = {sd_vb:.4f}   var = {sd_vb**2:.4f}   MOR = {mor(sd_vb):.3f}")
    print(f"   difference in MOR   {abs(mor(sd_q) - mor(sd_vb)):.3f}")

    # ---- B. full model, sigma profiled at the M5 fixed effects ---------
    import importlib.util
    spec = importlib.util.spec_from_file_location("m07", "scripts/07_models.py")
    m07 = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m07)

    b = m07.build_design(df)
    X = pd.concat([b["econ_cs"], b["rectype"], b["facility"], b["timegeo"]], axis=1)
    m5 = json.load(open("outputs/models/M5.json"))
    fe = m5["fe"]
    eta = np.full(len(df), fe["Intercept"][0], dtype=float)
    used = 0
    for col in X.columns:
        if col in fe:
            eta += fe[col][0] * X[col].to_numpy(float)
            used += 1
    # assessment random effects enter as an extra term; hold them at their means
    re_a = m5["re"].get("assessment")
    if re_a:
        amap = dict(zip(re_a["labels"], re_a["mean"]))
        eta += df["assessment_id"].map(amap).fillna(0.0).to_numpy(float)

    codes, uniq = pd.factorize(df["CENTER"])
    y = df["implemented"].to_numpy(float)
    r = minimize_scalar(loglik_full_sigma, bounds=(np.log(0.05), np.log(3.0)),
                        args=(eta, y, codes, len(uniq)), method="bounded",
                        options={"xatol": 1e-8})
    sd_q5 = float(np.exp(r.x))
    sd_vb5 = m5["vc_sd_components"]["center"]

    print(f"\nB. Full model, {used} fixed effects held at the M5 estimates")
    print(f"   quadrature profile  sd = {sd_q5:.4f}   var = {sd_q5**2:.4f}   MOR = {mor(sd_q5):.3f}")
    print(f"   variational (M5)    sd = {sd_vb5:.4f}   var = {sd_vb5**2:.4f}   MOR = {mor(sd_vb5):.3f}")
    print(f"   difference in MOR   {abs(mor(sd_q5) - mor(sd_vb5)):.3f}")

    print("\nInterpretation: quadrature evaluates the exact marginal likelihood,")
    print("which is the target lme4 approximates. Close agreement means the")
    print("reported center variance is not an artifact of the variational fit.")


if __name__ == "__main__":
    main()
