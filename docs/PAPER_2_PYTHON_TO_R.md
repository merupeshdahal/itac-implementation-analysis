# Paper 2: Python against R

The port in progress, script by script, with what agreed and what did not.
Same purpose as `PYTHON_TO_R_RECONCILIATION.md` did for Paper 1: a claim that
two implementations agree should be checkable rather than asserted.

**Status: partial.** Scripts 01, 02, 03 and 05 are ported and checked. RQ4
identification, the sensitivity ladder, the figures and the validator are not
yet done.

## Tooling

The port plan named `fixest` for the fixed-effects linear models. CRAN is
unreachable from the build environment and `fixest` is not in the Debian r-cran
set, so the same estimates come from demeaning within assessment, fitting with
`lm()`, and taking clustered standard errors from `sandwich::vcovCL`. That is
what a fixed-effects LPM is, so it is a change of tooling and not of estimator;
the agreement below confirms it.

`survival::clogit` replaces statsmodels' `ConditionalLogit`. Both maximise the
same conditional likelihood.

## What agreed

| Quantity | Python | R | Note |
|---|---|---|---|
| pair file rows | 168,875 | 168,875 | every column identical to floating-point noise |
| within-variation sample | 34,951 recs, 4,458 reports | same | |
| conditional logit, log cost | -0.0844 | -0.0844 | |
| conditional logit, log savings | -0.0352 | -0.0352 | |
| conditional logit, log payback | -0.4037 | -0.4036 | convergence tolerance |
| conditional logit, rec order | -0.0389 | -0.0389 | |
| FE-LPM, all four coefficients | | identical to 4 dp | |
| RQ3 raw peer lift | 0.2497 to 0.5858 | same | |
| RQ5 portfolio spread | length 3.7-10.8, coherence 0.30-0.55, entropy 0.47-0.89 | same | |
| RQ5 covariate odds ratios | 0.89, 0.79, 0.96 | 0.89, 0.79, 0.96 | |

## What did not agree, and why

### RQ3: the peer effect was overstated

**The manuscript said OR 2.74, t = 22.4. The correct figure is OR 1.79,
z = 12.9.**

The model controls for the firm's own willingness to implement, so that
same-section co-adoption is not just "some firms say yes to everything". The
manuscript describes that control as "the firm's leave-one-out adoption rate".
The Python computed something else: it took the implementation rate over the
**whole report** and multiplied it by the number of recommendations **in the
with-peers subset**, then subtracted the recommendation's own outcome and
divided by that subset count less one. Mixing a rate from one denominator with
a count from another produces a variable that is neither, and it under-controls
for firm propensity, leaving correlation for the peer indicator to absorb.

Three candidates, all on the same 32,945 observations:

| Control | Peer OR | t or z |
|---|---|---|
| As the Python computes it | 2.736 | 22.4 |
| Leave-one-out within the with-peers subset | 1.815 | 12.5 |
| **Leave-one-out over the whole report** | **1.795** | **12.9** |

The third is what the manuscript describes and is what the R implementation
uses. It is also much closer to the value the frozen master plan pre-registered
for this test, t = 13.5, which the Python's 22.4 misses badly. That the
pre-registered expectation and the corrected computation agree, while the
implemented one does not, is the strongest evidence that the third is the
intended quantity.

**The finding survives.** The peer effect remains large and highly significant,
conditional on firm propensity, and the direction is unchanged. Only the
magnitude moves, from an odds ratio of 2.74 to 1.79.

### RQ5: recomputed against the current Paper 1, and it holds

Paper 2 borrows Paper 1's full three-level model for this test, so when Paper 1
moved from variational Bayes to `lme4` the baseline moved with it and the
absorbed share had to be recomputed rather than carried forward.

| | Python, against the VB baseline | R, against the current M5 |
|---|---|---|
| Center variance, baseline | 0.231 | 0.2334 |
| Center variance, with portfolio | 0.177 | 0.1804 |
| Variance absorbed | 23.4 percent | **22.7 percent** |
| Center SD | 0.481 to 0.421 | 0.483 to 0.425 |

The baseline refit here reproduces Paper 1's published M5 Center variance of
0.233, which is the check that the two papers are talking about the same model.
The conclusion is unchanged: roughly a quarter of the Center effect travels
through observable report construction.

## Still to reconcile

RQ4 identification including the seeded permutation test, the sensitivity
ladder, the pair-level model reported in Section 5.3, and the figures.
