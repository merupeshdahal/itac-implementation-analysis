# Paper 1: Python to R reconciliation

**Date:** 2026-08-10
**Old pipeline:** `archive/python/paper1/` (retired, still tracked)
**New pipeline:** `R/paper1/` (canonical)

Paper 1's analysis moved from Python to R. This document records what changed
in the numbers, and, for each change, whether the cause is the estimator or a
difference in the code.

Read the short version first: **the paper's conclusions do not move.** Every
fixed effect reproduces to two decimals. The median odds ratio moves from
1.582 to 1.585, which is 0.2 percent. Two claims change enough to need editing
in the manuscript, and both make the paper more conservative.

---

## 1. Why the move

The estimation that carries Paper 1's contribution could not be checked in the
language the rest of the project is written and reviewed in. Data cleaning was
already specified in R; everything downstream was Python. That split meant the
multilevel decomposition, which is the whole argument, was the least
verifiable part of the pipeline.

There was also a specific technical reason. `archive/python/paper1/07_models.py`
estimated with `statsmodels.genmod.bayes_mixed_glm.BinomialBayesMixedGLM`, a
variational Bayes mixed logit with a mean-field posterior. Mean-field
variational Bayes is known to understate posterior variance. Paper 1's central
quantities *are* variance components. Using an estimator with a known bias in
the direction of the paper's own result was a weakness, and
`19_quadrature_validation.py` existed only to keep checking it.

`lme4::glmer` with the Laplace approximation is what the manuscript already
described as the canonical estimator. It is now what actually runs.

---

## 2. The analytical dataset is identical

Before comparing models, the dataset itself had to reconcile. The R build
(`R/paper1/01` through `05`) was checked cell by cell against the committed
Python build across all 43,479 rows and 49 columns.

| Check | Result |
|---|---|
| Column names and order | identical |
| Row count and SUPERID set | identical |
| 47 of 49 columns | identical to within 1e-6 |
| `payback_years`, `log_payback` | differ in **2 rows of 43,479**, by 1e-4 |

The two differing cells are floating-point rounding ties at the fourth decimal
(`SU043604`: 0.9263 vs 0.9262; `WV053509`: 0.9313 vs 0.9312). The exact
quotients are 0.9262446 and 0.9312596, so R is on the correct side of the tie
in both. Neither row changes any reported statistic.

`center_summary.csv` and the Table 1 waterfall reproduce exactly.

**Consequence:** every difference below is attributable to the estimator, not
to the data.

One bug was found and fixed in the R build during this check: an early version
of the center summary reused the name `implemented` for the group total inside
a single `summarise()` call, so every rate computed after it silently used the
group count instead of the indicator. `R/paper1/05_variable_engineering.R`
carries a comment at that line.

---

## 3. Headline numbers

| Quantity | Python (VB) | R (lme4 Laplace) | Change | Note |
|---|---|---|---|---|
| Sample size | 43,479 | 43,479 | none | |
| Assessments / centers | 5,748 / 37 | 5,748 / 37 | none | |
| Implementation rate | 45.8% | 45.8% | none | |
| Dollar capture | 37.2% | 37.2% | none | |
| Raw center spread | 26.6-68.1% | 26.6-68.1% | none | |
| Centers outside 99.8% limits | 25 of 37 | 25 of 37 | none | |
| **M5 center variance** | 0.2313 | 0.2334 | +0.9% | |
| **M5 median odds ratio** | **1.582** | **1.585** | **+0.2%** | reads 1.58 vs 1.59 at two decimals |
| M5 center OR per SD | 1.620 | 1.621 | +0.1% | |
| M5 assessment variance | 1.3618 | 1.3118 | -3.7% | |
| Assessment ICC | 0.279 | 0.271 | -0.008 | |
| Center share of latent variance | 4.7% | 4.8% | +0.1pp | |
| Centers distinguishable from mean | 29 of 37 | **22 of 37** | **-7** | see section 6 |
| Adjusted odds spread | 6.5x | **5.6x** | **-14%** | see section 6 |

## 4. The control ladder (Table 6)

| Model | Center variance, Python | Center variance, R | MOR, Python | MOR, R |
|---|---|---|---|---|
| M0 null | 0.1509 | 0.1456 | 1.448 | 1.439 |
| M1A + payback | 0.1505 | 0.1452 | 1.448 | 1.438 |
| M1B + economics | 0.1592 | 0.1536 | 1.463 | 1.453 |
| M2 + rec type | 0.1639 | 0.1581 | 1.471 | 1.461 |
| M3 + facility | 0.1648 | 0.1589 | 1.473 | 1.463 |
| M4 + year/region | 0.1602 | 0.1544 | 1.465 | 1.455 |
| M5 + assessment RI | 0.2313 | 0.2334 | 1.582 | 1.585 |

The shape is what matters and the shape is unchanged: center variance is flat
across the entire control ladder, then rises when the assessment intercept
enters. R puts the two-level rungs about 3.5 percent lower and the three-level
rung slightly higher, which is the expected signature of removing a
variance-shrinking approximation from a model where the assessment level was
absorbing part of the center signal.

## 5. Fixed effects (Table 5)

Every reported coefficient reproduces to two decimal places.

| Term | Python OR | R OR | R z |
|---|---|---|---|
| Estimated cost (log, per SD) | 0.64 | 0.637 | -27.6 |
| Estimated savings (log, per SD) | 1.20 | 1.199 | 9.8 |
| Payback (log, per SD, M5PB) | 0.71 | 0.706 | |
| Rebate flag | 1.35 | 1.345 | 6.6 |
| Report position (per SD) | 0.90 | 0.902 | -7.4 |
| Waste minimization vs energy management | 0.72 | 0.719 | -2.9 |
| Cost-to-savings asymmetry | 2.5 to 1 | 2.49 to 1 | |

Table 4 of the manuscript needed no edits.

The marginal-effects figure also reproduces: implementation probability falls
from 48 percent at 100 dollars to 11 percent at one million, and rises from 21
to 42 percent across the same span of savings, exactly as written.

## 6. The two changes that matter

**Centers distinguishable from the program mean: 29 becomes 22.**

This is the mean-field variance understatement showing up directly. The
caterpillar interval around each center's effect uses the conditional standard
deviation of that center's random effect. Variational Bayes returns
systematically narrow posteriors, so more intervals excluded zero than should
have. `lme4`'s conditional variances are wider and 22 centers survive.

The claim "28 of 37 centers are individually distinguishable" also did not
match its own artifact before the move: `outputs/models/M5.json` under Python
supported 29, not 28. Both numbers are now superseded by 22.

The adjusted odds spread falls from 6.5x to 5.6x for the same reason: wider
posteriors mean more shrinkage toward the mean at the tails.

Neither change touches the paper's argument. The argument is that center
variance survives the control ladder and is large on the odds scale, and the
MOR that carries it is unchanged. If anything the paper is now making a
slightly weaker and better-supported version of the same claim.

**Median odds ratio: 1.58 becomes 1.59 as printed.**

The underlying quantity barely moved (1.5822 to 1.5854, or 0.2 percent). It
crosses a rounding boundary, so the two-decimal figure quoted in the abstract,
Section 5.2, Table 3 and the conclusion changes. This is a typographic
consequence of a change too small to be substantive, and is noted here so that
nobody later reads 1.58 in an old draft as a discrepancy.

## 7. Robustness ladder (Table 8)

| Variant | n | Centers | MOR Python | MOR R | RE correlation |
|---|---|---|---|---|---|
| main FY2010-2022 | 43,479 | 37 | 1.465 | 1.455 | 1.00 |
| full history 1981-2022 | 147,503 | 57 | 1.400 | 1.394 | 0.83 |
| pending as N | 43,479 | 37 | 1.465 | 1.455 | 1.00 |
| threshold 50 | 43,706 | 40 | 1.475 | 1.465 | 1.00 |
| threshold 250 | 42,543 | 32 | 1.431 | 1.420 | 1.00 |
| manufacturing only | 40,183 | 37 | 1.477 | 1.466 | 0.98 |
| outliers excluded | 42,475 | 37 | 1.475 | 1.464 | 1.00 |
| LPM, clustered | 43,479 | 37 | SD 0.1263 | SD 0.1263 | 0.82 |

Sample sizes and center counts are identical everywhere. Every MOR moves by at
most 0.011. The center-effect correlations are unchanged. The LPM check, which
never involved the mixed-model estimator, is identical to four decimals: center
effects span 58.7 percentage points and correlate 0.82 with the mixed-model
ranking.

The manuscript's sensitivity sentence needed four small edits: full history
1.40 to 1.39, thresholds "1.43 to 1.47" to "1.42 to 1.47", manufacturing 1.48
to 1.47, outliers 1.47 to 1.46.

## 8. A specification error the move exposed

`sales_missing`, `employees_missing` and `plant_area_missing` are **identically
zero** for all 43,479 recommendations in the FY2010-2022 window. ITAC's
facility fields are complete over that window, so the flags carry no
information.

The Python design matrix included all three anyway. Under a variational prior
they were absorbed silently and appeared in the fixed-effects output with
meaningless estimates. `lme4` detects the rank deficiency and warns.

`R/paper1/07_models.R` drops zero-variance predictors before fitting and prints
what it dropped, so the specification that gets reported is the specification
that was estimated. The flags remain in the facility block definition because
the wider robustness windows do contain missing facility data.

This changed no estimate. It is recorded because it is the kind of thing the
move to R was meant to surface.

## 9. New checks that did not exist before

`R/paper1/07_models.R` runs a likelihood-ratio test for the center component,
which the Python pipeline never did:

```
                npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)
m5_nocenter       36  54351  54663  -27140    54279
m5                37  53944  54265  -26935    53870  408.9  1  < 2.2e-16
```

Dropping the center random intercept from the full model costs 408.9 in
deviance on one degree of freedom. Written to
`outputs/tables/table6b_center_lrt.csv`.

## 10. What was retired without replacement

`19_quadrature_validation.py` checked the variational variance components
against adaptive quadrature. That check is what argued for moving to `lme4`,
and it has no successor: the pipeline now estimates by Laplace directly instead
of approximating and then auditing the approximation.

## 11. Reproducing this comparison

The Python artifacts as they stood before the move are in git history:

```bash
git show <commit-before-migration>:outputs/tables/table6_variance_decomposition.csv
git show <commit-before-migration>:outputs/models/M5.json
```

The R artifacts are the current contents of `outputs/`. To rebuild them:

```bash
Rscript R/paper1/run_all.R
```

To check them without refitting:

```bash
Rscript R/paper1/10_validate.R    # 39 checks, all passing as of this date
```
