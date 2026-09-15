# Paper 1: how it was done, and how to check it

This document explains the study end to end and gives anyone, a co-author, a
referee, or a stranger, a way to verify every number in the manuscript. It
assumes no familiarity with the codebase.

**Paper:** How much does the center matter? Decomposing implementation of
energy assessment recommendations across U.S. Industrial Training and
Assessment Centers.

**Quick check:** `Rscript R/paper1/10_validate.R` recomputes 39 headline
numbers from the committed data and reports PASS or FAIL for each. It passes
as of the current version.

---

## 1. The question, in plain terms

The U.S. government pays university-based centers to audit small and medium
manufacturers and recommend energy and productivity measures. About half the
recommendations are implemented. Nobody had asked whether it matters *which
center* does the audit.

That question is harder than it looks, because centers differ in who they
serve. A center working with large, well-capitalized plants should show a
higher implementation rate without being any better at its job. So the
question is really:

> If two centers made the same recommendation, at the same kind of facility,
> in the same sector, state, and year, would the odds of it being implemented
> differ? And by how much?

Answering it requires separating three sources of variation that are tangled
together in the raw data: the recommendation, the facility, and the center.

## 2. Why a multilevel model

The data has a nesting structure that ordinary regression ignores:

```
center k                     (37 of them)
  └── assessment j           (5,748 site visits)
        └── recommendation i (43,479 line items)
```

Two recommendations from the same site visit are not independent
observations. They share a plant, a budget, a manager, and a report. Treating
them as independent overstates precision and misattributes shared variation.

A mixed-effects logistic regression with **random intercepts for center and
for assessment** handles this directly. It estimates how much the outcome
varies *between centers* after everything measurable is held constant, which
is exactly the quantity the research question asks for.

The key output is not a coefficient but a **variance component**: how much
between-center variation remains. We report it three ways.

- **Center variance** on the latent logit scale. Raw, hard to interpret alone.
- **Intraclass correlation (ICC)**: the center share of total variance.
- **Median odds ratio (MOR)**: the median factor by which implementation odds
  differ between two randomly chosen centers, for the same recommendation.
  MOR equals 1 when centers are identical. This is the interpretable one, and
  it sits on the same scale as the covariate odds ratios, so the center effect
  can be compared directly against cost, savings, and payback.

## 3. Data

**Source.** The public ITAC database, downloaded 12 May 2026 from
itac.university. No private or restricted data is used. Two tables: `ASSESS`
(one row per site visit) and `RECC` (one row per recommendation), joined on
the assessment identifier.

**Supporting files.** The ARC taxonomy V19.1 classifies each recommendation
by measure type; the 2022 NAICS structure supplies sector names; CPI-U annual
averages convert dollars to constant 2024 terms.

### Sample construction

Every cut, with counts, from `outputs/tables/table1_sample_construction.csv`:

| Step | Records | Removed | Why |
|---|---|---|---|
| All recommendations in the database | 168,636 | | |
| Linked to a valid assessment | 168,592 | 44 | orphan records |
| Known implementation status (I or N) | 159,501 | 9,091 | pending, excluded, or missing outcome |
| Assessment fiscal year 2010 to 2022 | 43,822 | 115,679 | see below |
| Non-missing center identifier | 43,822 | 0 | |
| Centers with at least 100 known-status records | **43,479** | 343 | 7 very small centers |

Final: **43,479 recommendations, 5,748 assessments, 37 centers, 45.8 percent
implemented.**

**Why the 2010 to 2022 window.** Two reasons. It reflects current program
practice rather than 1980s reporting conventions. More importantly it removes
follow-up lag: a recommendation made in 2024 may simply not have been
resolved yet, and centers with more recent activity would look artificially
weak. Inside this window that protection is complete, because no pending
records remain in it. The full 1981 to 2022 history is kept and used as the
first sensitivity check.

**Why the 100-record threshold.** A center with 20 records can show a 70
percent rate by chance. The threshold removes centers whose rates are
dominated by noise. Thresholds of 50 and 250 are tested in sensitivity.

### The two decisions that most affect credibility

**1. Outcome leakage is excluded by construction.** The database contains a
client-reported implementation cost field, an implementation date, and a
comment field. All three are recorded *after* the implementation decision.
Using any of them as a predictor would leak the outcome into the model and
inflate fit while destroying interpretation. They are excluded throughout.
Only the engineer's pre-decision estimates enter:

- `recommended_cost = IC_CAPITAL + IC_OTHER`
- `total_annual_savings = PSAVED + SSAVED + TSAVED + QSAVED` (all four
  resource streams, not just the primary one)

**2. Payback is computed, not read.** The database has a derived payback
field, but it is populated for only 4.6 percent of records in the modern
window, an artifact of changed reporting practice. Using it would have thrown
away most of the sample or, worse, silently biased it toward whichever
centers still populate the field. Payback is instead computed from its own
definition, `recommended_cost / total_annual_savings`, which covers about 90
percent of records; the stored field is used only where the components are
missing. This cut payback missingness from roughly 95 percent to 9.4 percent.

### Missing data

Continuous covariates are median-imputed with a **retained indicator flag**,
so the model can estimate whether missingness itself predicts the outcome. No
record is dropped for covariate missingness. The top one percent of cost,
savings, and payback are **flagged, not deleted**, and excluded only in a
sensitivity run. Models operate on log scales.

Full detail: `logs/missingness_report.md`, `logs/outlier_report.md`,
`logs/data_audit_log.md`.

## 4. Models

Covariate blocks enter cumulatively so the center variance can be watched as
controls accumulate. If case mix explained the center differences, the center
variance would fall as blocks are added.

| Model | Adds | Purpose |
|---|---|---|
| M0 | center random intercept only | raw between-center variance |
| M1A | log payback | economics, payback form |
| M1B | log cost + log savings | economics, cost-savings form |
| M2 | measure class, resource, report position, rebate | what was recommended |
| M3 | facility size, energy cost, sector | who it was recommended to |
| M4 | fiscal year, census region | when and where |
| M5 | assessment random intercept | **full model**, handles within-report clustering |
| M6 | savings-weighted M5 | dollars rather than counts |
| M7 | split at 1-year payback | are center effects larger for marginal projects |

M1A and M1B are not combined, because payback is the ratio of the other two.

Continuous predictors are standardized, so every fixed effect is an odds
ratio per standard deviation and they are mutually comparable, and comparable
to the center effect.

**Estimation.** Maximum likelihood with the Laplace approximation,
`lme4::glmer` with the bobyqa optimiser (`R/paper1/07_models.R`).

Until 2026-08-10 the ladder was estimated by variational Bayes in
`statsmodels`. That was a weakness rather than a detail: the headline
quantity is a variance component, and mean-field variational methods are least
accurate for exactly that quantity, in the direction that flatters the paper's
own result. The pipeline now estimates by Laplace directly. The variational
implementation is retained in `archive/python/paper1/`, and
`docs/PYTHON_TO_R_RECONCILIATION.md` compares the two number by number: every
fixed effect agrees to two decimals and the median odds ratio moves 0.2
percent, from 1.582 to 1.585.

## 5. What was found

| Result | Value | Where it comes from |
|---|---|---|
| Raw center implementation rates | 26.6% to 68.1% | `processed_data/center_summary.csv` |
| Centers outside 99.8% binomial limits | 25 of 37 | Fig. 5 (funnel plot) |
| Center variance, null model | 0.151 | `outputs/models/M0.json` |
| Center variance, full model | 0.231 | `outputs/models/M5.json` |
| **Median odds ratio, full model** | **1.58** | `outputs/tables/table6_variance_decomposition.csv` |
| Assessment ICC | 0.279 | M5 |
| Cost, per SD | OR 0.64 | `outputs/tables/table5_regression_results.csv` |
| Savings, per SD | OR 1.20 | table 5 |
| Center effect, per SD | OR 1.62 | M5 |
| Dollar capture rate | 37.2% | `outputs/tables/table7_dollar_capture.csv` |
| Centers capturing below their count rate | 84% | table 7 |
| Adjusted effects excluding zero | 28 of 37 | Fig. 9 (caterpillar) |

**The central finding.** The center variance is 0.151 with no controls and
0.160 after every observable control has entered. Recommendation economics,
measure mix, facility characteristics, sector, region, and year together
explain essentially none of the between-center variation. In the full
three-level model the MOR is 1.58: for the same recommendation at a similar
facility, moving between two randomly chosen centers changes implementation
odds by 58 percent at the median. That places the center second only to
upfront cost among everything measured, and ahead of the size of the savings.

**A secondary finding worth its own attention.** Counting implemented
recommendations overstates value captured. The program implements 45.8
percent of recommendations but captures 37.2 percent of recommended dollars,
because implemented measures skew small. At 84 percent of centers the dollar
rate is below the count rate, and the two rankings correlate only 0.61.

## 6. How to validate this

### Fastest: run the checker

```bash
Rscript R/paper1/10_validate.R
```

It recomputes 39 manuscript claims from the committed dataset and artifacts,
prints PASS or FAIL for each, and exits non-zero on any failure. A FAIL means
the manuscript and the artifacts disagree, which is a defect to fix in the
manuscript or the pipeline, never by editing a number.

### Full rebuild from raw data

```bash
Rscript R/paper1/run_all.R
```

That runs the ten scripts in order and finishes with the checker. Package
requirements are in `R/README.md`. From cold it takes roughly 45 minutes,
almost all of it in the three-level fits and the robustness refits; fitted
models are cached, so a second run is quick.

**Gate check after `05_variable_engineering.R`:** 43,479 rows, 37 centers, 45.8 percent
implemented. If those three do not appear, stop and compare against
`outputs/tables/table1_sample_construction.csv` before continuing.

### Spot-check by hand

Anyone with the public database and a spreadsheet can verify the top of the
funnel: filter `RECC` to `IMPSTATUS` in (I, N), join to `ASSESS`, keep fiscal
years 2010 to 2022, and count. You should get 43,822 before the center
threshold and 159,501 without the year filter.

### Independent check on the headline

`R/paper1/07_models.R` runs a likelihood-ratio test for the center component
in the full model: dropping the center random intercept costs 408.9 in deviance
on one degree of freedom. The result is written to
`outputs/tables/table6b_center_lrt.csv`.

The quadrature cross-check that used to sit here
(`19_quadrature_validation.py`) has been retired. It existed to audit the
variational approximation; the pipeline no longer uses one.

## 7. What is not verified, and other limits

**Not verified**

- Everything in the manuscript now comes from the `lme4` run, and every claim
  is covered by `R/paper1/10_validate.R`. The item that used to sit here, that
  the `lme4` implementation had never been executed, is closed.
- The one thing the R run cannot settle is the identification question below:
  centers are compared as they are, not as randomly assigned.

**Interpretive limits, all stated in the manuscript**

- **Center effects are associative.** Clients are not randomly assigned to
  centers. Observable case mix is ruled out; unobservable client differences
  correlated with center service areas are not.
- **Implementation status is self-reported** through client follow-up, and
  centers may differ in follow-up diligence. From the program's point of view
  that is part of delivery quality, but the two cannot be separated here.
- **Dollar figures are engineering estimates** of recommended savings, not
  metered or verified realized savings.
- **The ranking is not a league table.** Fig. 9 identifies centers to learn
  from. The intervals counsel humility about fine distinctions in the middle.

**Disclosure.** Two authors are leadership of one of the 37 centers. The data
is collected and published by the Department of Energy, not by the authors,
so no author had discretion over the records or the outcome measure, and the
full analysis reproduces from public data. See the manuscript's declaration
of competing interest.

## 8. File map

| What | Where |
|---|---|
| Raw inputs | `raw_data/` |
| Analysis dataset | `processed_data/analysis_recommendation_level.csv` |
| Center summary | `processed_data/center_summary.csv` |
| Tables | `outputs/tables/` |
| Fitted models | `outputs/models/*.json` |
| Figures | `outputs/figures/` |
| Numbers behind each figure | `outputs/figure_data/figure_data.xlsx` |
| Named Center mapping | `outputs/appendix/center_effect_named_mapping.csv` |
| Pipeline scripts | `R/paper1/`, run in order |
| Retired Python implementation | `reference/python/` |
