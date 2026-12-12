# Paper 2 in R

**How U.S. manufacturers choose which energy audit recommendations to
implement.**

Ported from the Python in `reference/python/paper2/`, which is retired. Run in order
from the repository root:

```bash
for f in R/paper2/0[1-7]_*.R; do Rscript "$f"; done
Rscript R/paper2/10_validate.R
```

| Script | What it does |
|---|---|
| `00_config.R` | sources Paper 1's config and figure style, adds Paper 2's constants |
| `01_build_datasets.R` | the choice set, the within-report pair file, the co-adoption matrix |
| `02_menu_size.R` | RQ1 menu size, RQ2 the within-report conditional logit |
| `03_bundling.R` | RQ3 the same-section peer effect |
| `04_identification.R` | RQ4 heterogeneity, the seeded permutation null, the placebo |
| `05_center_portfolio.R` | RQ5, the bridge back to Paper 1 |
| `06_sensitivity.R` | both headline estimators across Paper 1's sample variants |
| `07_tables_figures.R` | the seven figures |
| `10_validate.R` | checks every number the manuscript states |

`05_center_portfolio.R` is the slow step: two three-level `glmer` fits, about
ten minutes together, cached afterwards. `06_sensitivity.R` needs Paper 1's
variant datasets, so run `R/paper1/09_robustness.R` first if they are missing.

## Packages beyond Paper 1's

`survival` for the conditional logit, `sandwich` and `lmtest` for clustered
covariance. The port plan named `fixest` for the fixed-effects linear models;
it is not reachable from this environment, so those are fitted by demeaning
within assessment and taking clustered errors from `sandwich::vcovCL`. That is
the same estimator, and the agreement with the Python confirms it.

## What changed in the port

Two results moved. Both are set out in
[`docs/PAPER_2_PYTHON_TO_R.md`](../../docs/PAPER_2_PYTHON_TO_R.md).

- **RQ3 was overstated**, an odds ratio of 2.74 where it should be 1.79. The
  control for firm propensity was computed by mixing a rate over the whole
  report with a count over a subset of it. The finding survives.
- **RQ5 was recomputed** against Paper 1's current `lme4` model rather than the
  superseded variational Bayes one: 22.7 percent absorbed against 23.4. The
  conclusion is unchanged.

Everything else reproduces the Python, in several places exactly.
