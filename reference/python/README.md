# Retired: the Paper 1 Python analysis

These scripts produced every number, table and figure in Paper 1 up to
2026-08-10. They have been replaced by `R/paper1/`, which is now the pipeline
of record. Nothing here is run any more.

They are kept for one reason. The paper states in Section 4 that two
independent implementations of the model agree, and that claim should be
checkable rather than taken on trust. The comparison is set out in
`docs/PYTHON_TO_R_RECONCILIATION.md`; this is the code behind one side of it.

## Why the switch

Paper 1's data cleaning was already specified in R. Everything downstream of it
was Python, which meant the estimation that carries the paper's contribution
could not be checked in the same language the rest of the project reads and
reviews in. The multilevel decomposition is the contribution, so it is the part
that most needs to be verifiable.

## What replaced what

| Archived | Replacement |
|---|---|
| `build_analysis_dataset.py` | `R/paper1/01_import_data.R` through `05_variable_engineering.R` |
| `00_headline_descriptives.py` | folded into `R/paper1/01_import_data.R` (the row-count audit) |
| `06_descriptive_statistics.py` | `R/paper1/06_descriptive_statistics.R` |
| `07_models.py` | `R/paper1/07_models.R` |
| `08_figures_tables.py` | `R/paper1/08_figures_tables.R` |
| `09_robustness.py` | `R/paper1/09_robustness.R` |
| `19_quadrature_validation.py` | no longer needed, see below |
| `validate_paper1.py` | `R/paper1/10_validate.R` |

## The one substantive difference

The estimator changed, and the numbers changed with it.

`07_models.py` used a variational Bayes mixed logit
(`statsmodels.genmod.bayes_mixed_glm.BinomialBayesMixedGLM`). The R pipeline
uses `lme4::glmer` with the Laplace approximation, which was always the
estimator the paper described. Variational Bayes with a mean-field posterior
systematically understates variance components, which is precisely the quantity
Paper 1 reports.

`19_quadrature_validation.py` existed to check the variational variance
components against adaptive quadrature. That check is what motivated moving to
`lme4`, and it has no successor because the pipeline now estimates by Laplace
directly rather than approximating and then checking the approximation.

The full number-by-number comparison is in
`docs/PYTHON_TO_R_RECONCILIATION.md`.

## Running them anyway

They still run, on the dataset the R pipeline writes:

```bash
pip install openpyxl numpy pandas scipy statsmodels matplotlib
python archive/python/paper1/build_analysis_dataset.py
python archive/python/paper1/07_models.py
```

Paths inside them are relative to the repository root and were not rewritten,
so run them from the root. Note that `07_models.py` reads and writes
`outputs/models/*.json`, the same files the R pipeline writes: running it will
overwrite the current R results. Point `RESULTS_DIR` somewhere else first if
you want both.
