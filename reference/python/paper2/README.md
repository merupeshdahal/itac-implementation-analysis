# Retired: the Paper 2 Python analysis

These produced Paper 2's results until 2026-09-15. They have been replaced by
`R/paper2/`, which is the pipeline of record. Nothing here is run any more.

Kept because the port found two results that differed, and a claim about what
the old code produced should be checkable rather than taken on trust. The
comparison is in [`docs/PAPER_2_PYTHON_TO_R.md`](../../../docs/PAPER_2_PYTHON_TO_R.md).

In short: the pair construction, the conditional logit, the fixed-effects
linear model, the heterogeneity splits, the placebo contrast and the pair-level
model all reproduce, several of them exactly. The recommendation-level peer
effect did not, because the control for firm propensity was computed by mixing
a rate over the whole report with a count over a subset of it. And RQ5 was
recomputed against Paper 1's current estimator rather than the superseded one.
