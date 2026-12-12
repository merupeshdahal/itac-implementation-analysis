#' # Paper 2 configuration
#'
#' Paper 2 uses Paper 1's sample, its deflator, its leakage rules and its
#' figure style. Rather than restate any of that, this sources Paper 1's config
#' and adds only what is specific to treating the report as a choice set.
#'
#' Source this, not `R/paper1/00_config.R`, from every Paper 2 script.

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

suppressPackageStartupMessages({
  library(survival)   # conditional logit, the within-report estimator
  library(sandwich)   # clustered covariance
  library(lmtest)     # coefficient tests against a supplied covariance
})

#' ## Why not fixest
#'
#' The obvious tool for the fixed-effects linear models here is `fixest`, and
#' the port plan named it. It is not on CRAN's Debian mirror and CRAN itself is
#' unreachable from the build environment, so the same estimates are obtained
#' the long way: demean within assessment, fit with `lm()`, and take clustered
#' standard errors from `sandwich::vcovCL`. That is what a fixed-effects LPM is,
#' so this is a change of tooling and not of estimator. `feols()` would give the
#' same coefficients.

#' ## Sample restrictions specific to Paper 2
#'
#' A report has to contain at least two recommendations to be a choice set at
#' all. The upper bound exists because pair construction is quadratic: a
#' 60-recommendation report contributes 1,770 pairs on its own and would
#' dominate the pair sample. Both bounds match the Python implementation.

P2_MIN_MENU <- 2L
P2_MAX_MENU <- 30L

#' Section pair cells thinner than this are not reported: a lift computed on a
#' handful of pairs is noise.
P2_MIN_CELL <- 200L

#' The permutation null in RQ4 is seeded. The manuscript reports "0 of 500",
#' which is only a reproducible claim if the shuffle is fixed.
P2_PERM_N    <- 500L
P2_PERM_SEED <- 20260915L

#' Output paths are functions rather than stored strings. Script 05 sources
#' Paper 1's model code, which re-sources Paper 1's config and rebuilds `paths`
#' from scratch; anything added to that list here would be silently dropped at
#' that point. Resolving at call time survives it.
p2_table <- function(f) file.path(paths$outputs, "tables", f)
p2_model <- function(f) file.path(paths$outputs, "models", f)

#' Paper 2 figures are numbered as the manuscript numbers them. The Python
#' scripts named two of them the other way round from the text, so the file
#' called `fig3` was the manuscript's Figure 4 and vice versa. Writing them by
#' manuscript number removes the chance of that recurring.
p2_fig <- function(n, stem) sprintf("paper2_fig%d_%s", n, stem)
