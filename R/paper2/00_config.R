# 00_config.R -- Paper 2 configuration; builds on R/paper1/00_config.R

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

suppressPackageStartupMessages({
  library(survival)   # conditional logit, the within-report estimator
  library(sandwich)   # clustered covariance
  library(lmtest)     # coefficient tests against a supplied covariance
})

P2_MIN_MENU <- 2L
P2_MAX_MENU <- 30L

P2_MIN_CELL <- 200L

P2_PERM_N    <- 500L
P2_PERM_SEED <- 20260915L

p2_table <- function(f) file.path(paths$outputs, "tables", f)
p2_model <- function(f) file.path(paths$outputs, "models", f)

p2_fig <- function(n, stem) sprintf("paper2_fig%d_%s", n, stem)
