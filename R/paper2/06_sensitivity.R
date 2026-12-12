#' # 6. Do the results depend on the sample (RQ2, RQ3 sensitivity)
#'
#' The two headline estimators are re-run on every sample variant Paper 1 built
#' for its own robustness ladder. Nothing new is constructed here: reusing
#' Paper 1's variant files means the two papers are tested against literally the
#' same alternative samples, so a reader can compare the ladders directly.
#'
#' | Variant | What it changes |
#' |---|---|
#' | main | FY2010-2022, Centers with at least 100 known-status recommendations |
#' | full_hist | the whole 1981-2022 history |
#' | pending_N | pending recommendations counted as not implemented |
#' | thresh_50 | Center inclusion threshold lowered to 50 |
#' | thresh_250 | Center inclusion threshold raised to 250 |
#' | manufacturing | NAICS 31-33 only |
#'
#' Output: outputs/tables/paper2_rq_sensitivity.csv

source("R/paper2/00_config.R")

banner("p2_06_sensitivity")

PRED <- c("log_cost", "log_savings", "log_payback", "rec_order")

#' The within-report conditional logit, exactly as script 02 fits it.
rq2_clogit <- function(d) {
  vary <- d |> group_by(assessment_id) |>
    summarise(m = mean(implemented), k = n(), .groups = "drop") |>
    filter(m > 0, m < 1, k >= 2) |> pull(assessment_id)
  dd <- d |> filter(assessment_id %in% vary) |> filter(if_all(all_of(PRED), is.finite))
  fit <- clogit(implemented ~ log_cost + log_savings + log_payback +
                  rec_order + strata(assessment_id), data = dd)
  cs <- summary(fit)$coefficients
  list(n_obs = fit$n,
       or = setNames(round(exp(cs[PRED, "coef"]), 3), PRED))
}

#' The bundling model, using the corrected leave-one-out control described in
#' `docs/PAPER_2_PYTHON_TO_R.md`. The Python sensitivity ladder carried the same
#' mis-specified control as its main result, so its peer statistics are not
#' comparable to these and are not reproduced.
rq3_bundling <- function(d) {
  report <- d |> group_by(assessment_id) |>
    summarise(report_n = n(), report_impl = sum(implemented), .groups = "drop")
  b <- d |> group_by(assessment_id, arc_section) |>
    mutate(sec_impl = sum(implemented), sec_n = n()) |> ungroup() |>
    filter(sec_n > 1) |>
    mutate(any_peer = as.integer((sec_impl - implemented) > 0)) |>
    left_join(report, by = "assessment_id") |>
    filter(report_n > 1) |>
    mutate(ar_excl = (report_impl - implemented) / (report_n - 1))
  r0 <- mean(b$implemented[b$any_peer == 0])
  r1 <- mean(b$implemented[b$any_peer == 1])
  m <- b |> filter(if_all(c(any_peer, ar_excl, log_cost, log_savings, log_payback), is.finite))
  fit <- glm(implemented ~ any_peer + ar_excl + log_cost + log_savings + log_payback,
             family = binomial(), data = m)
  ct <- coeftest(fit, vcov. = vcovCL(fit, cluster = m$assessment_id))
  list(rate_no_peer = round(r0, 4), rate_peer = round(r1, 4),
       lift = round(r1 - r0, 4),
       peer_coef = round(ct["any_peer", 1], 4),
       peer_or = round(exp(ct["any_peer", 1]), 3),
       peer_z = round(ct["any_peer", 3], 1),
       n_obs = nrow(m))
}

VARIANTS <- list(
  list(tag = "main",          file = "analysis_recommendation_level.csv",          mfg = FALSE),
  list(tag = "full_hist",     file = "analysis_recommendation_level_full1981.csv", mfg = FALSE),
  list(tag = "pending_N",     file = "analysis_recommendation_level_pendN.csv",    mfg = FALSE),
  list(tag = "thresh_50",     file = "analysis_recommendation_level_min50.csv",    mfg = FALSE),
  list(tag = "thresh_250",    file = "analysis_recommendation_level_min250.csv",   mfg = FALSE),
  list(tag = "manufacturing", file = "analysis_recommendation_level.csv",          mfg = TRUE)
)

rows <- list()
for (v in VARIANTS) {
  f <- file.path(paths$processed, v$file)
  if (!file.exists(f)) {
    cat(sprintf("\n[skip] %s: %s not built. Run R/paper1/09_robustness.R first.\n",
                v$tag, v$file))
    next
  }
  d <- read_csv(f, show_col_types = FALSE, guess_max = 200000)
  if (v$mfg) d <- d |> filter(sector_group == "31-33")
  cat(sprintf("\n=== %s: %s recommendations, %d Centers ===\n",
              v$tag, format(nrow(d), big.mark = ","), n_distinct(d$CENTER)))
  r2 <- rq2_clogit(d)
  r3 <- rq3_bundling(d)
  cat(sprintf("  RQ2 cost OR %.3f, payback OR %.3f | RQ3 lift %.3f, peer OR %.2f (z %.1f)\n",
              r2$or[["log_cost"]], r2$or[["log_payback"]], r3$lift, r3$peer_or, r3$peer_z))
  rows[[v$tag]] <- tibble(
    variant = v$tag, n = nrow(d), centers = n_distinct(d$CENTER),
    rq2_n = r2$n_obs,
    or_cost = r2$or[["log_cost"]], or_savings = r2$or[["log_savings"]],
    or_payback = r2$or[["log_payback"]], or_rec_order = r2$or[["rec_order"]],
    rq3_lift = r3$lift, rq3_peer_or = r3$peer_or, rq3_peer_z = r3$peer_z,
    rq3_n = r3$n_obs)
}

sens <- bind_rows(rows)
write_csv(sens, p2_table("paper2_rq_sensitivity.csv"))
cat("\nSensitivity ladder:\n")
print(as.data.frame(sens), row.names = FALSE)

narrate(sprintf("Across %d sample variants, the within-report payback odds ratio stays ",
                nrow(sens)),
        sprintf("between %.2f and %.2f and the cost odds ratio between %.2f and %.2f. ",
                min(sens$or_payback), max(sens$or_payback),
                min(sens$or_cost), max(sens$or_cost)),
        sprintf("The bundling lift runs from %.1f to %.1f percentage points, with the ",
                100 * min(sens$rq3_lift), 100 * max(sens$rq3_lift)),
        sprintf("peer odds ratio between %.2f and %.2f.",
                min(sens$rq3_peer_or), max(sens$rq3_peer_or)))

interpret("Neither result depends on the design choices a referee is most ",
          "likely to question: the analysis window, how pending outcomes are ",
          "treated, where the Center inclusion threshold sits, or whether ",
          "non-manufacturing facilities are included. The full-history variant ",
          "is the most demanding of these, since field coverage is thinner in ",
          "the older records, and the estimates survive it.")

next_step("Script 07 draws the figures. Script 10 checks every number the ",
          "manuscript states against these artifacts.")
