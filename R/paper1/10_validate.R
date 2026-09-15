#' # 10. Validation: does the manuscript still match the pipeline?
#'
#' A paper and the code behind it drift apart. A draft gets revised, a
#' specification changes, a reviewer asks for a different cut, and a number in
#' the abstract quietly stops being the number the pipeline produces. By
#' submission nobody can say which artifact any given figure came from.
#'
#' This script is the defence against that. Every numerical claim in the
#' manuscript is written down here as an assertion, recomputed from the
#' committed data or read from the artifact that produced it, and reported PASS
#' or FAIL. The exit code is non-zero if anything fails, so it can gate a
#' commit.
#'
#' The rule it enforces: **a failure is fixed in the manuscript or in the
#' pipeline, never by editing a number by hand.** If the paper says 1.59 and
#' the model says 1.58, one of them is wrong, and finding out which is the
#' entire point.
#'
#' Checks are grouped by manuscript section so a failure names the paragraph
#' that needs attention, not just a variable.
#'
#'   Rscript R/paper1/10_validate.R
#'
#' Expected values were reset on 2026-08-10 when estimation moved from the
#' archived Python variational-Bayes fit to lme4's Laplace approximation. The
#' sample and descriptive claims did not move; the variance components did.
#' `docs/PYTHON_TO_R_RECONCILIATION.md` records what changed and why.

source("R/paper1/00_config.R")
suppressPackageStartupMessages(library(jsonlite))

banner("10_validate")

results <- list()
check <- function(claim, got, want, tol = 0) {
  ok <- if (is.logical(want)) identical(as.logical(got), want)
        else if (is.numeric(want)) isTRUE(abs(got - want) <= tol)
        else identical(got, want)
  results[[length(results) + 1L]] <<- list(ok = ok, claim = claim, got = got, want = want)
  invisible(ok)
}

df  <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
                show_col_types = FALSE, guess_max = 100000)
cs  <- read_csv(file.path(paths$processed, "center_summary.csv"), show_col_types = FALSE)
t8  <- read_csv(file.path(paths$outputs, "tables", "table8_robustness.csv"),
                show_col_types = FALSE)
cat_map <- read_csv(file.path(paths$outputs, "appendix", "center_effect_named_mapping.csv"),
                    show_col_types = FALSE)

M <- lapply(c("M0", "M5", "M5PB", "M7_attractive", "M7_marginal"), function(n)
  fromJSON(file.path(paths$outputs, "models", paste0(n, ".json")), simplifyVector = FALSE))
names(M) <- c("M0", "M5", "M5PB", "M7_attractive", "M7_marginal")
sdc <- function(m, k = "center") M[[m]]$vc_sd_components[[k]]
fe  <- function(m, k) M[[m]]$fe[[k]]$estimate

#' ## Section 3: the sample
#'
#' If these fail, the dataset itself has changed and every downstream number
#' is suspect. Check these before looking at anything else.
check("S3.2 sample size 43,479 recommendations", nrow(df), 43479L)
check("S3.2 5,748 assessments", n_distinct(df$assessment_id), 5748L)
check("S3.2 37 centers", n_distinct(df$CENTER), 37L)
check("S3.2 implementation rate 45.8%", round(mean(df$implemented) * 100, 1), 45.8)
check("S3.3 median cost $3,843", round(median(df$recommended_cost_real)), 3843)
check("S3.3 median savings $5,085", round(median(df$total_annual_savings_real)), 5085)

tot <- sum(df$total_annual_savings_real)
imp <- sum(df$total_annual_savings_real * df$implemented)
check("S3.3 recommended savings $1.11bn", round(tot / 1e9, 2), 1.11)
check("Abstract dollar capture 37 cents / S5.4 37.2%", round(imp / tot * 100, 1), 37.2)

#' ## Section 5.1: the raw spread (RQ1)
check("S5.1 lowest center rate 26.6%",  round(min(cs$raw_impl_rate) * 100, 1), 26.6)
check("S5.1 highest center rate 68.1%", round(max(cs$raw_impl_rate) * 100, 1), 68.1)
pbar <- mean(df$implemented)
se <- sqrt(cs$raw_impl_rate * (1 - cs$raw_impl_rate) / cs$recommendations)
check("S5.1 25 of 37 centers outside 99.8% limits",
      sum(abs(cs$raw_impl_rate - pbar) > 3.09 * se), 25L)

#' ## Section 5.2: variance decomposition (RQ2)
#'
#' These are the estimator-dependent claims. They are the ones that moved when
#' the pipeline changed languages, and the ones to re-derive rather than assume
#' if the specification is ever revised.
check("S5.2 null-model center variance 0.146", round(sdc("M0")^2, 3), 0.146)
check("S5.2 full-model center variance 0.233", round(sdc("M5")^2, 3), 0.233)
check("S5.2 median odds ratio 1.59", round(mor_from_var(sdc("M5")^2), 2), 1.59)
s2c <- sdc("M5")^2; s2a <- sdc("M5", "assessment")^2
check("S5.2 assessment ICC 0.271", round(s2a / (s2c + s2a + LOGIT_RESID_VAR), 3), 0.271)
check("S5.2 center share of latent variance 4.8%",
      round(s2c / (s2c + s2a + LOGIT_RESID_VAR) * 100, 1), 4.8)

#' ## Section 5.3: fixed effects (RQ3)
check("S5.3 cost odds ratio 0.64",           round(exp(fe("M5", "z_log_cost")), 2), 0.64)
check("S5.3 savings odds ratio 1.20",        round(exp(fe("M5", "z_log_savings")), 2), 1.20)
check("S5.3 rebate odds ratio 1.35",         round(exp(fe("M5", "rebate_flag")), 2), 1.35)
check("S5.3 report position odds ratio 0.90", round(exp(fe("M5", "z_rec_order")), 2), 0.90)
check("S5.3 payback odds ratio 0.71",        round(exp(fe("M5PB", "z_log_payback")), 2), 0.71)
check("S5.3 center effect per SD 1.62",      round(exp(sdc("M5")), 2), 1.62)
check("S5.3 cost-to-savings asymmetry about 2.5 to 1",
      round(abs(fe("M5", "z_log_cost")) / fe("M5", "z_log_savings"), 1), 2.5)

#' ## Section 5.4: dollar capture (RQ4)
#'
#' All computed directly from the dataset rather than from a model, so these
#' are estimator-independent and should never move unless the sample does.
check("S5.4 84% of centers capture below their count rate",
      round(mean(cs$dollar_capture_rate < cs$raw_impl_rate) * 100), 84)
check("S5.4 capture range low 12%",  round(min(cs$dollar_capture_rate) * 100), 12)
check("S5.4 capture range high 77%", round(max(cs$dollar_capture_rate) * 100), 77)
check("S5.4 median implemented saving $4,630",
      round(median(df$total_annual_savings_real[df$implemented == 1])), 4630)
check("S5.4 median declined saving $5,494",
      round(median(df$total_annual_savings_real[df$implemented == 0])), 5494)

#' ## Section 5.5: the adjusted ranking and the H4 split (RQ5)
check("S5.5 22 of 37 centers distinguishable from the mean", sum(cat_map$sig), 22L)
check("S5.5 adjusted odds spread about 5.6x",
      round(exp(max(cat_map$effect) - min(cat_map$effect)), 1), 5.6)
check("S5.5 center SD, attractive recommendations 0.42", round(sdc("M7_attractive"), 2), 0.42)
check("S5.5 center SD, marginal recommendations 0.43",   round(sdc("M7_marginal"), 2), 0.43)

#' ## Section 5.6: the sensitivity ladder
row <- function(v) t8[t8$variant == v, ][1, ]
check("S5.6 full history 147,503 records", as.integer(row("full_1981_2022")$n), 147503L)
check("S5.6 full history 57 centers", as.integer(row("full_1981_2022")$centers), 57L)
check("S5.6 full history MOR 1.39", round(row("full_1981_2022")$mor, 2), 1.39)
check("S5.6 full history effects correlate 0.83",
      round(row("full_1981_2022")$re_corr_with_main, 2), 0.83)
check("S5.6 manufacturing only MOR 1.47", round(row("manufacturing_only")$mor, 2), 1.47)
check("S5.6 outliers excluded MOR 1.46",  round(row("outliers_excluded")$mor, 2), 1.46)
mors <- c(row("threshold_50")$mor, row("threshold_250")$mor)
check("S5.6 thresholds move MOR within 1.42 to 1.47",
      round(min(mors), 2) >= 1.42 && round(max(mors), 2) <= 1.47, TRUE)

#' ## Section 7: the claims added in the revised conclusion
#'
#' The conclusion states several quantities in summary form, so each one is
#' checked against its source here rather than trusted.
check("S7 implemented dollars $414m", round(imp / 1e6), 414)
check("S7 unrealized dollars $700m",
      round(sum(df$total_annual_savings_real * (1 - df$implemented)) / 1e6), 700)
q <- quantile(df$recommended_cost_real, c(0.25, 0.75))
check("S7 cheapest cost quartile implements 51.9%",
      round(mean(df$implemented[df$recommended_cost_real <= q[1]]) * 100, 1), 51.9)
check("S7 costliest cost quartile implements 37.2%",
      round(mean(df$implemented[df$recommended_cost_real >= q[2]]) * 100, 1), 37.2)
check("S7 payback <= 1yr implements 51.1%",
      round(mean(df$implemented[df$payback_years <= 1]) * 100, 1), 51.1)
check("S7 payback > 1yr implements 39.4%",
      round(mean(df$implemented[df$payback_years > 1]) * 100, 1), 39.4)
check("S7 54.7% of recommendations pay back within a year",
      round(mean(df$payback_years <= 1) * 100, 1), 54.7)
check("S7 every Center converts at least a quarter of its recommendations",
      all(cs$raw_impl_rate >= 0.25), TRUE)
check("S7 sensitivity MOR stays within 1.39 to 1.48",
      round(min(t8$mor, na.rm = TRUE), 2) >= 1.39 &&
      round(max(t8$mor, na.rm = TRUE), 2) <= 1.48, TRUE)
check("S7 all variants correlate 0.82 or better with the main estimates",
      round(min(t8$re_corr_with_main, na.rm = TRUE), 2) >= 0.82, TRUE)

#' ## Section 5.6: the governing-party check (added at review)
t9 <- read_csv(file.path(paths$outputs, "tables", "table9_party_analysis.csv"),
               show_col_types = FALSE)
adm <- function(a) t9[grepl(a, t9$administration, fixed = TRUE), ][1, ]
dem <- df$assessment_year <= 2016 | df$assessment_year >= 2021
check("S5.6 Democratic-administration years implement 45.3%",
      round(mean(df$implemented[dem]) * 100, 1), 45.3)
check("S5.6 Republican-administration years implement 47.3%",
      round(mean(df$implemented[!dem]) * 100, 1), 47.3)
party_row <- t9[grepl("party contrast", t9$administration), ][1, ]
check("S5.6 party odds ratio 1.010", round(party_row$impl_rate, 3), 1.010)
check("S5.6 party CI 0.964 to 1.059",
      round(party_row$dollar_capture, 3) == 0.964 && round(party_row$median_cost, 3) == 1.059, TRUE)

#' ## Section 3.1: the energy price figure (added at review)
ep <- read_csv("raw_data/eia_energy_prices.csv", show_col_types = FALSE)
check("EP price series covers all 13 fiscal years", nrow(ep), 13L)
check("EP no missing price values",
      !any(is.na(ep$electricity_cents_per_kwh)) && !any(is.na(ep$natgas_dollars_per_mcf)), TRUE)
check("S3.1 industrial electricity moved within a 25% band",
      round(100 * (max(ep$electricity_cents_per_kwh) /
                   min(ep$electricity_cents_per_kwh) - 1)), 25)
check("S3.1 industrial natural gas moved within 132%",
      round(100 * (max(ep$natgas_dollars_per_mcf) /
                   min(ep$natgas_dollars_per_mcf) - 1)), 132)

#' ## Section 5.2: the measure-technology profile
t11 <- read_csv(file.path(paths$outputs, "tables", "table11_arc_group_profile.csv"),
                show_col_types = FALSE)
t12 <- read_csv(file.path(paths$outputs, "tables", "table12_center_portfolio.csv"),
                show_col_types = FALSE)
t13 <- read_csv(file.path(paths$outputs, "tables", "table13_payback_bands.csv"),
                show_col_types = FALSE)
grp <- function(g, col) t11[[col]][t11$arc_group == g][1]

check("S5.2 24 ARC groups with at least 100 recommendations", nrow(t11), 24L)
check("S5.2 those groups cover 97.6% of the sample",
      round(100 * sum(t11$recommendations) / nrow(df), 1), 97.6)
check("S5.2 lighting 9,342 recommendations", as.integer(grp("LIGHTING", "recommendations")), 9342L)
check("S5.2 air compressors 9,062 recommendations",
      as.integer(grp("AIR COMPRESSORS", "recommendations")), 9062L)
check("S5.2 lighting and compressed air are 42% of the sample",
      round(100 * (grp("LIGHTING", "recommendations") +
                   grp("AIR COMPRESSORS", "recommendations")) / nrow(df)), 42)
check("S5.2 lowest technology implementation 12.7% (cogeneration)",
      round(min(t11$impl_rate_pct), 1), 12.7)
check("S5.2 highest technology implementation 59.7% (maintenance)",
      round(max(t11$impl_rate_pct), 1), 59.7)
check("S5.2 heat recovery implements at 19.9%", round(grp("HEAT RECOVERY", "impl_rate_pct"), 1), 19.9)
check("S5.2 heat recovery median payback 1.41 years",
      round(grp("HEAT RECOVERY", "median_payback"), 2), 1.41)
check("S5.2 heat recovery median cost $13,235",
      round(grp("HEAT RECOVERY", "median_cost")), 13235)
check("S5.2 cogeneration median cost $836,307",
      round(grp("COGENERATION", "median_cost")), 836307)
check("S5.2 maintenance median cost $1,640", round(grp("MAINTENANCE", "median_cost")), 1640)
check("S5.2 Center top-3 section share spans 62 to 89 percent",
      round(min(t12$top3_share_pct)) == 62 && round(max(t12$top3_share_pct)) == 89, TRUE)
check("S5.2 median Center top-3 share 80 percent",
      round(median(t12$top3_share_pct)), 80)
check("S5.2 Centers cover 7 to 23 of 24 sections",
      min(t12$distinct_sections) == 7L && max(t12$distinct_sections) == 23L, TRUE)
check("S5.2 shortest payback band implements 53.6%", t13$impl_rate_pct[1], 53.6)
check("S5.2 longest payback band implements 36.5%",
      t13$impl_rate_pct[nrow(t13)], 36.5)
check("S5.2 shortest payback band holds 30% of recommendations",
      round(t13$share_pct[1]), 30)

#' ## Section 5.6: the technology-level measure-mix control
arcg <- t8[t8$variant == "arc_group control (61-level measure mix)", ][1, ]
check("S5.6 arc_group control MOR 1.48", round(arcg$mor, 2), 1.48)
check("S5.6 arc_group Center effects correlate 0.991 with main",
      round(arcg$re_corr_with_main, 3), 0.991)

#' ## Result
width <- max(nchar(vapply(results, `[[`, "", "claim")))
fails <- 0L
for (r in results) {
  if (!r$ok) fails <- fails + 1L
  cat(sprintf("%s  %-*s  got=%-14s expected=%s\n",
              if (r$ok) "PASS" else "FAIL", width, r$claim,
              format(r$got), format(r$want)))
}
cat(sprintf("\n%d of %d checks passed.\n", length(results) - fails, length(results)))

if (fails == 0) {
  narrate(sprintf("All %d claims in the manuscript reproduce from the committed ",
                  length(results)),
          "artifacts. The sample and descriptive figures come straight from the ",
          "dataset; the variance components, odds ratios and sensitivity ",
          "numbers come from the lme4 fits. Nothing in the paper is a number ",
          "somebody typed.")
  next_step("The pipeline and the manuscript agree as of this run. Rerun this ",
            "script after any change to the specification, the sample ",
            "definition or the manuscript text, and treat a failure as a ",
            "defect in one of the two rather than as a threshold to adjust.")
}
if (fails > 0) {
  cat("A failure means the manuscript and the artifacts disagree.\n",
      "Fix the manuscript or rerun the pipeline; never edit a number by hand.\n", sep = "")
  quit(status = 1)
}
