#' # 10. Check every number the manuscript states
#'
#' Same contract as Paper 1's validator, and for the same reason. A paper and
#' the code behind it drift apart: a draft is revised, a specification changes,
#' a figure is regenerated, and a number that was right when it was written
#' quietly stops being right. Nothing catches that except recomputing every
#' claim from the artifacts and comparing.
#'
#' **A failure is fixed in the manuscript or in the pipeline, never by editing a
#' number by hand.** If the paper says 1.79 and the model says 1.82, one of them
#' is wrong, and finding out which is the entire point.
#'
#' Run after any change to the specification, the sample, or the text.

source("R/paper2/00_config.R")
library(jsonlite)

banner("p2_10_validate")

PASS <- 0L; FAIL <- 0L; FAILURES <- character()

check <- function(label, got, expected, tol = NULL) {
  ok <- if (is.logical(expected)) isTRUE(got == expected)
        else if (is.null(tol)) isTRUE(all.equal(got, expected, tolerance = 1e-8))
        else isTRUE(abs(got - expected) <= tol)
  if (ok) PASS <<- PASS + 1L else {
    FAIL <<- FAIL + 1L
    FAILURES <<- c(FAILURES, sprintf("%s: got %s, manuscript says %s",
                                     label, format(got), format(expected)))
  }
  cat(sprintf("%-4s %-62s got=%-14s expected=%s\n",
              if (ok) "PASS" else "FAIL", label, format(got), format(expected)))
}

df    <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
                  show_col_types = FALSE, guess_max = 100000)
pairs <- read_csv(file.path(paths$processed, "paper2_pairs.csv"),
                  show_col_types = FALSE, guess_max = 100000)
tbl   <- function(f) read_csv(p2_table(f), show_col_types = FALSE)
mod   <- function(f) fromJSON(p2_model(f), simplifyVector = FALSE)

#' ## Section 3: the sample and the choice set
#'
#' These are inherited from Paper 1, so if any of them move, the two papers have
#' silently stopped describing the same data.

check("S3 recommendations 43,479", nrow(df), 43479L)
check("S3 assessments 5,748", n_distinct(df$assessment_id), 5748L)
check("S3 centers 37", n_distinct(df$CENTER), 37L)
check("S3 pairs 168,875", nrow(pairs), 168875L)

#' ## Section 5.1: the menu does not dilute

menu <- tbl("paper2_menu_size.csv")
mid <- menu |> filter(menu_size %in% c("4-6", "7-9", "10-12", "13-20"))
check("S5.1 mid-range menu rates all within 0.44 to 0.47",
      all(mid$per_rec_impl_rate >= 0.44 & mid$per_rec_impl_rate <= 0.47), TRUE)
check("S5.1 mean implemented rises with menu size",
      all(diff(menu$mean_implemented) > 0), TRUE)

#' ## Section 5.2: the within-report contest

clog <- mod("paper2_rq2_clogit.json")
check("S5.2 conditional logit n 34,951", clog$n_obs, 34951L)
check("S5.2 conditional logit reports 4,458", clog$n_groups, 4458L)
check("S5.2 payback OR 0.67", clog$coefficients$log_payback$OR, 0.668, tol = 0.002)
check("S5.2 cost OR 0.92", clog$coefficients$log_cost$OR, 0.919, tol = 0.002)
check("S5.2 savings OR 0.965", clog$coefficients$log_savings$OR, 0.965, tol = 0.002)
check("S5.2 report position OR 0.962", clog$coefficients$rec_order$OR, 0.962, tol = 0.002)

lpm <- mod("paper2_rq2_lpm_fe.json")
check("S5.2 FE-LPM same n as the conditional logit", lpm$n_obs, clog$n_obs)
check("S5.2 FE-LPM payback coefficient -0.097",
      lpm$coefficients$log_payback$coef, -0.0971, tol = 0.001)

#' ## Section 5.3: bundling
#'
#' The peer odds ratio is the number that changed in the port. The Python
#' controlled for firm propensity with a quantity that was neither the report
#' rate nor the subset rate; see `docs/PAPER_2_PYTHON_TO_R.md`. These check the
#' corrected figures.

rq3 <- tbl("paper2_rq3_bundling.csv")
gv <- function(m) rq3$value[rq3$metric == m]
check("S5.3 recommendations with a same-section peer 32,945", gv("n_with_peers"), 32945)
check("S5.3 own rate without an implemented peer 25.0%", gv("rate_no_peer_impl"), 0.2497, tol = 0.0005)
check("S5.3 own rate with an implemented peer 58.6%", gv("rate_peer_impl"), 0.5858, tol = 0.0005)
check("S5.3 raw lift 33.6 points", gv("lift"), 0.3362, tol = 0.0005)
check("S5.3 peer odds ratio 1.79", gv("peer_OR"), 1.79, tol = 0.01)
check("S5.3 peer z 12.9", gv("peer_z"), 12.9, tol = 0.1)

#' The pair-level model is the same fact seen from the other unit of analysis.
#' It reproduces the Python exactly, since it never used the mis-specified
#' propensity control: it carries the pair's joint economics directly.
pairm <- tbl("paper2_rq3_pair_model.csv")
pmv <- function(t, col) pairm[[col]][pairm$term == t]
check("S5.3 pair-level same-section OR 1.15", pmv("same_section", "OR"), 1.1488, tol = 0.002)
check("S5.3 pair-level same-section z 7.7", pmv("same_section", "z"), 7.66, tol = 0.05)
check("S5.3 pair-level joint cost OR 0.82", pmv("log_joint_cost", "OR"), 0.8228, tol = 0.002)
check("S5.3 pair-level order distance reduces joint adoption",
      pmv("order_distance", "OR") < 1, TRUE)
check("S5.3 the two units of analysis agree in direction",
      gv("peer_OR") > 1 && pmv("same_section", "OR") > 1, TRUE)

#' ## Section 5.4: identification

het <- tbl("paper2_rq4_heterogeneity.csv")
hv <- function(s, col) het[[col]][het$split == s]
check("S5.4 small-firm same-section 0.0300", hv("small_firm", "same_section_coef"), 0.0300, tol = 0.0005)
check("S5.4 large-firm same-section 0.0400", hv("large_firm", "same_section_coef"), 0.0400, tol = 0.0005)
check("S5.4 high joint cost 0.0297", hv("high_joint_cost", "same_section_coef"), 0.0297, tol = 0.0005)
check("S5.4 low joint cost 0.0243", hv("low_joint_cost", "same_section_coef"), 0.0243, tol = 0.0005)

#' The firm-size split runs against the fixed-cost prediction. The manuscript
#' says so explicitly, so the check confirms the direction it reports rather
#' than the direction that was hypothesised.
check("S5.4 firm-size split leans against the fixed-cost prediction",
      hv("small_firm", "same_section_coef") < hv("large_firm", "same_section_coef"), TRUE)

perm <- tbl("paper2_rq4_permutation.csv")
pv <- function(m) perm$value[perm$metric == m]
check("S5.4 observed same-section coefficient 0.0350", pv("observed_coef"), 0.035, tol = 0.0005)
check("S5.4 permutation null mean 0.0000", abs(pv("perm_mean")) < 0.0005, TRUE)
check("S5.4 permutation null SD 0.0025", pv("perm_sd"), 0.0025, tol = 0.0005)
check("S5.4 permutation null maximum 0.0075", pv("perm_max"), 0.0075, tol = 0.0005)
check("S5.4 no permutation draw reaches the observed value", pv("n_ge_observed"), 0)
check("S5.4 permutations run 500", pv("n_permutations"), 500)

plac <- tbl("paper2_rq4_placebo.csv")
lv <- function(t, col) plac[[col]][plac$term == t]
check("S5.4 placebo same-section 0.0337", lv("same_section", "coef"), 0.0337, tol = 0.0005)
check("S5.4 placebo same-section t 6.7", lv("same_section", "t"), 6.68, tol = 0.05)
check("S5.4 placebo related cross-section -0.0017", lv("related_crosssection", "coef"), -0.0017, tol = 0.0005)
check("S5.4 placebo related cross-section t -0.3", lv("related_crosssection", "t"), -0.35, tol = 0.05)
check("S5.4 pairs in the placebo model 168,859", lv("same_section", "n_pairs"), 168859)

#' ## Section 5.5: the bridge to Paper 1
#'
#' The absorbed share is computed against Paper 1's current `lme4` model. The
#' baseline check is the important one: if it stops matching Paper 1's published
#' M5 Center variance, the two papers are no longer using the same model and the
#' bridge claim is void.

port <- mod("paper2_M5_portfolio.json")
p1_m5 <- fromJSON(file.path(paths$outputs, "models", "M5.json"), simplifyVector = FALSE)

#' Paper 1 stores the random-effect standard deviations, not the variances, so
#' the comparison is made on the SD scale and squared for the variance check.
p1_center_sd <- as.numeric(p1_m5$vc_sd_components$CENTER %||% p1_m5$vc_sd_components$center)
check("S5.5 baseline reproduces Paper 1's published M5 center variance",
      port$center_variance$baseline, p1_center_sd^2, tol = 0.002)
check("S5.5 center variance with portfolio 0.180", port$center_variance$with_portfolio, 0.180, tol = 0.002)
check("S5.5 variance absorbed 22.7 percent", port$pct_variance_absorbed, 22.7, tol = 0.3)
check("S5.5 center SD 0.483 to 0.425",
      abs(port$center_sd$baseline - 0.483) < 0.002 &&
        abs(port$center_sd$with_portfolio - 0.425) < 0.002, TRUE)
check("S5.5 report length OR 0.89", port$coefficients$c_report_length$OR, 0.89, tol = 0.01)
check("S5.5 bundle coherence OR 0.79", port$coefficients$c_bundle_coherence$OR, 0.79, tol = 0.01)
check("S5.5 ordering entropy OR 0.96", port$coefficients$c_ordering_entropy$OR, 0.96, tol = 0.01)

cen <- tbl("paper2_rq5_center_portfolio.csv")
check("S5.5 report length spans 3.7 to 10.8",
      abs(min(cen$mean_report_length) - 3.7) < 0.05 &&
        abs(max(cen$mean_report_length) - 10.8) < 0.05, TRUE)
check("S5.5 bundle coherence spans 0.30 to 0.55",
      abs(min(cen$bundle_coherence) - 0.30) < 0.01 &&
        abs(max(cen$bundle_coherence) - 0.55) < 0.01, TRUE)
check("S5.5 ordering entropy spans 0.47 to 0.89",
      abs(min(cen$ordering_entropy) - 0.47) < 0.01 &&
        abs(max(cen$ordering_entropy) - 0.89) < 0.01, TRUE)

#' ## Section 5.6: sensitivity

sens <- tbl("paper2_rq_sensitivity.csv")
check("S5.6 full-history sample 147,503 recommendations",
      sens$n[sens$variant == "full_hist"], 147503)
check("S5.6 bundling lift 33 to 34 points in every variant",
      all(sens$rq3_lift >= 0.33 & sens$rq3_lift <= 0.35), TRUE)
check("S5.6 peer odds ratio between 1.79 and 1.82 in every variant",
      all(sens$rq3_peer_or >= 1.79 & sens$rq3_peer_or <= 1.82), TRUE)
check("S5.6 payback odds ratio below 0.70 in every variant",
      all(sens$or_payback < 0.70), TRUE)
check("S5.6 cost odds ratio below 1 in every variant", all(sens$or_cost < 1), TRUE)

#' Pending outcomes never occur inside the analysis window, so the pending
#' variant is the main sample by construction. Checking it makes that a stated
#' property rather than a coincidence a reader has to notice.
check("S5.6 pending variant is identical to main, as no pending records remain",
      identical(sens$rq3_lift[sens$variant == "pending_N"],
                sens$rq3_lift[sens$variant == "main"]), TRUE)

cat(sprintf("\n%d of %d checks passed.\n", PASS, PASS + FAIL))
if (FAIL > 0) {
  cat("\nFAILURES:\n"); for (f in FAILURES) cat("  -", f, "\n")
  cat("\nFix the manuscript or rerun the pipeline; never edit a number by hand.\n")
  quit(status = 1)
}

narrate(sprintf("All %d claims checked in the manuscript reproduce from the ", PASS),
        "committed artifacts. The sample counts are inherited from Paper 1, so ",
        "they also confirm the two papers still describe the same data, and the ",
        "Section 5.5 baseline check confirms they still use the same model.")

next_step("Rerun after any change to the specification, the sample definition ",
          "or the manuscript text, and add a check for every new number the ",
          "text comes to state.")
