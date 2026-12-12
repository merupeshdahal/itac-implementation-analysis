#' # 5. Does report construction explain the Center effect (RQ5)
#'
#' This is the bridge back to Paper 1, and the claim a referee who has read both
#' papers will check first.
#'
#' Paper 1 established that Centers differ persistently in implementation after
#' every observable control. It could not say why. This script asks whether part
#' of that difference travels through something observable in the reports
#' themselves: how long they are, how concentrated they are by technology, and
#' whether the Center orders them by a consistent convention.
#'
#' Three Center-level covariates, all computed from report structure alone and
#' none from outcomes:
#'
#' - **mean report length**, recommendations per assessment
#' - **bundle coherence**, the mean per-report Herfindahl of ARC section shares,
#'   so a report concentrated in one system scores high
#' - **ordering entropy**, the normalised Shannon entropy of which section comes
#'   first across a Center's reports, so a Center that always leads with the same
#'   system scores low
#'
#' The quantity of interest is how much of Paper 1's Center variance these
#' absorb.
#'
#' ## Why this had to be recomputed
#'
#' The Python implementation compared against Paper 1's M5 **as estimated by
#' variational Bayes**, and reported that the covariates absorbed 23.4 percent
#' of the Center variance. Paper 1 has since been re-estimated by maximum
#' likelihood in `lme4`, because mean-field variational methods understate
#' variance components and a variance component is Paper 1's headline quantity.
#' The baseline therefore moved, and a share computed against the old baseline
#' cannot be carried forward. It is recomputed here against the M5 that Paper 1
#' actually reports.
#'
#' Outputs: outputs/tables/paper2_rq5_center_portfolio.csv
#'          outputs/tables/paper2_rq5_variance_absorption.csv
#'          outputs/models/paper2_M5_portfolio.json

source("R/paper2/00_config.R")
library(jsonlite)

#' Paper 1's model machinery is reused rather than restated, so the
#' specification is identical by construction and not by transcription.
Sys.setenv(ITAC_LIB_MODE = "1")
source("R/paper1/07_models.R")

banner("p2_05_center_portfolio")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

#' ## 1. The three portfolio covariates

herfindahl <- function(x) {
  p <- prop.table(table(x))
  sum(p^2)
}
norm_entropy <- function(x) {
  p <- prop.table(table(x))
  k <- length(p)
  if (k <= 1) return(0)
  as.numeric(-sum(p * log(p)) / log(k))
}

rep_tab <- df |>
  group_by(assessment_id) |>
  summarise(center = first(CENTER),
            n_recs = n(),
            coherence = herfindahl(arc_section),
            .groups = "drop")

first_pos <- df |>
  arrange(rec_order) |>
  group_by(assessment_id) |>
  summarise(center = first(CENTER), first_section = first(arc_section), .groups = "drop")

center_tab <- rep_tab |>
  group_by(center) |>
  summarise(mean_report_length = mean(n_recs),
            bundle_coherence = mean(coherence),
            n_assessments = n(),
            .groups = "drop") |>
  left_join(first_pos |>
              group_by(center) |>
              summarise(ordering_entropy = norm_entropy(first_section), .groups = "drop"),
            by = "center")

write_csv(center_tab |> mutate(across(where(is.numeric), ~ round(.x, 4))),
          p2_table("paper2_rq5_center_portfolio.csv"))

cat("\nCenter portfolio styles, across the 37 Centers:\n")
print(as.data.frame(center_tab |>
  summarise(across(c(mean_report_length, bundle_coherence, ordering_entropy),
                   list(min = min, median = median, max = max))) |>
  mutate(across(everything(), ~ round(.x, 3)))), row.names = FALSE)

narrate(sprintf("Centers build visibly different reports. Mean report length runs from "),
        sprintf("%.1f to %.1f recommendations, bundle coherence from %.2f to %.2f, and ",
                min(center_tab$mean_report_length), max(center_tab$mean_report_length),
                min(center_tab$bundle_coherence), max(center_tab$bundle_coherence)),
        sprintf("ordering entropy from %.2f to %.2f.",
                min(center_tab$ordering_entropy), max(center_tab$ordering_entropy)))

#' ## 2. Paper 1's M5, and M5 with the portfolio covariates added
#'
#' The baseline is refit here rather than read from Paper 1's stored JSON, so
#' that both models come from the same data in the same session and the
#' comparison cannot be contaminated by a stale artifact.

d <- prep_model_data(df) |>
  left_join(center_tab |>
              transmute(CENTER = center,
                        c_report_length = mean_report_length,
                        c_bundle_coherence = bundle_coherence,
                        c_ordering_entropy = ordering_entropy),
            by = "CENTER") |>
  mutate(across(c(c_report_length, c_bundle_coherence, c_ordering_entropy), zscore))

base_rhs <- rhs("econ_cs", "rectype", "facility", "timegeo")
port_rhs <- paste(base_rhs, "+ c_report_length + c_bundle_coherence + c_ordering_entropy")

fit_one <- function(rhs_str, label) {
  f <- as.formula(paste("implemented ~", rhs_str,
                        "+ (1 | CENTER) + (1 | assessment_id)"))
  fit_cached(label, f, d)
}

m5_base <- fit_one(base_rhs, "p2_M5_baseline")
m5_port <- fit_one(port_rhs, "p2_M5_portfolio")

vc <- function(m, grp) as.numeric(lme4::VarCorr(m)[[grp]][1])

var_base <- vc(m5_base, "CENTER")
var_port <- vc(m5_port, "CENTER")
sd_base  <- sqrt(var_base)
sd_port  <- sqrt(var_port)

absorbed_var <- 100 * (var_base - var_port) / var_base
absorbed_sd  <- 100 * (sd_base - sd_port) / sd_base

absorption <- tibble(
  quantity = c("center_variance_baseline", "center_variance_with_portfolio",
               "center_sd_baseline", "center_sd_with_portfolio",
               "pct_variance_absorbed", "pct_sd_absorbed",
               "mor_baseline", "mor_with_portfolio"),
  value = round(c(var_base, var_port, sd_base, sd_port,
                  absorbed_var, absorbed_sd,
                  mor_from_var(var_base), mor_from_var(var_port)), 4)
)
write_csv(absorption, p2_table("paper2_rq5_variance_absorption.csv"))
cat("\nRQ5, variance absorption:\n")
print(as.data.frame(absorption), row.names = FALSE)

#' The covariate effects themselves are worth reporting: which way does each
#' style push implementation?
fe <- summary(m5_port)$coefficients
port_terms <- c("c_report_length", "c_bundle_coherence", "c_ordering_entropy")
port_fe <- tibble(
  term = port_terms,
  coef = round(fe[port_terms, "Estimate"], 4),
  se   = round(fe[port_terms, "Std. Error"], 4),
  z    = round(fe[port_terms, "z value"], 3),
  p    = round(fe[port_terms, "Pr(>|z|)"], 6),
  OR   = round(exp(fe[port_terms, "Estimate"]), 4)
)
cat("\nPortfolio covariates, odds ratios per standard deviation:\n")
print(as.data.frame(port_fe), row.names = FALSE)

write_json(list(
  model = "M5_plus_center_portfolio",
  note = paste("Baseline refit in this session with lme4, not read from",
               "Paper 1's stored M5. The Python implementation compared against",
               "a variational Bayes baseline and is not comparable."),
  n_obs = nrow(d),
  center_variance = list(baseline = round(var_base, 4), with_portfolio = round(var_port, 4)),
  center_sd = list(baseline = round(sd_base, 4), with_portfolio = round(sd_port, 4)),
  pct_variance_absorbed = round(absorbed_var, 2),
  pct_sd_absorbed = round(absorbed_sd, 2),
  coefficients = setNames(lapply(seq_len(nrow(port_fe)), function(i)
    list(coef = port_fe$coef[i], se = port_fe$se[i], z = port_fe$z[i],
         p = port_fe$p[i], OR = port_fe$OR[i])), port_fe$term)
), p2_model("paper2_M5_portfolio.json"), auto_unbox = TRUE, pretty = TRUE)

narrate(sprintf("Entering the three report-construction covariates into Paper 1's full "),
        sprintf("model reduces the Center variance from %.3f to %.3f, which is %.1f ",
                var_base, var_port, absorbed_var),
        sprintf("percent of it, and the Center random-effect standard deviation from "),
        sprintf("%.3f to %.3f.", sd_base, sd_port))

interpret("This is the bridge the two papers share. A measurable part of the ",
          "Center effect Paper 1 documented travels through how Centers build ",
          "reports, which is the part a program could most directly ",
          "standardise. The rest does not, and remains unexplained by anything ",
          "observable in the public record.")

next_step("Script 06 repeats the main results across the sensitivity ladder. ",
          "Every number this script produced must also be added to ",
          "R/paper2/10_validate.R, and Section 5.5 of the manuscript rewritten ",
          "around it: the previously reported 23.4 percent was computed against ",
          "the superseded variational Bayes baseline.")
