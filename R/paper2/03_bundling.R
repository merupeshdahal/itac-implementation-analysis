#' # 3. Do measures travel together (RQ3)
#'
#' Section 02 treated each recommendation as a separate decision and found the
#' menu does not dilute. This asks the sharper question: are the decisions
#' actually independent, or does implementing one measure make its technological
#' neighbours more likely?
#'
#' The test is a peer effect inside the report. For every recommendation that
#' has at least one sibling in the same ARC section, does the fate of that
#' sibling predict its own?
#'
#' The obvious objection is that some firms implement more of everything, so
#' peers would look correlated even with no technological link. That is why the
#' model carries the report's own implementation rate computed with the
#' recommendation itself removed: the peer effect has to survive conditioning on
#' how implementation-prone the firm was.
#'
#' Outputs: outputs/tables/paper2_rq3_bundling.csv
#'          outputs/tables/paper2_rq3_peer_model.csv
#'          outputs/tables/paper2_rq3_pair_model.csv
#'          outputs/models/paper2_rq3_peer.json
#'          outputs/models/paper2_rq3_pair.json

source("R/paper2/00_config.R")
library(jsonlite)

banner("p2_03_bundling")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

#' ## 1. The raw peer lift
#'
#' `peer_impl_count` deliberately subtracts the recommendation's own outcome
#' from its section total. Without that subtraction a measure would count as its
#' own peer and the effect would be mechanical rather than behavioural.

bundle <- df |>
  group_by(assessment_id, arc_section) |>
  mutate(section_impl_count = sum(implemented),
         section_total = n()) |>
  ungroup() |>
  mutate(has_same_section_peer = as.integer(section_total > 1),
         peer_impl_count = section_impl_count - implemented,
         peer_total = section_total - 1,
         any_peer_implemented = as.integer(peer_impl_count > 0))

wp <- bundle |> filter(has_same_section_peer == 1)

rate_no_peer <- mean(wp$implemented[wp$any_peer_implemented == 0])
rate_peer    <- mean(wp$implemented[wp$any_peer_implemented == 1])
lift         <- rate_peer - rate_no_peer

cat(sprintf("\nrecommendations with a same-section peer: %s\n",
            format(nrow(wp), big.mark = ",")))
cat(sprintf("own implementation, no peer implemented : %.3f\n", rate_no_peer))
cat(sprintf("own implementation, a peer implemented  : %.3f\n", rate_peer))
cat(sprintf("raw lift                                : %.3f\n", lift))

#' ## 2. Surviving the firm
#'
#' The report's own rate, excluding the recommendation under consideration, is
#' the control that matters. If bundling were only "some firms say yes a lot",
#' this variable would absorb the peer effect entirely.

#' The leave-one-out rate is computed over the **whole report**, not over the
#' subset of recommendations that happen to have a same-section peer. That
#' distinction turned out to matter a great deal, and it is the reason this
#' script's numbers differ from the Python implementation's; see
#' `docs/PAPER_2_PYTHON_TO_R.md`.

report_totals <- df |>
  group_by(assessment_id) |>
  summarise(report_n = n(), report_impl = sum(implemented), .groups = "drop")

wp <- wp |>
  left_join(report_totals, by = "assessment_id") |>
  filter(report_n > 1) |>
  mutate(assess_rate_excl_self = (report_impl - implemented) / (report_n - 1))

PRED <- c("any_peer_implemented", "assess_rate_excl_self",
          "log_cost", "log_savings", "log_payback")

bm <- wp |> filter(if_all(all_of(PRED), is.finite))

fit <- glm(implemented ~ any_peer_implemented + assess_rate_excl_self +
             log_cost + log_savings + log_payback,
           family = binomial(), data = bm)

#' Standard errors clustered on the assessment: peers within a report are the
#' correlated unit, so treating recommendations as independent would overstate
#' the precision of exactly the coefficient of interest.
ct <- coeftest(fit, vcov. = vcovCL(fit, cluster = bm$assessment_id))

pair_tbl <- tibble(term = rownames(ct),
                   coef = round(ct[, 1], 4), se = round(ct[, 2], 4),
                   z = round(ct[, 3], 4), p = round(ct[, 4], 6),
                   OR = round(exp(ct[, 1]), 4))
write_csv(pair_tbl, p2_table("paper2_rq3_peer_model.csv"))
cat("\nRQ3, bundling logit with the firm's own rate controlled:\n")
print(as.data.frame(pair_tbl), row.names = FALSE)

peer <- pair_tbl |> filter(term == "any_peer_implemented")

rq3 <- tibble(
  metric = c("rate_no_peer_impl", "rate_peer_impl", "lift",
             "n_with_peers", "peer_coef", "peer_se", "peer_z", "peer_OR"),
  value = c(round(rate_no_peer, 4), round(rate_peer, 4), round(lift, 4),
            nrow(wp), peer$coef, peer$se, peer$z, peer$OR)
)
write_csv(rq3, p2_table("paper2_rq3_bundling.csv"))

write_json(list(
  model = "bundling_logit_clustered",
  n_obs = nrow(bm),
  n_assessments = n_distinct(bm$assessment_id),
  raw_lift = list(rate_no_peer = round(rate_no_peer, 4),
                  rate_peer = round(rate_peer, 4), lift = round(lift, 4)),
  coefficients = setNames(lapply(seq_len(nrow(pair_tbl)), function(i)
    list(coef = pair_tbl$coef[i], se = pair_tbl$se[i], z = pair_tbl$z[i],
         p = pair_tbl$p[i], OR = pair_tbl$OR[i])), pair_tbl$term)
), p2_model("paper2_rq3_peer.json"), auto_unbox = TRUE, pretty = TRUE)

narrate(sprintf("A recommendation whose same-section sibling was implemented is itself "),
        sprintf("implemented %.1f percent of the time, against %.1f percent when no ",
                100 * rate_peer, 100 * rate_no_peer),
        sprintf("sibling was, a raw gap of %.0f percentage points. Conditioning on the ",
                100 * lift),
        sprintf("report's own implementation rate, the peer indicator still carries an "),
        sprintf("odds ratio of %.2f (z = %.1f).", peer$OR, peer$z))

interpret("The firm's general willingness to implement does not explain the ",
          "pattern. Two measures in the same technological section are adopted ",
          "together more often than a firm-level propensity predicts, which is ",
          "what complementarity looks like in this data. What it cannot yet ",
          "distinguish is a shared fixed cost from a shared shock to that ",
          "system, and script 04 is where that distinction is tested.")

next_step("Script 04 applies the identification pressure: heterogeneity where ",
          "joint fixed costs should bind, and cross-section placebo pairs that ",
          "should show nothing.")

#' ## 3. The same fact from the pair's side
#'
#' The peer model above is a recommendation-level view: does my sibling's fate
#' predict mine. The pair is the other natural unit: take two recommendations
#' that appeared in the same report and ask whether both were implemented.
#'
#' It is worth reporting both because they fail differently. The
#' recommendation-level model needs a control for firm propensity and is only as
#' good as that control, which is exactly where the Python implementation went
#' wrong. The pair-level model carries the joint economics of the two measures
#' directly and does not depend on that control at all. Agreement between them
#' is therefore informative rather than redundant.

pm <- pairs_dat <- read_csv(file.path(paths$processed, "paper2_pairs.csv"),
                            show_col_types = FALSE, guess_max = 100000) |>
  mutate(log_joint_cost = log1p(joint_cost),
         log_joint_savings = log1p(joint_savings)) |>
  filter(if_all(c(same_section, log_joint_cost, log_joint_savings, order_distance),
                is.finite))

pair_fit <- glm(both_implemented ~ same_section + log_joint_cost +
                  log_joint_savings + order_distance,
                family = binomial(), data = pm)
pct <- coeftest(pair_fit, vcov. = vcovCL(pair_fit, cluster = pm$assessment_id))

pairmod <- tibble(term = rownames(pct),
                  coef = round(pct[, 1], 4), se = round(pct[, 2], 4),
                  z = round(pct[, 3], 4), p = round(pct[, 4], 6),
                  OR = round(exp(pct[, 1]), 4))
write_csv(pairmod, p2_table("paper2_rq3_pair_model.csv"))
cat("\nRQ3, pair-level model of joint implementation:\n")
print(as.data.frame(pairmod), row.names = FALSE)

write_json(list(
  model = "pair_logit_both_implemented",
  n_pairs = nrow(pm),
  n_assessments = n_distinct(pm$assessment_id),
  coefficients = setNames(lapply(seq_len(nrow(pairmod)), function(i)
    list(coef = pairmod$coef[i], se = pairmod$se[i], z = pairmod$z[i],
         p = pairmod$p[i], OR = pairmod$OR[i])), pairmod$term)
), p2_model("paper2_rq3_pair.json"), auto_unbox = TRUE, pretty = TRUE)

ss <- pairmod |> filter(term == "same_section")
jc <- pairmod |> filter(term == "log_joint_cost")
od <- pairmod |> filter(term == "order_distance")

narrate(sprintf("Taking the pair as the unit, two recommendations from the same ARC "),
        sprintf("section are jointly implemented at an odds ratio of %.2f (z = %.1f). ",
                ss$OR, ss$z),
        sprintf("Joint cost deters joint adoption (OR %.2f per log unit) and ", jc$OR),
        sprintf("distance between the two in the report reduces it slightly (OR %.2f).",
                od$OR))

interpret("Two units of analysis, two different sets of assumptions, one ",
          "answer. The pair-level estimate is the smaller of the two because it ",
          "asks a harder question, whether both were implemented rather than ",
          "whether one predicts the other, but it points the same way and does ",
          "not lean on a propensity control at all.")
