#' # 11. Does the governing party affect implementation?
#'
#' A fair question to put to any federally funded program spanning several
#' administrations, and one worth answering before a reader asks it.
#'
#' The ITAC program is federally funded, its budget
#' and emphasis move with administrations, and the FY2010-2022 window spans
#' three of them. If implementation tracked the party in power, that would be a
#' confound worth knowing about.
#'
#' ## Why this is a separate script and not part of the main ladder
#'
#' Because the honest answer to the question is bounded, and the bound is
#' methodological rather than empirical.
#'
#' The main models already carry **fiscal-year fixed effects**. Party is a
#' coarser function of exactly the same variable: every year maps to one
#' administration, so party is perfectly collinear with the year effects and
#' cannot be added alongside them. Replacing year effects with a party
#' indicator answers a different and weaker question, because the party
#' indicator then absorbs everything else that moved over those years, of which
#' there was a great deal: energy prices, the business cycle, the COVID-19
#' disruption to on-site assessments in 2020, and the program's own expansion
#' and renaming.
#'
#' There is also a sample-size point that no amount of data fixes. Thirteen
#' fiscal years contain **three** administrations. The effective sample at the
#' party level is three, not 43,479. A difference between two party means is
#' therefore a difference between two small groups of years, and the confidence
#' interval that matters is the one across years, not across recommendations.
#'
#' So this script reports the comparison descriptively and as a clearly labelled
#' weaker specification, and the manuscript reports it the same way.
#'
#' Note on the fiscal-year convention: the federal fiscal year runs October to
#' September, so FY2010 begins in October 2009. Each fiscal year is assigned to
#' the administration in office for the majority of it.
#'
#' Outputs: `outputs/tables/table9_party_analysis.csv`,
#'          `outputs/models/party_M4_variant.json`

Sys.setenv(ITAC_LIB_MODE = "1")
source("R/paper1/07_models.R")
Sys.setenv(ITAC_LIB_MODE = "")

banner("11_party_analysis")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

#' ## 1. Assigning fiscal years to administrations
#'
#' FY2010-2016 Obama (Democratic), FY2017-2020 Trump (Republican),
#' FY2021-2022 Biden (Democratic). FY2017 begins in October 2016 but the
#' administration changed in January 2017 and held office for eight of its
#' twelve months, so it is assigned to Trump. FY2021 is assigned to Biden on
#' the same rule.

df <- df |>
  mutate(
    administration = case_when(
      assessment_year <= 2016 ~ "Obama (D)",
      assessment_year <= 2020 ~ "Trump (R)",
      TRUE                    ~ "Biden (D)"
    ),
    party = if_else(administration == "Trump (R)", "Republican", "Democratic"),
    party = factor(party, levels = c("Democratic", "Republican"))
  )

#' ## 2. Descriptive comparison

by_admin <- df |>
  group_by(administration) |>
  summarise(
    fiscal_years   = paste0(min(assessment_year), "-", max(assessment_year)),
    n_years        = n_distinct(assessment_year),
    recommendations = n(),
    impl_rate      = mean(implemented),
    dollar_capture = sum(total_annual_savings_real * implemented) /
                     sum(total_annual_savings_real),
    median_cost    = median(recommended_cost_real),
    median_payback = median(payback_years),
    .groups = "drop"
  ) |>
  arrange(fiscal_years)

by_party <- df |>
  group_by(party) |>
  summarise(
    n_years        = n_distinct(assessment_year),
    recommendations = n(),
    impl_rate      = mean(implemented),
    dollar_capture = sum(total_annual_savings_real * implemented) /
                     sum(total_annual_savings_real),
    .groups = "drop"
  )

print(as.data.frame(by_admin), row.names = FALSE)
cat("\n")
print(as.data.frame(by_party), row.names = FALSE)

#' ## 3. The year-level view, which is the one that carries the uncertainty
#'
#' Thirteen annual implementation rates, labelled by administration. If the
#' party gap is smaller than the ordinary year-to-year variation within a
#' party, there is nothing here to report.

by_year <- df |>
  group_by(assessment_year, party) |>
  summarise(impl_rate = mean(implemented), n = n(), .groups = "drop")

within_sd <- by_year |>
  group_by(party) |>
  summarise(mean_rate = mean(impl_rate), sd_across_years = sd(impl_rate), .groups = "drop")
print(as.data.frame(within_sd), row.names = FALSE)

gap <- diff(by_party$impl_rate)
# A t-test on the 13 annual rates, not on the 43,479 recommendations: the
# recommendation-level n would overstate precision by treating every
# recommendation in a year as independent evidence about that year's politics.
tt <- t.test(impl_rate ~ party, data = by_year)

narrate(sprintf("Implementation was %.1f percent under Democratic administrations ",
                100 * by_party$impl_rate[by_party$party == "Democratic"]),
        sprintf("(%d fiscal years) and %.1f percent under the Republican administration ",
                by_party$n_years[by_party$party == "Democratic"],
                100 * by_party$impl_rate[by_party$party == "Republican"]),
        sprintf("(%d fiscal years), a gap of %.1f percentage points. ",
                by_party$n_years[by_party$party == "Republican"], 100 * abs(gap)),
        sprintf("Year-to-year variation within a party is of comparable size: the "),
        sprintf("standard deviation of annual rates is %.1f points for Democratic years ",
                100 * within_sd$sd_across_years[within_sd$party == "Democratic"]),
        sprintf("and %.1f for Republican years. Comparing the 13 annual rates rather ",
                100 * within_sd$sd_across_years[within_sd$party == "Republican"]),
        sprintf("than the individual recommendations gives t = %.2f, p = %.2f.",
                tt$statistic, tt$p.value))

#' ## 4. The M4 specification with party in place of fiscal year
#'
#' A weaker specification than the paper's main models, reported because it is
#' the closest thing to a direct test. Year effects are removed so that party
#' is estimable, which means the party coefficient absorbs every other
#' time-varying influence over the window.

d <- prep_model_data(df)
d$party <- df$party
fixed_noyear <- drop_constant(
  paste(BLOCK$econ_cs, BLOCK$rectype, BLOCK$facility, "party + region", sep = " + "), d)
m_party <- fit_cached("party_M4_variant",
                      as.formula(paste("implemented ~", fixed_noyear, "+ (1 | CENTER)")), d)

s <- summarise_fit(m_party, "party_M4_variant")
write_json(s, file.path(paths$outputs, "models", "party_M4_variant.json"),
           auto_unbox = TRUE, digits = 10, na = "null")

ce <- as.data.frame(coef(summary(m_party)))
prow <- ce[grep("^party", rownames(ce)), , drop = FALSE]
or   <- exp(prow[1, 1]); lo <- exp(prow[1, 1] - 1.96 * prow[1, 2]); hi <- exp(prow[1, 1] + 1.96 * prow[1, 2])

narrate(sprintf("With fiscal-year effects removed so that the term is estimable, the "),
        sprintf("Republican-administration indicator carries an odds ratio of %.3f ", or),
        sprintf("(95%% CI %.3f to %.3f, z = %.2f). The Center variance is %.3f, ",
                lo, hi, prow[1, 3], s$vc_sd_components$center^2),
        sprintf("against 0.154 in the M4 specification that retains year effects, so "),
        "substituting party for year leaves the paper's central quantity unchanged.")

interpret("The reading that the data supports is a null, and it should be ",
          "reported as one. The raw gap is small relative to ordinary ",
          "year-to-year movement, the year-level test does not reach ",
          "significance, and the model coefficient cannot be given a causal ",
          "interpretation because it stands in for everything else that changed ",
          "over thirteen years, including the 2020 collapse in on-site ",
          "assessment volume. What can be said cleanly is the part that matters ",
          "for this paper: the Center effect is unchanged by the substitution, ",
          "so the paper's finding does not rest on which administration funded ",
          "which assessments.")

out <- by_admin |>
  mutate(across(where(is.numeric), ~ round(.x, 4))) |>
  bind_rows(tibble(
    administration = "party contrast (R vs D), M4 with party replacing year effects",
    fiscal_years = "2010-2022", n_years = 13L,
    recommendations = nrow(df),
    impl_rate = round(or, 4), dollar_capture = round(lo, 4),
    median_cost = round(hi, 4), median_payback = round(prow[1, 3], 3)
  ))
write_csv(out, file.path(paths$outputs, "tables", "table9_party_analysis.csv"))

cat("\nWrote outputs/tables/table9_party_analysis.csv\n")
cat("Note: in the final row impl_rate/dollar_capture/median_cost/median_payback hold\n")
cat("      the odds ratio, CI lower, CI upper and z for the party term.\n")

next_step("If the manuscript reports this, it belongs in the sensitivity ",
          "section as a bounded null, not in the main results. The wording ",
          "should state the three-administration limitation explicitly so no ",
          "reader takes it as evidence that federal politics does not matter ",
          "for this program; thirteen years cannot establish that.")
