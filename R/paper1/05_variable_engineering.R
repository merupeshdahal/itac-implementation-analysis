#' # 05. Variable engineering: turning the merged records into an analysis dataset
#'
#' Script 04 left us with 43,479 recommendations that survived the sample cuts.
#' They are not yet analysable. Dollars from 2010 and dollars from 2022 are not
#' the same dollars, some fields are missing, the cost and savings
#' distributions are severely right-skewed, and a handful of records are large
#' enough to move a mean on their own.
#'
#' This script settles four questions, in this order, and each one is a
#' decision that could have gone differently:
#'
#' 1. How do we make dollars comparable across thirteen fiscal years?
#' 2. What do we do about missing values, given that dropping rows would cost
#'    us a large share of the sample?
#' 3. What functional form do the economic variables enter in?
#' 4. What do we do about extreme observations?
#'
#' Output: `processed_data/analysis_recommendation_level.csv`, the dataset
#' every later script reads, plus `center_summary.csv` and the three audit logs.
#'
#' The written schema is fixed. Column names and order are what the committed
#' artifacts and the Paper 2 and Paper 3 scripts expect, so SUPERID, CENTER,
#' STATE and SIC keep their uppercase raw-database spelling while everything
#' derived is lowercase. Do not reorder or rename without checking those
#' consumers.

source("R/paper1/00_config.R")

banner("05_variable_engineering")

final <- readRDS(file.path(paths$cache, sfx("merged_pre_engineering", "rds")))

#' ## 1. Making dollars comparable
#'
#' A 5,000 dollar project recommended in 2010 is a larger commitment than a
#' 5,000 dollar project recommended in 2022. Comparing centers across a
#' thirteen-year window without adjusting would let inflation masquerade as a
#' cost effect, and would penalise centers whose caseload happens to sit later
#' in the window.
#'
#' We deflate to real 2024 dollars with the CPI-U annual average. The source
#' and the reasoning behind that particular index are documented at the CPI
#' block in `00_config.R`.
#'
#' Note what is *not* deflated: payback. Payback is a ratio of two quantities
#' in the same year's dollars, so the deflator cancels. It is computed from
#' nominal cost and nominal savings in script 03 and carried through unchanged.

final <- final |>
  mutate(
    f = cpi_factor(assessment_year),
    recommended_cost_real     = recommended_cost_nom * f,
    total_annual_savings_real = round(total_annual_savings_nom * f, 2)
  ) |>
  select(-f, -recommended_cost_nom, -total_annual_savings_nom)

infl <- range(cpi_factor(WINDOW_MIN:WINDOW_MAX))
narrate(sprintf("Deflating FY%d-%d to 2024 dollars applies factors from %.2f ",
                WINDOW_MIN, WINDOW_MAX, infl[1]),
        sprintf("(latest year) to %.2f (earliest year), so the earliest ", infl[2]),
        sprintf("recommendations are marked up by %.0f percent relative to their ",
                100 * (infl[2] - 1)),
        "recorded value. That is large enough that leaving it out would have ",
        "mattered.")

#' ## 2. Missing values: impute and flag, do not drop
#'
#' The tempting move is to drop incomplete rows. We do not, for a specific
#' reason: recommended cost is unknown for about one recommendation in ten, and
#' those are unlikely to be missing at random. A center that omits a cost
#' estimate may be writing a different kind of recommendation. Dropping them
#' would silently change the composition of each center's caseload, which is
#' precisely the comparison the paper is making.
#'
#' So every continuous predictor is median-imputed and a `*_missing` flag is
#' retained and entered into the models. The flag lets the model estimate
#' whatever the fact of missingness is worth, instead of us assuming it is
#' worth nothing.
#'
#' `energy_cost` and `waste_cost` are sums over per-stream cost columns, so an
#' all-missing facility sums to zero rather than to NA. Their flags are
#' therefore always zero. They are written anyway to keep the schema stable.

facility_cols <- c("sales", "employees", "plant_area", "prod_hours",
                   "energy_cost", "waste_cost", "recc_count")
cont_cols <- c(facility_cols, "recommended_cost_real", "payback_years")

medians <- setNames(numeric(length(cont_cols)), cont_cols)
miss_counts <- setNames(integer(length(cont_cols)), cont_cols)

for (col in cont_cols) {
  imp <- impute_median(final[[col]])
  medians[[col]]     <- imp$median
  miss_counts[[col]] <- sum(imp$flag)
  # recommended cost and payback already carry their own flags from script 03
  if (col %in% facility_cols) final[[paste0(col, "_missing")]] <- imp$flag
  final[[col]] <- imp$value
}

n0 <- nrow(final)
narrate(sprintf("None of the seven facility fields is missing on a single one of the "),
        sprintf("%s rows: sales, employees, plant area, production hours, energy ",
                format(n0, big.mark = ",")),
        "cost, waste cost and recommendation count are all complete for ",
        sprintf("FY%d-%d. All the missingness is on the recommendation side. ",
                WINDOW_MIN, WINDOW_MAX),
        sprintf("Recommended cost is unknown for %.1f percent of recommendations ",
                100 * mean(final$rec_cost_missing)),
        sprintf("and payback is uncomputable for %.1f percent. Imputing rather than ",
                100 * mean(final$payback_missing)),
        sprintf("dropping kept roughly %.0f percent of the sample that would ",
                100 * mean(final$rec_cost_missing)),
        "otherwise have been discarded.")

interpret("The facility fields being complete is a real finding, not a",
          "formality. It means the three facility missing-flags carry no",
          "information in this window, which script 07 detects and acts on.",
          "It also means the imputation that matters is entirely on the",
          "recommendation side: cost and payback. Those two are where a",
          "reader should push back, and where the flags earn their place in",
          "the model.")

#' ## 3. Functional form: why logs
#'
#' Recommended costs run from tens of dollars to millions. On a raw scale a
#' single seven-figure project would dominate the fit, and a coefficient would
#' have to mean "the effect of one more dollar", which is not a quantity anyone
#' has an intuition about and not one that is constant across the range.
#'
#' `log1p` rather than `log` because zero is a legitimate value here: a
#' no-cost recommendation is a real thing in this database. `pmax(x, 0)` guards
#' against any negative value surviving from the raw records.
#'
#' Logs are taken *after* imputation and *after* rounding, so the logged value
#' is always the logarithm of the number actually written to the CSV. That
#' ordering is deliberate; reversing it would put values in the dataset whose
#' logs do not reproduce.

final <- final |>
  mutate(
    recommended_cost_real     = round(recommended_cost_real, 2),
    total_annual_savings_real = round(total_annual_savings_real, 2),
    payback_years             = round(payback_years, 4),
    log_cost        = round(log1p(pmax(recommended_cost_real, 0)), 6),
    log_savings     = round(log1p(pmax(total_annual_savings_real, 0)), 6),
    log_payback     = round(log1p(pmax(payback_years, 0)), 6),
    log_sales       = round(log1p(pmax(sales, 0)), 6),
    log_employees   = round(log1p(pmax(employees, 0)), 6),
    log_plant_area  = round(log1p(pmax(plant_area, 0)), 6),
    log_energy_cost = round(log1p(pmax(energy_cost, 0)), 6)
  )

narrate(sprintf("Recommended cost spans $%s to $%s with a median of $%s. ",
                format(round(min(final$recommended_cost_real)), big.mark = ","),
                format(round(max(final$recommended_cost_real)), big.mark = ","),
                format(round(median(final$recommended_cost_real)), big.mark = ",")),
        sprintf("The mean is %.1f times the median. Skewness that severe is why ",
                mean(final$recommended_cost_real) / median(final$recommended_cost_real)),
        "every dollar variable enters the models in logs.")

#' ## 4. Extreme observations: flag, do not delete
#'
#' We mark the top one percent on cost, savings or payback and keep every row.
#' Deleting them would be a substantive decision about which projects count,
#' made by us rather than by the model, and the largest projects are exactly
#' the ones a program evaluator cares about most.
#'
#' The flag exists so that script 09 can refit without them and show whether
#' anything depended on them. That is the honest form of this check: not
#' quietly removing inconvenient records, but reporting the answer with and
#' without.
#'
#' The threshold uses the inverse-ECDF rule pinned in `pct_threshold()` rather
#' than R's interpolating default, so the cut point is an observed value.

thr <- c(
  recommended_cost_real     = pct_threshold(final$recommended_cost_real, 0.99),
  total_annual_savings_real = pct_threshold(final$total_annual_savings_real, 0.99),
  payback_years             = pct_threshold(final$payback_years, 0.99)
)
outlier_counts <- sapply(names(thr), function(c) sum(final[[c]] > thr[[c]], na.rm = TRUE))
final <- final |>
  mutate(outlier_top1pct = as.integer(
    recommended_cost_real     > thr[["recommended_cost_real"]] |
    total_annual_savings_real > thr[["total_annual_savings_real"]] |
    payback_years             > thr[["payback_years"]]))

narrate(sprintf("%.1f percent of rows are flagged on at least one of the three ",
                100 * mean(final$outlier_top1pct)),
        "variables, above one percent because the three tails only partly ",
        sprintf("overlap. The cut points are $%s in cost, $%s in annual savings ",
                format(round(thr[["recommended_cost_real"]]), big.mark = ","),
                format(round(thr[["total_annual_savings_real"]]), big.mark = ",")),
        sprintf("and %.1f years of payback.", thr[["payback_years"]]))

# == write the analysis dataset in the fixed schema ======================
out <- final |>
  transmute(
    SUPERID = superid, assessment_id, CENTER = center, implemented, assessment_year,
    rec_order, appcode, arc_code, arc_type, arc_section, arc_group,
    primary_resource, rebate_flag, incremental_flag,
    recommended_cost_real, total_annual_savings_real, payback_years,
    rec_cost_missing, savings_missing, payback_missing,
    STATE = state, region, sector_group, sector_name, SIC = sic,
    sales, employees, plant_area, prod_hours, energy_cost, waste_cost, recc_count,
    center_age_at_assessment, center_prior_assessments,
    sales_missing, employees_missing, plant_area_missing, prod_hours_missing,
    energy_cost_missing, waste_cost_missing, recc_count_missing,
    log_cost, log_savings, log_payback, log_sales, log_employees,
    log_plant_area, log_energy_cost, outlier_top1pct
  )

write_csv(out, file.path(paths$processed, sfx("analysis_recommendation_level", "csv")))
saveRDS(out, file.path(paths$cache, sfx("analysis_recommendation_level", "rds")))

#' ## 5. First look at the outcome we are going to model
#'
#' Before any modelling, the center summary gives the crude picture: how often
#' each center's recommendations get implemented, and how much of the dollar
#' value each center converts. This is the raw material for RQ1 and RQ4.
#'
#' Note that `n_implemented` deliberately does not reuse the name
#' `implemented`. `summarise()` evaluates its arguments in order and later ones
#' see the earlier results, so naming the count `implemented` would feed the
#' group total into every rate computed below it, silently and without error.
#' The distinct name is what prevents that.

center_summary <- out |>
  group_by(center = CENTER) |>
  summarise(
    recommendations          = n(),
    n_implemented            = sum(implemented),
    raw_impl_rate            = round(mean(implemented), 4),
    recommended_dollars_real = round(sum(total_annual_savings_real), 0),
    implemented_dollars_real = round(sum(total_annual_savings_real * implemented), 0),
    dollar_capture_rate      = round(sum(total_annual_savings_real * implemented) /
                                     sum(total_annual_savings_real), 4),
    median_payback           = round(median(payback_years), 2),
    median_cost              = round(median(recommended_cost_real), 0),
    median_savings           = round(median(total_annual_savings_real), 0),
    .groups = "drop"
  ) |>
  rename(implemented = n_implemented) |>
  arrange(desc(recommendations))
write_csv(center_summary, file.path(paths$processed, sfx("center_summary", "csv")))

# == audit logs ==========================================================
n <- nrow(out)
n_assess <- n_distinct(out$assessment_id)
n_center <- n_distinct(out$CENTER)
impl <- sum(out$implemented)
waterfall <- read_csv(
  if (OUT_SUFFIX == "") file.path(paths$outputs, "tables", "table1_sample_construction.csv")
  else file.path(paths$outputs, "tables", sfx("sample_construction", "csv")),
  show_col_types = FALSE)

writeLines(c(
  "# Data audit log",
  "",
  sprintf("Source: `%s` (downloaded 2026-05-12). Built by R/paper1 (lme4 pipeline).", paths$db),
  "",
  "## Sample construction",
  "",
  "| Step | Records | Removed |",
  "|---|---|---|",
  sprintf("| %s | %s | %s |", waterfall$step,
          format(waterfall$records_remaining, big.mark = ",", trim = TRUE),
          ifelse(is.na(waterfall$records_removed), "-",
                 format(waterfall$records_removed, big.mark = ",", trim = TRUE))),
  "",
  sprintf("Final sample: %s recommendations, %s assessments, %d centers.",
          format(n, big.mark = ","), format(n_assess, big.mark = ","), n_center),
  sprintf("Final implementation rate: %.1f%% (%s of %s).",
          100 * impl / n, format(impl, big.mark = ","), format(n, big.mark = ","))
), file.path(paths$logs, sfx("data_audit_log", "md")))

writeLines(c(
  "# Missingness report (final analytical sample)",
  "",
  sprintf("N = %s recommendations.", format(n, big.mark = ",")),
  "",
  "Continuous facility predictors are median-imputed with a `*_missing` flag retained;",
  "no row is dropped for missingness.",
  "",
  "| Variable | Missing | % |",
  "|---|---|---|",
  sprintf("| %s | %s | %.1f%% |", facility_cols,
          format(miss_counts[facility_cols], big.mark = ",", trim = TRUE),
          100 * miss_counts[facility_cols] / n),
  sprintf("| payback_years (computed, then imputed) | %s | %.1f%% |",
          format(sum(out$payback_missing), big.mark = ","),
          100 * mean(out$payback_missing)),
  sprintf("| recommended_cost (both parts missing) | %s | %.1f%% |",
          format(sum(out$rec_cost_missing), big.mark = ","),
          100 * mean(out$rec_cost_missing)),
  sprintf("| total_annual_savings (all parts missing) | %s | %.1f%% |",
          format(sum(out$savings_missing), big.mark = ","),
          100 * mean(out$savings_missing))
), file.path(paths$logs, sfx("missingness_report", "md")))

writeLines(c(
  "# Outlier report (final analytical sample)",
  "",
  "Top 1 percent flagged, not deleted; the models use log transforms. Threshold is",
  "the 99th percentile in real 2024 dollars or years, by the inverse-ECDF rule.",
  "",
  "| Variable | 99th pct threshold | Flagged |",
  "|---|---|---|",
  sprintf("| %s | %s | %s |", names(thr),
          format(round(thr), big.mark = ",", trim = TRUE),
          format(outlier_counts, big.mark = ",", trim = TRUE)),
  "",
  sprintf("Rows flagged on at least one variable: %s (%.1f%%).",
          format(sum(out$outlier_top1pct), big.mark = ","),
          100 * mean(out$outlier_top1pct))
), file.path(paths$logs, sfx("outlier_report", "md")))

capture <- sum(out$total_annual_savings_real * out$implemented) /
           sum(out$total_annual_savings_real)

narrate(sprintf("The analysis dataset holds %s recommendations from %s assessments ",
                format(n, big.mark = ","), format(n_assess, big.mark = ",")),
        sprintf("across %d centers. %.1f percent were implemented, but only ",
                n_center, 100 * impl / n),
        sprintf("%.1f percent of the recommended dollars were captured. Across ",
                100 * capture),
        sprintf("centers the raw implementation rate runs from %.1f to %.1f percent, ",
                100 * min(center_summary$raw_impl_rate),
                100 * max(center_summary$raw_impl_rate)),
        sprintf("median %.1f.", 100 * median(center_summary$raw_impl_rate)))

interpret("Two things are already visible before a single model is fitted. The",
          "spread across centers is roughly forty percentage points wide, far",
          "more than a program delivering a standard service would suggest.",
          "And the dollar capture rate sits well below the count rate, which",
          "means implemented recommendations skew cheap and small. The first",
          "observation is the paper's opening question; the second becomes",
          "RQ4.")

next_step("Script 06 asks whether that raw spread is more than sampling noise,",
          "using a funnel plot with binomial control limits. A center with two",
          "hundred recommendations can look extreme by chance in a way a",
          "center with two thousand cannot, and the spread is worth modelling",
          "only if it survives that test.")
