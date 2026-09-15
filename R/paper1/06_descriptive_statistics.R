#' # 06. Descriptives: is the raw spread across centers more than noise?
#'
#' This is where the paper's opening claim is either established or abandoned.
#'
#' Script 05 showed that raw implementation rates run from about 27 to about 68
#' percent across the 37 centers. That is a striking number, and it is also the
#' number most likely to be an artifact. Centers differ enormously in caseload:
#' the smallest in this sample carries a few hundred recommendations, the
#' largest several thousand. A small center's rate is estimated from few
#' observations and will wander from the program mean by chance alone. Ranking
#' institutions on unadjusted rates is a well-documented way to mistake noise
#' for performance, which is why hospital and school profiling stopped doing it.
#'
#' So before any model is fitted we ask the question a sceptic would ask first:
#' **could this spread be sampling variation?**
#'
#' The tool is a funnel plot with binomial control limits (Spiegelhalter 2005).
#' If a center's rate deviates from the program mean by more than the binomial
#' standard error of a center that size allows, the deviation is not explained
#' by volume.
#'
#' Outputs: Tables 3 and 4, the ARC/sector/year slices, and Figure 3.

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

banner("06_descriptive_statistics")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)
cs <- read_csv(file.path(paths$processed, "center_summary.csv"), show_col_types = FALSE)

N <- nrow(df)

#' ## 1. What the sample looks like (Table 3)
#'
#' Before comparing centers, the reader needs to know what a typical
#' recommendation is. The percent-missing column reports missingness *before*
#' imputation, taken from the flags script 05 retained, so nothing is hidden by
#' the fact that the dataset now has no NAs in it.

cont <- c(
  "Recommended annual savings (real 2024 $)" = "total_annual_savings_real",
  "Recommended cost (real 2024 $)"           = "recommended_cost_real",
  "Payback (years)"                          = "payback_years",
  "Facility sales ($)"                       = "sales",
  "Facility employees"                       = "employees",
  "Plant area (sq ft)"                       = "plant_area",
  "Facility energy cost ($)"                 = "energy_cost",
  "Recommendations per assessment"           = "recc_count",
  "Center prior assessments"                 = "center_prior_assessments",
  "Center age at assessment (years)"         = "center_age_at_assessment"
)
miss_map <- c(sales = "sales_missing", employees = "employees_missing",
              plant_area = "plant_area_missing", energy_cost = "energy_cost_missing",
              recommended_cost_real = "rec_cost_missing",
              payback_years = "payback_missing",
              total_annual_savings_real = "savings_missing")

t3 <- map_dfr(seq_along(cont), function(i) {
  lab <- names(cont)[i]; col <- cont[[i]]
  s <- df[[col]]
  fl <- unname(miss_map[col])   # NA for variables that carry no missing flag
  tibble(
    variable = lab,
    mean = mean(s, na.rm = TRUE), median = median(s, na.rm = TRUE),
    sd = sd(s, na.rm = TRUE),
    p25 = unname(quantile(s, 0.25, na.rm = TRUE)),
    p75 = unname(quantile(s, 0.75, na.rm = TRUE)),
    pct_missing_before_imputation =
      if (!is.na(fl) && fl %in% names(df)) 100 * mean(df[[fl]]) else 0
  )
}) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))
write_csv(t3, file.path(paths$outputs, "tables", "table3_descriptive_statistics.csv"))

narrate(sprintf("The median recommendation costs $%s to install and saves $%s a ",
                format(round(median(df$recommended_cost_real)), big.mark = ","),
                format(round(median(df$total_annual_savings_real)), big.mark = ",")),
        sprintf("year, a median payback of %.1f years. ",
                median(df$payback_years)),
        sprintf("%.0f percent of recommendations pay for themselves within a year.",
                100 * mean(df$payback_years <= 1)))

interpret("This is the fact that makes the paper's question worth asking. ",
          "These are not marginal investments being turned down on the ",
          "economics. Half of them return their cost inside twelve months, and ",
          "yet fewer than half get implemented. Something other than the ",
          "arithmetic is determining the outcome.")

#' ## 2. Center summary with binomial standard errors (Table 4)
#'
#' Each center's rate gets the standard error appropriate to its own volume.
#' This is what makes the funnel plot possible.

cs <- cs |> mutate(se = sqrt(raw_impl_rate * (1 - raw_impl_rate) / recommendations))
write_csv(cs, file.path(paths$outputs, "tables", "table4_center_summary.csv"))

narrate(sprintf("Center caseloads range from %s to %s known-status ",
                format(min(cs$recommendations), big.mark = ","),
                format(max(cs$recommendations), big.mark = ",")),
        sprintf("recommendations, a %.0f-fold difference. The binomial standard ",
                max(cs$recommendations) / min(cs$recommendations)),
        sprintf("error therefore ranges from %.1f to %.1f percentage points ",
                100 * min(cs$se), 100 * max(cs$se)),
        "across centers, which is exactly why an unadjusted league table would ",
        "mislead.")

#' ## 3. Where implementation varies, before any modelling
#'
#' Three cuts: by measure family, by sector, by year. The question behind each
#' is whether the center spread might simply reflect a different mix. If, say,
#' waste-minimisation measures implement at half the rate of energy-management
#' measures, then a center specialising in waste work would look bad without
#' being bad.

slice_table <- function(by, out) {
  g <- df |>
    group_by(.data[[by]]) |>
    summarise(
      recommendations = n(),
      impl_rate       = mean(implemented),
      median_cost     = median(recommended_cost_real),
      median_savings  = median(total_annual_savings_real),
      median_payback  = median(payback_years),
      dollar_capture  = sum(total_annual_savings_real * implemented) /
                        sum(total_annual_savings_real),
      .groups = "drop"
    ) |>
    mutate(across(where(is.numeric), ~ round(.x, 3))) |>
    arrange(desc(recommendations))
  write_csv(g, file.path(paths$outputs, "tables", out))
  g
}
by_arc <- slice_table("arc_type",     "desc_by_arc_type.csv")
by_sec <- slice_table("sector_group", "desc_by_sector.csv")

by_year <- df |>
  group_by(assessment_year) |>
  summarise(recommendations = n(), impl_rate = round(mean(implemented), 3), .groups = "drop")
write_csv(by_year, file.path(paths$outputs, "tables", "desc_by_year.csv"))

narrate(sprintf("Implementation rates by measure family span %.1f to %.1f percent, ",
                100 * min(by_arc$impl_rate), 100 * max(by_arc$impl_rate)),
        sprintf("by sector %.1f to %.1f percent, and by fiscal year %.1f to %.1f ",
                100 * min(by_sec$impl_rate), 100 * max(by_sec$impl_rate),
                100 * min(by_year$impl_rate), 100 * max(by_year$impl_rate)),
        sprintf("percent. The center spread is %.1f to %.1f percent.",
                100 * min(cs$raw_impl_rate), 100 * max(cs$raw_impl_rate)))

interpret("Note the comparison in that last sentence. The spread across ",
          "centers is wider than the spread across measure families, wider ",
          "than the spread across sectors, and far wider than the drift over ",
          "thirteen years. Composition is a plausible explanation for some of ",
          "it, and the models exist to test that properly, but on this first ",
          "look the center dimension is the largest source of variation in ",
          "the data.")

#' ## 4. RQ1: the funnel plot
#'
#' The shaded bands are the range within which a center of a given size should
#' fall if every center shared the program-wide implementation rate and the
#' only source of variation were binomial sampling. The inner band is 95
#' percent, the outer 99.8 percent, the conventional choice for institutional
#' profiling because it keeps false alarms rare when many units are compared at
#' once.

pbar <- mean(df$implemented)
n_grid <- seq(max(min(cs$recommendations) * 0.8, 30),
              max(cs$recommendations) * 1.08, length.out = 400)
lim <- tibble(
  n = n_grid,
  se = sqrt(pbar * (1 - pbar) / n_grid)
) |>
  mutate(lo95 = pbar - 1.96 * se, hi95 = pbar + 1.96 * se,
         lo998 = pbar - 3.09 * se, hi998 = pbar + 3.09 * se)

cs <- cs |>
  mutate(outside = abs(raw_impl_rate - pbar) > 3.09 * se,
         status = if_else(outside, "center (outside 99.8% limits)",
                          "center (within limits)"))

p3 <- ggplot() +
  geom_ribbon(data = lim, aes(n, ymin = lo998, ymax = hi998),
              fill = ITAC_GRAY, alpha = 0.10) +
  geom_ribbon(data = lim, aes(n, ymin = lo95, ymax = hi95),
              fill = ITAC_GRAY, alpha = 0.16) +
  geom_hline(yintercept = pbar, colour = ITAC_GRAY, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = max(n_grid), y = pbar, hjust = 1, vjust = -0.6, size = 2.8,
           colour = "#555555", label = sprintf("program mean %.1f%%", 100 * pbar)) +
  geom_point(data = cs, aes(recommendations, raw_impl_rate, colour = status),
             size = 1.7, stroke = 0.25) +
  scale_colour_manual(values = c("center (within limits)" = ITAC_BLUE,
                                 "center (outside 99.8% limits)" = ITAC_ORANGE),
                      name = NULL) +
  scale_y_continuous(limits = c(0.10, 0.80)) +
  labs(x = "Known-status recommendations per center (FY2010-2022)",
       y = "Raw implementation rate") +
  theme_itac() +
  theme(legend.position = c(0.98, 0.03), legend.justification = c(1, 0))

save_fig(p3, "fig3_funnel_plot", width = 7.0, height = 4.6)

n_out <- sum(cs$outside)
narrate(sprintf("%d of the %d centers fall outside the 99.8 percent binomial ",
                n_out, nrow(cs)),
        sprintf("limits. The program mean is %.1f percent; center rates run ",
                100 * pbar),
        sprintf("from %.1f to %.1f percent with a median of %.1f. ",
                100 * min(cs$raw_impl_rate), 100 * max(cs$raw_impl_rate),
                100 * median(cs$raw_impl_rate)),
        sprintf("Overall dollar capture is %.1f percent, against the %.1f ",
                100 * sum(df$total_annual_savings_real * df$implemented) /
                      sum(df$total_annual_savings_real), 100 * pbar),
        "percent count rate.")

interpret("Two thirds of the centers are further from the program mean than ",
          "sampling noise can account for. Under the null that every center ",
          "performs identically we would expect roughly zero. The raw spread ",
          "is real, and RQ1 is answered: this is not a small-numbers artifact.")

interpret("Notice also the gap between the count rate and the dollar capture ",
          "rate in the same sentence. The program implements almost half its ",
          "recommendations but captures barely a third of the dollars it ",
          "identifies. Implemented measures are systematically cheaper and ",
          "smaller than declined ones. That observation becomes RQ4 and is ",
          "developed in script 08.")

next_step("Establishing that the spread is real does not establish that ",
          "centers differ. The obvious rival explanation is caseload: centers ",
          "serve different regions, industries and plant sizes, and recommend ",
          "different measures. Script 07 puts that explanation to the test by ",
          "adding observable controls one block at a time and watching whether ",
          "the between-center variance shrinks. If composition is the answer, ",
          "the variance should fall as the controls go in.")

cat("\nBy ARC type:\n")
print(as.data.frame(by_arc[, c("arc_type", "recommendations", "impl_rate", "dollar_capture")]),
      row.names = FALSE)
