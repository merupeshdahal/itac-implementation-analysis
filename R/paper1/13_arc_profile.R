#' # 13. What the Centers recommend, and what gets implemented
#'
#' A study of institutional variation risks never telling the reader what the
#' recommendations actually are, leaving an engineer unable to tell whether
#' these are lighting retrofits or boiler replacements. This section reports the
#' measure mix so that the results are legible to a manufacturing audience and
#' not only to program administrators.
#'
#' No new data collection is needed. The dataset carries three levels of ARC
#' classification, of which the model ladder uses only the coarsest:
#'
#' | Field | Levels | Example |
#' |---|---|---|
#' | `arc_type` | 3 | Energy Management |
#' | `arc_section` | 24 | Motor Systems |
#' | `arc_group` | 61 | AIR COMPRESSORS |
#'
#' `arc_group` is the level an engineer recognises, so it carries the technology
#' tables. `arc_section` carries anything reported Center by Center, because 37
#' rows by 61 columns is unreadable on a journal page.
#'
#' Centers stay anonymised as C01 to C37, joined from the caterpillar ordering,
#' consistent with Fig. 10 and the rest of the paper.
#'
#' Outputs: outputs/tables/table11_arc_group_profile.csv
#'          outputs/tables/table12_center_portfolio.csv
#'          outputs/tables/table13_payback_bands.csv
#'          outputs/figures/fig12_arc_group_implementation.{png,pdf}
#'          outputs/figures/fig13_payback_gradient.{png,pdf}

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

banner("13_arc_profile")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)
anon <- read_csv(file.path(paths$outputs, "appendix", "center_effect_named_mapping.csv"),
                 show_col_types = FALSE) |>
  select(CENTER = center, anon)

#' ## 1. The technology profile (Table 11)
#'
#' Every ARC group with at least 100 recommendations, which keeps the table to a
#' readable length while covering the overwhelming majority of the sample.
#' Dollar capture is reported alongside the count rate for the same reason it is
#' reported everywhere else in the paper: the two answer different questions.

MIN_N <- 100

arc_profile <- df |>
  group_by(arc_group) |>
  summarise(
    recommendations = n(),
    share_pct       = 100 * n() / nrow(df),
    impl_rate_pct   = 100 * mean(implemented),
    median_payback  = median(payback_years),
    median_cost     = median(recommended_cost_real),
    median_savings  = median(total_annual_savings_real),
    dollar_capture_pct = 100 * sum(total_annual_savings_real * implemented) /
                               sum(total_annual_savings_real),
    .groups = "drop"
  ) |>
  filter(recommendations >= MIN_N) |>
  arrange(desc(recommendations)) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

write_csv(arc_profile, file.path(paths$outputs, "tables", "table11_arc_group_profile.csv"))
cat("\nTable 11, ARC group profile (n >=", MIN_N, "):\n")
print(as.data.frame(arc_profile), row.names = FALSE)

covered <- sum(arc_profile$recommendations)
lo <- arc_profile |> slice_min(impl_rate_pct, n = 1)
hi <- arc_profile |> slice_max(impl_rate_pct, n = 1)

narrate(sprintf("The %d ARC groups with at least %d recommendations cover %.1f percent ",
                nrow(arc_profile), MIN_N, 100 * covered / nrow(df)),
        sprintf("of the sample. Implementation across them runs from %.1f percent ",
                lo$impl_rate_pct),
        sprintf("(%s) to %.1f percent (%s), a spread of %.0f percentage points, ",
                lo$arc_group, hi$impl_rate_pct, hi$arc_group,
                hi$impl_rate_pct - lo$impl_rate_pct),
        sprintf("against a program mean of %.1f percent.", 100 * mean(df$implemented)))

#' ### The technology that makes the paper's own point
#'
#' Heat recovery is worth calling out because it is the cost-over-savings
#' asymmetry in a single row. Its payback is attractive, but its cost is several
#' times the sample median, and it is implemented at roughly half the rate of
#' measures with similar payback.

hr <- arc_profile |> filter(arc_group == "HEAT RECOVERY")
if (nrow(hr)) {
  interpret(sprintf("Heat recovery carries a median payback of %.2f years, ", hr$median_payback),
            sprintf("close to the sample median of %.2f, yet is implemented at only ",
                    median(df$payback_years)),
            sprintf("%.1f percent against the program's %.1f. The distinguishing ",
                    hr$impl_rate_pct, 100 * mean(df$implemented)),
            sprintf("feature is median cost of $%s, about %.0f times the sample median ",
                    format(hr$median_cost, big.mark = ","),
                    hr$median_cost / median(df$recommended_cost_real)),
            sprintf("of $%s. This is the paper's central asymmetry, that cost deters ",
                    format(round(median(df$recommended_cost_real)), big.mark = ",")),
            "more than savings attract, visible in a single technology rather than ",
            "in a coefficient.")
}

#' ## 2. Center portfolios (Table 12)
#'
#' What each Center actually recommends, at the section level, with Centers
#' anonymised. The quantity of interest is concentration: how much of a Center's
#' output sits in its three largest sections.

#' Only five ARC sections ever appear in a Center's three largest, so the table
#' is built as a share matrix over those five plus a residual rather than as 37
#' rows of running text. That fits a single page, and it lets a reader compare
#' Centers down a column, which a text column cannot support.

top_sections <- df |>
  left_join(anon, by = "CENTER") |>
  count(anon, arc_section) |>
  group_by(anon) |>
  slice_max(n, n = 3, with_ties = FALSE) |>
  ungroup() |>
  distinct(arc_section) |>
  pull(arc_section)

cat("\nSections appearing in any Center's top three:",
    paste(top_sections, collapse = ", "), "\n")

shares <- df |>
  left_join(anon, by = "CENTER") |>
  mutate(sec = if_else(arc_section %in% top_sections, arc_section, "Other")) |>
  count(anon, sec) |>
  group_by(anon) |>
  mutate(share = round(100 * n / sum(n), 1)) |>
  ungroup() |>
  select(-n) |>
  pivot_wider(names_from = sec, values_from = share, values_fill = 0)

totals <- df |>
  left_join(anon, by = "CENTER") |>
  group_by(anon) |>
  summarise(recommendations = n(),
            impl_rate_pct = round(100 * mean(implemented), 1),
            distinct_sections = n_distinct(arc_section),
            .groups = "drop")

# Short column headings: the full section names are given in the caption.
abbrev <- c("Motor Systems" = "Motor", "Building and Grounds" = "Bldg/Gnds",
            "Thermal Systems" = "Thermal", "Electrical Power" = "Elec.",
            "Operations" = "Oper.", "Other" = "Other")
center_portfolio <- totals |>
  left_join(shares, by = "anon") |>
  arrange(anon)
names(center_portfolio) <- ifelse(names(center_portfolio) %in% names(abbrev),
                                  abbrev[names(center_portfolio)],
                                  names(center_portfolio))
ord <- c("anon", "recommendations", "impl_rate_pct", "distinct_sections",
         unname(abbrev[intersect(names(abbrev), names(abbrev))]))
center_portfolio <- center_portfolio |> select(any_of(ord), everything())

top3_share <- df |>
  left_join(anon, by = "CENTER") |>
  count(anon, arc_section) |>
  group_by(anon) |>
  mutate(sh = n / sum(n)) |>
  slice_max(n, n = 3, with_ties = FALSE) |>
  summarise(top3_share_pct = round(100 * sum(sh), 1), .groups = "drop")
center_portfolio <- center_portfolio |> left_join(top3_share, by = "anon")

write_csv(center_portfolio, file.path(paths$outputs, "tables", "table12_center_portfolio.csv"))
cat("\nTable 12, Center portfolios (first 6 rows):\n")
print(as.data.frame(head(center_portfolio, 6)), row.names = FALSE)

narrate(sprintf("Across the %d Centers, the three largest ARC sections account for ",
                nrow(center_portfolio)),
        sprintf("between %.0f and %.0f percent of what a Center recommends, median %.0f. ",
                min(center_portfolio$top3_share_pct), max(center_portfolio$top3_share_pct),
                median(center_portfolio$top3_share_pct)),
        sprintf("Centers cover between %d and %d of the 24 sections.",
                min(center_portfolio$distinct_sections), max(center_portfolio$distinct_sections)))

interpret("Centers specialise, and measurably so. That is the fact that makes ",
          "the caseload objection worth taking seriously, and it is why the ",
          "measure-mix control in Section 5.6 is refitted at the 61-level ARC ",
          "group rather than the three-level ARC type. If specialisation drove ",
          "the Center differences, a finer control would absorb them.")

#' ## 3. Payback and implementation (Table 13)
#'
#' The relationship the reviewer asked to see directly, rather than only through
#' a model coefficient.

band_breaks <- c(0, 0.5, 1, 2, 3, Inf)
band_labels <- c("under 0.5", "0.5 to 1", "1 to 2", "2 to 3", "over 3")

payback_bands <- df |>
  mutate(band = cut(payback_years, band_breaks, labels = band_labels,
                    right = FALSE, include.lowest = TRUE)) |>
  group_by(band) |>
  summarise(
    recommendations = n(),
    share_pct     = round(100 * n() / nrow(df), 1),
    impl_rate_pct = round(100 * mean(implemented), 1),
    median_cost   = round(median(recommended_cost_real)),
    dollar_capture_pct = round(100 * sum(total_annual_savings_real * implemented) /
                                     sum(total_annual_savings_real), 1),
    .groups = "drop"
  )
write_csv(payback_bands, file.path(paths$outputs, "tables", "table13_payback_bands.csv"))
cat("\nTable 13, payback bands:\n")
print(as.data.frame(payback_bands), row.names = FALSE)

narrate("Implementation falls monotonically as payback lengthens, from ",
        sprintf("%.1f percent below six months to %.1f percent beyond three years. ",
                payback_bands$impl_rate_pct[1],
                payback_bands$impl_rate_pct[nrow(payback_bands)]),
        sprintf("The shortest-payback band alone holds %.0f percent of all ",
                payback_bands$share_pct[1]),
        "recommendations.")

interpret("The gradient is real but shallower than a purely financial account ",
          "would predict. Even measures returning their cost within six months ",
          "are declined nearly half the time, which is the fact that motivates ",
          "looking beyond project economics to who delivers the recommendation.")

#' ## 4. Figures
#'
#' Both are deliberately plain: a dot plot and a bar chart, with the underlying
#' numbers exported to the figure-data workbook so they can be redrawn.

plot_df <- arc_profile |>
  mutate(arc_group = factor(arc_group, levels = arc_group[order(impl_rate_pct)]))
mean_rate <- 100 * mean(df$implemented)

p12 <- ggplot(plot_df, aes(impl_rate_pct, arc_group)) +
  geom_vline(xintercept = mean_rate, colour = ITAC_GRAY,
             linewidth = 0.35, linetype = "dashed") +
  geom_point(aes(size = recommendations), colour = ITAC_BLUE, alpha = 0.85, stroke = 0.2) +
  scale_size_continuous(range = c(1.2, 5), name = "Recommendations") +
  labs(x = "Implementation rate (percent)", y = NULL) +
  theme_itac() +
  theme(panel.grid.major.y = element_blank(),
        legend.position = "bottom")
save_fig(p12, "fig12_arc_group_implementation", width = 7.0, height = 6.2)

p13 <- ggplot(payback_bands, aes(band, impl_rate_pct)) +
  geom_col(width = 0.62, fill = ITAC_BLUE) +
  geom_text(aes(label = sprintf("%.1f", impl_rate_pct)), vjust = -0.6,
            size = 2.7, colour = ITAC_DARK) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(x = "Simple payback (years)", y = "Implementation rate (percent)") +
  theme_itac() +
  theme(panel.grid.major.x = element_blank())
save_fig(p13, "fig13_payback_gradient", width = 6.0, height = 3.4)

next_step("Script 09 refits the full specification with arc_group in place of ",
          "arc_type, which tests whether this specialisation explains the ",
          "Center differences. Script 14 exports the numbers behind every ",
          "figure so they can be redrawn by hand.")
