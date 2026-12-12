#' # 1. The report as a choice set, and the pairs inside it
#'
#' Paper 1 asked whether the Center matters. It found that the largest single
#' source of clustering was the assessment report itself. This paper asks what
#' is happening inside a report, which means treating the report as the menu it
#' actually is rather than as a list of independent offers.
#'
#' Two datasets follow from that.
#'
#' The **choice set** is the Paper 1 analysis file, read grouped by assessment.
#' Nothing is duplicated to disk: the menu is a way of reading the existing
#' rows, not a new table.
#'
#' The **pair file** has one row per unordered pair of recommendations that
#' appeared in the same report. It is the unit that can answer whether measures
#' travel together, because co-adoption is a property of a pair and not of a
#' recommendation.
#'
#' Outputs: processed_data/paper2_pairs.csv
#'          processed_data/paper2_arc_cooccurrence.csv
#'          outputs/tables/paper2_menu_size.csv

source("R/paper2/00_config.R")

banner("p2_01_build_datasets")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

#' ## 1. Menu size (RQ1 descriptive)
#'
#' The choice-overload prediction is that longer menus depress per-item uptake.
#' The test is simply whether the per-recommendation implementation rate falls
#' as reports get longer. Bins match the Python implementation so the two can be
#' compared directly.

menu <- df |>
  group_by(assessment_id) |>
  summarise(n = n(), k = sum(implemented), .groups = "drop") |>
  mutate(rate = k / n)

BINS <- list(c(1, 3), c(4, 6), c(7, 9), c(10, 12), c(13, 20), c(21, 60))
menu_tbl <- purrr::map_dfr(BINS, function(b) {
  s <- menu |> filter(n >= b[1], n <= b[2])
  tibble(menu_size = sprintf("%d-%d", b[1], b[2]),
         assessments = nrow(s),
         mean_recs = mean(s$n),
         per_rec_impl_rate = mean(s$rate),
         mean_implemented = mean(s$k))
}) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))

write_csv(menu_tbl, p2_table("paper2_menu_size.csv"))
cat("\nRQ1, implementation by menu size:\n")
print(as.data.frame(menu_tbl), row.names = FALSE)

flat <- range(menu_tbl$per_rec_impl_rate)
narrate(sprintf("Across report sizes from 1-3 up to 21-60 recommendations, the "),
        sprintf("per-recommendation implementation rate moves only between %.1f and %.1f ",
                100 * flat[1], 100 * flat[2]),
        sprintf("percent, while the mean number implemented rises from %.1f to %.1f. ",
                menu_tbl$mean_implemented[1], tail(menu_tbl$mean_implemented, 1)),
        "Longer reports do not dilute; they add.")

interpret("This is the opposite of what a choice-overload account predicts, ",
          "and it is the fact the rest of the paper has to explain. If firms ",
          "were rationing attention across a longer menu, the per-item rate ",
          "would fall. It does not, which suggests the report is processed as ",
          "a set of separable decisions rather than as one crowded choice.")

#' ## 2. The pair file
#'
#' One row per unordered pair within an assessment. Reports outside the size
#' bounds are skipped: a single recommendation is not a choice, and pair count
#' grows quadratically, so one very long report would otherwise contribute more
#' pairs than hundreds of ordinary ones.
#'
#' The Python implementation looped over assessments and enumerated
#' combinations. The same thing is done here with a grouped self-join on index
#' pairs, which is the vectorised form of the same enumeration.

keep <- c("SUPERID", "implemented", "arc_section", "arc_group",
          "recommended_cost_real", "total_annual_savings_real",
          "payback_years", "rec_order")

eligible <- df |>
  group_by(assessment_id) |>
  filter(n() >= P2_MIN_MENU, n() <= P2_MAX_MENU) |>
  ungroup()

cat(sprintf("\nreports in bounds (%d to %d recommendations): %s of %s\n",
            P2_MIN_MENU, P2_MAX_MENU,
            format(n_distinct(eligible$assessment_id), big.mark = ","),
            format(n_distinct(df$assessment_id), big.mark = ",")))

pair_index <- eligible |>
  select(assessment_id) |>
  group_by(assessment_id) |>
  mutate(i = row_number()) |>
  ungroup()

a_side <- eligible |>
  mutate(i = pair_index$i) |>
  select(assessment_id, i, CENTER, assessment_year, employees, all_of(keep))

pairs <- a_side |>
  rename_with(~ paste0(.x, "_a"), all_of(c("i", keep))) |>
  inner_join(a_side |> rename_with(~ paste0(.x, "_b"), all_of(c("i", keep))) |>
               select(assessment_id, ends_with("_b")),
             by = "assessment_id", relationship = "many-to-many") |>
  filter(i_a < i_b) |>
  transmute(
    assessment_id,
    center = CENTER,
    year = assessment_year,
    employees,
    superid_a = SUPERID_a, superid_b = SUPERID_b,
    impl_a = as.integer(implemented_a),
    impl_b = as.integer(implemented_b),
    both_implemented = as.integer(implemented_a == 1 & implemented_b == 1),
    same_section = as.integer(arc_section_a == arc_section_b),
    same_group   = as.integer(arc_group_a == arc_group_b),
    section_a = arc_section_a, section_b = arc_section_b,
    joint_cost    = recommended_cost_real_a + recommended_cost_real_b,
    joint_savings = total_annual_savings_real_a + total_annual_savings_real_b,
    order_distance = abs(coalesce(rec_order_a, 0L) - coalesce(rec_order_b, 0L))
  )

write_csv(pairs, file.path(paths$processed, "paper2_pairs.csv"))

cat(sprintf("pairs: %s from %s assessments\n",
            format(nrow(pairs), big.mark = ","),
            format(n_distinct(pairs$assessment_id), big.mark = ",")))

#' ## 3. Section-level co-adoption lift
#'
#' Lift asks whether two measures are implemented together more often than
#' their separate rates would predict. A lift of one means independence: the
#' pair is adopted jointly exactly as often as chance implies. Above one means
#' the two travel together.
#'
#' The comparison that matters is same-section against cross-section. If
#' bundling is real and technological, pairs drawn from the same ARC section
#' should lift and pairs drawn from different sections should not.

cooc <- pairs |>
  mutate(k1 = pmin(section_a, section_b), k2 = pmax(section_a, section_b)) |>
  group_by(section_a = k1, section_b = k2) |>
  summarise(pairs = n(),
            p_impl_a = mean(impl_a),
            p_impl_b = mean(impl_b),
            p_both   = mean(both_implemented),
            .groups = "drop") |>
  filter(pairs >= P2_MIN_CELL) |>
  mutate(lift = if_else(p_impl_a * p_impl_b > 0,
                        p_both / (p_impl_a * p_impl_b), NA_real_),
         same_section = as.integer(section_a == section_b),
         across(where(is.numeric), ~ round(.x, 4))) |>
  arrange(desc(lift))

write_csv(cooc, file.path(paths$processed, "paper2_arc_cooccurrence.csv"))

same  <- cooc |> filter(same_section == 1) |> pull(lift)
cross <- cooc |> filter(same_section == 0) |> pull(lift)

cat(sprintf("section pair cells with at least %d pairs: %d\n", P2_MIN_CELL, nrow(cooc)))

narrate(sprintf("Among section pairs with at least %d observations, mean lift is ", P2_MIN_CELL),
        sprintf("%.3f within a section (%d cells) against %.3f across sections ",
                mean(same), length(same), mean(cross)),
        sprintf("(%d cells). A lift of 1.0 would mean the two measures are ",
                length(cross)),
        "adopted independently.")

interpret("Same-section pairs are co-adopted well above chance and ",
          "cross-section pairs are close to it. That contrast is what makes a ",
          "technological reading plausible rather than a firm-level one: if ",
          "some firms simply implement more of everything, every cell would ",
          "lift, not only the same-section cells. Script 04 puts that ",
          "distinction under proper pressure.")

next_step("Script 02 turns the menu-size description into a model and runs the ",
          "within-report contest that is this paper's core estimator.")
