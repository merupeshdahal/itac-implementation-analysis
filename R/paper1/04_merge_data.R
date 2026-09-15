# 04_merge_data.R -- merge RECC to ASSESS, apply the sample cuts, write Table 1
#
# Output: processed_data/r_cache/merged_pre_engineering.rds
#         outputs/tables/table1_sample_construction.csv
#
# The waterfall is cumulative and ordered; each step is applied to what
# survived the previous one, so the counts add up down the column.

source("R/paper1/00_config.R")

banner("04_merge_data")

assess   <- readRDS(file.path(paths$cache, "assess_clean.rds"))
recc     <- readRDS(file.path(paths$cache, sfx("recc_clean", "rds")))
recc_raw <- readRDS(file.path(paths$cache, "raw_recc.rds"))

n_all <- nrow(recc_raw)

# Step 1: the recommendation joins to an assessment record we actually have.
# Step 2 (known status) was already applied in 03, so it is recovered here by
# counting the raw rows that would have survived both.
valid_ids <- assess$assessment_id
raw_status <- recc_raw$IMPSTATUS
if (PENDING_AS_N) raw_status <- ifelse(raw_status == "P" & !is.na(raw_status), "N", raw_status)
n_join <- sum(!is.na(recc_raw$ID) & recc_raw$ID %in% valid_ids)
step2  <- recc |> filter(assessment_id %in% valid_ids)

merged <- recc |> inner_join(assess, by = "assessment_id")

step3 <- merged |>
  filter(!is.na(assessment_year),
         assessment_year >= WINDOW_MIN, assessment_year <= WINDOW_MAX)

step4 <- step3 |> filter(!is.na(center))

center_known <- step4 |> count(center, name = "n_known")
keep_centers <- center_known |> filter(n_known >= CENTER_MIN_KNOWN) |> pull(center)
final <- step4 |> filter(center %in% keep_centers)

waterfall <- tibble(
  step = c("All recommendations in database",
           "Joined to a valid assessment record",
           "Known implementation status (I or N)",
           sprintf("Assessment FY %d-%d", WINDOW_MIN, WINDOW_MAX),
           "Non-missing center identifier",
           sprintf("Centers with >= %d known-status recs (final)", CENTER_MIN_KNOWN)),
  records_remaining = c(n_all, n_join, nrow(step2), nrow(step3), nrow(step4), nrow(final)),
  reason = c("0_all_recommendations", "1_valid_assessment_join", "2_known_status_I_N",
             "3_window", "4_nonmissing_center", "5_center_threshold")
) |>
  mutate(records_removed = lag(records_remaining) - records_remaining) |>
  select(step, records_remaining, records_removed, reason)

table1_path <- if (OUT_SUFFIX == "") {
  file.path(paths$outputs, "tables", "table1_sample_construction.csv")
} else {
  file.path(paths$outputs, "tables", sfx("sample_construction", "csv"))
}
write_csv(waterfall, table1_path)
saveRDS(final, file.path(paths$cache, sfx("merged_pre_engineering", "rds")))

cat("Sample construction:\n")
print(as.data.frame(waterfall), row.names = FALSE)
cat("\nFinal: ", nrow(final), " recommendations, ",
    n_distinct(final$assessment_id), " assessments, ",
    length(keep_centers), " centers\n", sep = "")
cat("Implementation rate: ", sprintf("%.1f%%", 100 * mean(final$implemented)), "\n", sep = "")
