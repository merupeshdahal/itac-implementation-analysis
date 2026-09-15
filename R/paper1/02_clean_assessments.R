# 02_clean_assessments.R -- facility/center table + center pre-assessment vars
#
# Output: processed_data/r_cache/assess_clean.rds, one row per assessment ID.
#
# Column naming note: the facility columns are lowercased here (sales,
# employees, plant_area, prod_hours, energy_cost, waste_cost, recc_count)
# because that is the schema the analysis scripts and every committed artifact
# use. The raw sheet's uppercase names are not carried forward.

source("R/paper1/00_config.R")

banner("02_clean_assessments")

assess_raw   <- readRDS(file.path(paths$cache, "raw_assess.rds"))
naics_lookup <- readRDS(file.path(paths$cache, "naics_lookup.rds"))

# Energy vs waste plant cost blocks: every *_plant_cost column that does not
# start with W is an energy stream (EC, ED, EF, E2..E12); W0..W6 are waste.
cost_cols  <- grep("_plant_cost$", names(assess_raw), value = TRUE)
ecost_cols <- cost_cols[!startsWith(cost_cols, "W")]
wcost_cols <- cost_cols[startsWith(cost_cols, "W")]

assess_raw <- assess_raw |> filter(!is.na(ID))

num_mat <- function(df, cols) {
  m <- vapply(cols, function(c) to_num(df[[c]]), numeric(nrow(df)))
  if (is.null(dim(m))) m <- matrix(m, nrow = nrow(df))
  m
}
energy_cost_vec <- rowSums(num_mat(assess_raw, ecost_cols), na.rm = TRUE)
waste_cost_vec  <- rowSums(num_mat(assess_raw, wcost_cols), na.rm = TRUE)

assess <- assess_raw |>
  mutate(
    assessment_year = as.integer(to_num(FY)),
    state           = STATE,
    region          = region_of(STATE),
    sector_group    = sector_group(NAICS),
    sales           = to_num(SALES),
    employees       = to_num(EMPLOYEES),
    plant_area      = to_num(PLANT_AREA),
    prod_hours      = to_num(PRODHOURS),
    recc_count      = to_num(RECC_COUNT_recc),
    # Summed over the streams with na.rm: an all-missing facility sums to 0, so
    # these two columns are never NA and never carry a missing flag.
    energy_cost     = energy_cost_vec,
    waste_cost      = waste_cost_vec
  ) |>
  left_join(naics_lookup, by = "sector_group") |>
  mutate(sector_name = coalesce(sector_name, "Missing")) |>
  select(assessment_id = ID, center = CENTER, assessment_year, state, region,
         naics = NAICS, sector_group, sector_name, sic = SIC,
         sales, employees, plant_area, prod_hours, recc_count,
         energy_cost, waste_cost)

# == center-level derived variables, pre-assessment information only =====
# Both are computed over the centre's full history (all 22,717 assessments),
# not just the analysis window, because they describe what the center had
# already done by the time the assessment happened.
hist <- assess |> filter(!is.na(center), !is.na(assessment_year))

center_first <- hist |>
  group_by(center) |>
  summarise(first_year = min(assessment_year), .groups = "drop")

prior_counts <- hist |>
  count(center, assessment_year, name = "n_year") |>
  arrange(center, assessment_year) |>
  group_by(center) |>
  mutate(center_prior_assessments = cumsum(n_year) - n_year) |>
  ungroup() |>
  select(center, assessment_year, center_prior_assessments)

assess <- assess |>
  left_join(center_first, by = "center") |>
  left_join(prior_counts, by = c("center", "assessment_year")) |>
  mutate(center_age_at_assessment = assessment_year - first_year) |>
  select(-first_year)

saveRDS(assess, file.path(paths$cache, "assess_clean.rds"))

cat("assess_clean: ", nrow(assess), " assessments, ",
    n_distinct(assess$center[!is.na(assess$center)]), " centers\n", sep = "")
cat("  energy cost streams: ", length(ecost_cols),
    " | waste cost streams: ", length(wcost_cols), "\n", sep = "")
