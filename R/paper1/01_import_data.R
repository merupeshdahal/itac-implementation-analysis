# 01_import_data.R -- read the raw ITAC tables and reference lookups
#
# Output: processed_data/r_cache/raw_{assess,recc}.rds, arc_lookup.rds,
#         naics_lookup.rds, plus a row-count reconciliation on the console.
#
# Both raw sheets are read as text and coerced later with to_num(), so a stray
# non-numeric cell never silently turns a whole column into NA the way
# read_excel's type guessing can.

source("R/paper1/00_config.R")

banner("01_import_data")

assess_raw <- read_excel(paths$db, sheet = "ASSESS", col_types = "text")
recc_raw   <- read_excel(paths$db, sheet = "RECC",   col_types = "text")

# ARC taxonomy: recommendation type / section / group names keyed by code.
arc_codes <- read_excel(paths$arc, sheet = "ARC Codes", col_types = "text")
pick <- function(code_col, name_col) {
  arc_codes |>
    transmute(code = str_trim(.data[[code_col]]), name = .data[[name_col]]) |>
    filter(!is.na(code)) |>
    distinct(code, .keep_all = TRUE)
}
arc_lookup <- list(
  type    = pick("Recommendation Type Code", "Recommendation Type"),
  section = pick("Section Code", "Section"),
  group   = pick("Group Code", "Group")
)

# NAICS 2-digit sector names.
naics_lookup <- read_excel(paths$naics, sheet = "clean_naics", col_types = "text") |>
  transmute(sector_group = str_trim(as.character(Sector)), sector_name = Name) |>
  filter(!is.na(sector_group)) |>
  distinct(sector_group, .keep_all = TRUE)

cat("Row-count reconciliation\n")
cat("  ASSESS rows:                  ", nrow(assess_raw), "\n")
cat("  RECC rows:                    ", nrow(recc_raw), "\n")
cat("  Distinct centers (all history):",
    n_distinct(assess_raw$CENTER[!is.na(assess_raw$CENTER)]), "\n")
cat("  Distinct states/territories:  ",
    n_distinct(assess_raw$STATE[!is.na(assess_raw$STATE)]), "\n")
cat("  FY coverage:                  ",
    min(to_num(assess_raw$FY), na.rm = TRUE), "-",
    max(to_num(assess_raw$FY), na.rm = TRUE), "\n")

status <- table(recc_raw$IMPSTATUS, useNA = "always")
cat("  IMPSTATUS counts:\n")
for (i in seq_along(status)) {
  nm <- names(status)[i]
  cat("    ", if (is.na(nm)) "(missing)" else nm, ": ", as.integer(status[i]), "\n", sep = "")
}
known <- sum(recc_raw$IMPSTATUS %in% c("I", "N"))
cat("  Known status (I+N):           ", known, "\n")
cat("  Overall implementation rate:  ",
    sprintf("%.1f%%", 100 * sum(recc_raw$IMPSTATUS == "I", na.rm = TRUE) / known), "\n")

saveRDS(assess_raw,   file.path(paths$cache, "raw_assess.rds"))
saveRDS(recc_raw,     file.path(paths$cache, "raw_recc.rds"))
saveRDS(arc_lookup,   file.path(paths$cache, "arc_lookup.rds"))
saveRDS(naics_lookup, file.path(paths$cache, "naics_lookup.rds"))

cat("\nCached to", paths$cache, "\n")
