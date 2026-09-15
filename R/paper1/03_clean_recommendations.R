# 03_clean_recommendations.R -- recommendation table, leakage-free engineering
#
# Output: processed_data/r_cache/recc_clean.rds, one row per recommendation
#         that has a known implementation status.
#
# Leakage rule (plan sections 5.2 and 17): IMPCOST is client-reported
# post-implementation cost and is never a predictor. It is dropped here and
# does not appear anywhere downstream. Recommended cost is IC_CAPITAL +
# IC_OTHER, which is what the center put in the report.
#
# Payback is computed as recommended cost / annual savings. The database's own
# PAYBACK field is only about 5 percent populated in FY2010-2022 because
# reporting practice changed, so it is used as a fallback only.

source("R/paper1/00_config.R")

banner("03_clean_recommendations")

recc_raw   <- readRDS(file.path(paths$cache, "raw_recc.rds"))
arc_lookup <- readRDS(file.path(paths$cache, "arc_lookup.rds"))

status <- recc_raw$IMPSTATUS
if (PENDING_AS_N) status <- ifelse(status == "P" & !is.na(status), "N", status)

recc <- recc_raw |>
  mutate(impstatus = status) |>
  filter(!is.na(ID), impstatus %in% c("I", "N")) |>
  mutate(
    implemented = as.integer(impstatus == "I"),
    rec_order   = to_num(AR_NUMBER),

    # ---- recommended cost: both parts missing means unknown, one part
    # missing means that part is zero ----
    ic_capital       = to_num(IC_CAPITAL),
    ic_other         = to_num(IC_OTHER),
    rec_cost_missing = as.integer(is.na(ic_capital) & is.na(ic_other)),
    recommended_cost_nom = ifelse(rec_cost_missing == 1L, NA_real_,
                                  coalesce(ic_capital, 0) + coalesce(ic_other, 0)),

    # ---- annual savings: primary + secondary + tertiary + quaternary ----
    psaved = to_num(PSAVED), ssaved = to_num(SSAVED),
    tsaved = to_num(TSAVED), qsaved = to_num(QSAVED),
    savings_missing = as.integer(is.na(psaved) & is.na(ssaved) &
                                 is.na(tsaved) & is.na(qsaved)),
    total_annual_savings_nom = rowSums(cbind(psaved, ssaved, tsaved, qsaved), na.rm = TRUE),

    # ---- payback: derived first, raw field only as fallback ----
    raw_payback = to_num(PAYBACK),
    payback_years = case_when(
      !is.na(recommended_cost_nom) & total_annual_savings_nom > 0 ~
        recommended_cost_nom / total_annual_savings_nom,
      !is.na(raw_payback) ~ raw_payback,
      TRUE ~ NA_real_
    ),
    payback_missing = as.integer(is.na(payback_years)),

    # ---- ARC code: type = 1st char, section = first 3, group = first 4 ----
    arc_code         = ifelse(is.na(ARC2), "", str_trim(as.character(ARC2))),
    arc_type_code    = ifelse(nchar(arc_code) >= 1, substr(arc_code, 1, 1), NA_character_),
    arc_section_code = ifelse(nchar(arc_code) >= 3, substr(arc_code, 1, 3), NA_character_),
    arc_group_code   = ifelse(nchar(arc_code) >= 4, substr(arc_code, 1, 4), NA_character_),

    primary_resource = ifelse(is.na(PSOURCCODE) | PSOURCCODE == "", "NONE", PSOURCCODE),
    rebate_flag      = as.integer(toupper(str_trim(coalesce(REBATE, ""))) == "Y"),
    incremental_flag = as.integer(toupper(str_trim(coalesce(INCREMNTAL, ""))) == "Y")
  ) |>
  left_join(rename(arc_lookup$type,    arc_type    = name), by = c("arc_type_code"    = "code")) |>
  left_join(rename(arc_lookup$section, arc_section = name), by = c("arc_section_code" = "code")) |>
  left_join(rename(arc_lookup$group,   arc_group   = name), by = c("arc_group_code"   = "code")) |>
  mutate(
    arc_type    = coalesce(arc_type,    "Unknown"),
    arc_section = coalesce(arc_section, "Unknown"),
    arc_group   = coalesce(arc_group,   "Unknown")
  ) |>
  select(superid = SUPERID, assessment_id = ID, implemented,
         rec_order, appcode = APPCODE, arc_code, arc_type, arc_section, arc_group,
         primary_resource, rebate_flag, incremental_flag,
         recommended_cost_nom, total_annual_savings_nom, payback_years,
         rec_cost_missing, savings_missing, payback_missing)

saveRDS(recc, file.path(paths$cache, sfx("recc_clean", "rds")))

cat("recc_clean: ", nrow(recc), " known-status recommendations",
    if (PENDING_AS_N) " (pending counted as N)" else "", "\n", sep = "")
cat("  implementation rate: ", sprintf("%.1f%%", 100 * mean(recc$implemented)), "\n", sep = "")
cat("  recommended cost unknown: ",
    sprintf("%.1f%%", 100 * mean(recc$rec_cost_missing)), "\n", sep = "")
cat("  payback uncomputable:     ",
    sprintf("%.1f%%", 100 * mean(recc$payback_missing)), "\n", sep = "")
