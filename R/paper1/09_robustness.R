#' # 09. Robustness: does the center effect survive a hostile reading?
#'
#' Every result in scripts 06 to 08 depends on choices we made. The window is
#' FY2010-2022 because later years have a pending-reporting lag; centers need
#' 100 known-status recommendations to be included; pending records are
#' excluded rather than counted as failures; the model is a mixed logit.
#'
#' Each of those is defensible and each could have gone the other way. The
#' point of this script is that a referee should not have to take our word for
#' it. We refit the M4 specification under every variation a sceptical reader
#' might propose, and report what happens.
#'
#' | Variant | The objection it answers |
#' |---|---|
#' | full history 1981-2022 | "You picked a window that suits you" |
#' | pending counted as N | "You dropped the records that would hurt you" |
#' | threshold 50 | "You excluded small centers to tidy the picture" |
#' | threshold 250 | "Your result rides on noisy small centers" |
#' | manufacturing only | "Your non-manufacturing clients are a different animal" |
#' | outliers excluded | "A handful of huge projects are driving this" |
#' | linear probability model | "Your result is an artifact of the logit link and the random-effects assumption" |
#'
#' The last one is the most important and the least like the others. It is not
#' a different sample; it abandons the mixed model entirely for center fixed
#' effects with center-clustered standard errors, a specification that makes
#' none of the distributional assumptions script 07 relies on. If the ranking
#' survives that, it does not depend on the machinery.
#'
#' Variants that need a different sample definition are built by re-running
#' scripts 03 to 05 in a subprocess with the `ITAC_*` environment overrides
#' documented in `00_config.R`, so the alternative samples come from the same
#' code path as the main one rather than from a parallel implementation.
#'
#' Outputs: `outputs/tables/table8_robustness.csv`, Figure 8.

Sys.setenv(ITAC_LIB_MODE = "1")
source("R/paper1/07_models.R")
Sys.setenv(ITAC_LIB_MODE = "")
source("R/common/theme_itac.R")
suppressPackageStartupMessages({
  library(sandwich)
  library(lmtest)
})

banner("09_robustness")

# == build a variant sample by re-running the pipeline with overrides ====
build_variant <- function(suffix, env_extra = character()) {
  out <- file.path(paths$processed, paste0("analysis_recommendation_level", suffix, ".csv"))
  if (!file.exists(out)) {
    cat("  building variant", suffix, "...\n")
    env <- c(paste0("ITAC_OUT_SUFFIX=", suffix), env_extra)
    for (s in c("03_clean_recommendations.R", "04_merge_data.R", "05_variable_engineering.R")) {
      res <- system2("Rscript", c(file.path("R/paper1", s)), env = env,
                     stdout = FALSE, stderr = FALSE)
      if (res != 0) stop("variant build failed at ", s, " for suffix ", suffix)
    }
  }
  read_csv(out, show_col_types = FALSE, guess_max = 200000)
}

# == fit the M4 specification on one variant =============================
fit_variant <- function(tag, df_raw) {
  d <- prep_model_data(df_raw)
  form <- model_formula(drop_constant(rhs("econ_cs", "rectype", "facility", "timegeo"), d),
                        "center")
  m <- fit_cached(paste0("robust_", tag), form, d)
  s <- summarise_fit(m, paste0("robust_", tag))
  write_json(s, file.path(paths$outputs, "models", paste0("robust_", tag, ".json")),
             auto_unbox = TRUE, digits = 10, na = "null")
  s2c <- s$vc_sd_components$center^2
  list(
    row = tibble(variant = tag, n = nrow(df_raw),
                 centers = n_distinct(df_raw$CENTER),
                 impl_rate = mean(df_raw$implemented),
                 sd_center = sqrt(s2c),
                 icc_center = s2c / (s2c + LOGIT_RESID_VAR),
                 mor = mor_from_var(s2c)),
    re = setNames(s$re$center$mean, s$re$center$labels)
  )
}

main_df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
                    show_col_types = FALSE, guess_max = 100000)

variants <- list(
  list(tag = "main_FY2010_2022",   data = function() main_df),
  list(tag = "full_1981_2022",     data = function() build_variant("_full1981", "ITAC_WINDOW_MIN=1981")),
  list(tag = "pending_as_N",       data = function() build_variant("_pendN",   "ITAC_PENDING_AS_N=1")),
  list(tag = "threshold_50",       data = function() build_variant("_min50",   "ITAC_CENTER_MIN=50")),
  list(tag = "threshold_250",      data = function() build_variant("_min250",  "ITAC_CENTER_MIN=250")),
  list(tag = "manufacturing_only", data = function() filter(main_df, sector_group == "31-33")),
  list(tag = "outliers_excluded",  data = function() filter(main_df, outlier_top1pct == 0))
)

res <- lapply(variants, function(v) {
  cat("\n", v$tag, "\n", sep = "")
  fit_variant(v$tag, v$data())
})

# == center-effect stability: correlate each variant's REs with the main fit =
base_re <- res[[1]]$re
stab <- vapply(res[-1], function(r) {
  shared <- intersect(names(base_re), names(r$re))
  cor(base_re[shared], r$re[shared])
}, numeric(1))

t8 <- bind_rows(lapply(res, `[[`, "row")) |>
  mutate(across(where(is.numeric), ~ round(.x, 4)),
         re_corr_with_main = c(1.0, round(stab, 3)))

# == R6: linear probability model, center dummies, center-clustered SEs ===
mdf <- prep_model_data(main_df)
lpm_form <- as.formula(paste("implemented ~",
                             drop_constant(rhs("econ_cs", "rectype", "facility", "timegeo"), mdf),
                             "+ CENTER"))
lpm <- lm(lpm_form, data = mdf)
lpm_ct <- coeftest(lpm, vcov = vcovCL, cluster = ~ CENTER)
ctr <- grep("^CENTER", names(coef(lpm)), value = TRUE)
lpm_eff <- coef(lpm)[ctr]
lpm_sd <- sd(lpm_eff)
lpm_range <- max(lpm_eff) - min(lpm_eff)
# The dropped dummy is the reference center, at effect 0 by construction; the
# spread below is across the estimated dummies only, matching how the count
# model's random effects are compared.
lpm_names <- sub("^CENTER", "", ctr)
shared <- intersect(names(base_re), lpm_names)
lpm_corr <- cor(base_re[shared], lpm_eff[paste0("CENTER", shared)])

t8 <- bind_rows(t8, tibble(
  variant = "LPM_clustered (model form)", n = nrow(main_df),
  centers = n_distinct(main_df$CENTER), impl_rate = mean(main_df$implemented),
  sd_center = round(lpm_sd, 4), icc_center = NA_real_, mor = NA_real_,
  re_corr_with_main = round(lpm_corr, 3)
))
#' ### R7: controlling measure mix at the technology level
#'
#' The ladder controls measure mix with
#' `arc_type`, which has three levels. Script 13 shows that Centers specialise
#' sharply: the three largest ARC sections account for 62 to 89 percent of what
#' a Center recommends. A referee can therefore fairly object that Centers
#' recommending different technologies would differ for reasons unrelated to
#' delivery, and that a three-level control is too coarse to rule it out.
#'
#' This refits the M4 specification with `arc_group`, the 61-level technology
#' classification, in place of `arc_type`. It is the most demanding test of the
#' caseload explanation the data allows: if specialisation drives the Center
#' differences, this is where they should disappear.

mdf_g <- mdf |>
  mutate(arc_group_f = forcats::fct_lump_min(factor(arc_group), min = 50,
                                             other_level = "OTHER"))
cat("\narc_group levels entering the model:", nlevels(mdf_g$arc_group_f), "\n")

fixed_g <- drop_constant(
  sub("arc_type", "arc_group_f",
      rhs("econ_cs", "rectype", "facility", "timegeo"), fixed = TRUE), mdf_g)
m_arcgroup <- fit_cached("robust_arc_group",
                         model_formula(fixed_g, "center"), mdf_g)
s_ag <- summarise_fit(m_arcgroup, "robust_arc_group")
write_json(s_ag, file.path(paths$outputs, "models", "robust_arc_group.json"),
           auto_unbox = TRUE, digits = 10, na = "null")
s2c_ag <- s_ag$vc_sd_components$center^2
re_ag <- setNames(s_ag$re$center$mean, s_ag$re$center$labels)
shared_ag <- intersect(names(base_re), names(re_ag))

t8 <- bind_rows(t8, tibble(
  variant = "arc_group control (61-level measure mix)",
  n = nrow(mdf_g), centers = n_distinct(mdf_g$CENTER),
  impl_rate = mean(mdf_g$implemented),
  sd_center = round(sqrt(s2c_ag), 4),
  icc_center = round(s2c_ag / (s2c_ag + LOGIT_RESID_VAR), 4),
  mor = round(mor_from_var(s2c_ag), 4),
  re_corr_with_main = round(cor(base_re[shared_ag], re_ag[shared_ag]), 3)
))

narrate("Replacing the three-level measure-type control with the 61-level ARC ",
        sprintf("group classification gives a median odds ratio of %.3f, against ",
                mor_from_var(s2c_ag)),
        sprintf("%.3f in the main specification, and Center effects correlating ",
                t8$mor[t8$variant == "main_FY2010_2022"]),
        sprintf("%.2f with the main estimates.",
                cor(base_re[shared_ag], re_ag[shared_ag])))

interpret("This is the strongest available test of the caseload explanation, ",
          "and the explanation still fails. Centers specialise heavily by ",
          "technology, but controlling for technology at the level an engineer ",
          "would recognise does not absorb the Center differences. What ",
          "separates Centers is not which measures they recommend.")

write_csv(t8, file.path(paths$outputs, "tables", "table8_robustness.csv"))
print(as.data.frame(t8), row.names = FALSE)

mm <- t8[!is.na(t8$mor), ]
narrate(sprintf("Across the seven samples the median odds ratio runs from %.2f to ",
                min(mm$mor)),
        sprintf("%.2f, against %.2f in the main sample. ", max(mm$mor),
                t8$mor[t8$variant == "main_FY2010_2022"]),
        sprintf("Center effects correlate %.2f or better with the main estimates in ",
                min(t8$re_corr_with_main[-1], na.rm = TRUE)),
        sprintf("every variant. The full history covers %s recommendations across %d ",
                format(t8$n[t8$variant == "full_1981_2022"], big.mark = ","),
                t8$centers[t8$variant == "full_1981_2022"]),
        "centers and is the only variant that moves the number appreciably.")

interpret("No design choice we examined moves the substantive conclusion. ",
          "The full-history variant gives the lowest MOR, which is expected: ",
          "the older records have thinner field coverage and more centers that ",
          "no longer operate, so there is more measurement noise diluting the ",
          "center signal. Its center effects still correlate 0.83 with the ",
          "main estimates, so it is the same ranking measured less precisely, ",
          "not a different answer.")

interpret("Pending-as-N is identical to the main sample rather than merely ",
          "close. That is not a coding error: pending records sit almost ",
          "entirely in FY2023-2026, which the window already excludes. It is ",
          "worth stating explicitly because a reader seeing two identical rows ",
          "will otherwise assume the check did not run.")
cat(sprintf("\nLPM center-effect range (percentage points): %.1f\n", 100 * lpm_range))

narrate("The linear probability model with center fixed effects and ",
        sprintf("center-clustered standard errors puts %.0f percentage points between ",
                100 * lpm_range),
        "the strongest and weakest center, and its center effects correlate ",
        sprintf("%.2f with the mixed-model ranking.", lpm_corr))

interpret("This is the check that matters most, because it shares almost no ",
          "assumptions with the main specification. No logit link, no ",
          "normally distributed center effects, no assumption that center ",
          "effects are uncorrelated with the covariates, and no shrinkage. It ",
          "reproduces the same ordering. The finding is a property of the ",
          "data, not of the model we chose to describe it with.")
cat("Clustered-SE check on the economics block:\n")
print(lpm_ct[intersect(c("z_log_cost", "z_log_savings"), rownames(lpm_ct)), , drop = FALSE])

# == Figure 8: MOR across specifications =================================
plot_df <- t8 |>
  filter(!is.na(mor)) |>
  mutate(variant = factor(variant, levels = rev(variant)),
         is_main = variant == "main_FY2010_2022")

p8 <- ggplot(plot_df, aes(mor, variant)) +
  geom_vline(xintercept = 1, colour = ITAC_GRAY, linewidth = 0.35, linetype = "dashed") +
  geom_point(aes(colour = is_main), size = 2.2, stroke = 0.2) +
  geom_text(aes(label = sprintf("%.2f", mor)), hjust = -0.35, size = 2.5, colour = "#444444") +
  scale_colour_manual(values = c(`TRUE` = ITAC_ORANGE, `FALSE` = ITAC_BLUE), guide = "none") +
  coord_cartesian(xlim = c(0.95, max(plot_df$mor) + 0.12)) +
  labs(x = "Median odds ratio for center effect", y = NULL) +
  theme_itac() +
  theme(panel.grid.major.y = element_blank())
save_fig(p8, "fig8_robustness", width = 6.6, height = 3.8)

cat("Figure 8 and Table 8 written.\n")

next_step("The analysis is complete. Script 10 closes the loop differently: ",
          "it recomputes every numerical claim the manuscript makes, from the ",
          "committed artifacts, and fails loudly if any of them disagree. That ",
          "is what keeps the paper and the pipeline from drifting apart as ",
          "drafts are revised.")
