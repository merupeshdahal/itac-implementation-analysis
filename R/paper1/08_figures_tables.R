#' # 08. Reading the fitted models: tables 5-7 and figures 4-7
#'
#' Script 07 established the headline: between-center variance survives every
#' observable control, and the median odds ratio for the center effect is about
#' 1.59. That is an aggregate statement. This script asks the four follow-up
#' questions a reader will have.
#'
#' 1. **Which predictors actually move implementation, and by how much?**
#'    (Table 5, Figure 6)
#' 2. **How does the center variance behave across the control ladder?**
#'    (Table 6, Figure 5)
#' 3. **Which specific centers differ from the program mean?**
#'    (Figure 4, the caterpillar)
#' 4. **Does any of this look different when we count dollars instead of
#'    recommendations?** (Table 7, Figure 7)
#'
#' Question 4 is the one that turns out to matter most for policy, and it is
#' the reason the paper argues that program evaluation should report dollar
#' capture alongside implementation counts.
#'
#' This script only reads fits; it never estimates a multilevel model. Run
#' `07_models.R` first.
#'
#' The one thing it does estimate is the pair of center fixed-effect GLMs
#' behind Table 7, and those are deliberately fixed rather than random effects.
#' The dollar-weighted comparison asks how each center's own effect moves when
#' dollars replace counts, and shrinkage toward a common mean would partly
#' absorb exactly the movement we are trying to measure.

Sys.setenv(ITAC_LIB_MODE = "1")
source("R/paper1/07_models.R")
Sys.setenv(ITAC_LIB_MODE = "")
source("R/common/theme_itac.R")

banner("08_figures_tables")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)
cs <- read_csv(file.path(paths$processed, "center_summary.csv"), show_col_types = FALSE)
mdf <- prep_model_data(df)

load_fit <- function(name) {
  p <- file.path(paths$cache, paste0("fit_", name, ".rds"))
  if (!file.exists(p)) return(NULL)
  readRDS(p)
}
LADDER <- c("M0", "M1A", "M1B", "M2", "M3", "M4", "M5")
ALL    <- c(LADDER, "M5PB", "M7_attractive", "M7_marginal")
fits <- setNames(lapply(ALL, load_fit), ALL)
fits <- fits[!vapply(fits, is.null, logical(1))]
stopifnot("07_models.R must run first" = length(fits) > 0)

sums <- setNames(lapply(names(fits), function(n) summarise_fit(fits[[n]], n)), names(fits))

#' ## 1. What moves implementation (Table 5)
#'
#' Every fixed effect from every model in the ladder, in long format, with odds
#' ratios alongside the log-odds coefficients. Continuous predictors are
#' z-scored, so an odds ratio here reads as "the multiplicative change in
#' implementation odds per one standard deviation of this predictor".
t5 <- map_dfr(names(sums), function(n) {
  s <- sums[[n]]
  fe <- map_dfr(names(s$fe), function(term) {
    e <- s$fe[[term]]
    tibble(model = n, term = term, estimate = e$estimate, se = e$se,
           z = e$z, p = e$p, odds_ratio = exp(e$estimate))
  })
  vcs <- tibble(model = n, term = paste0("sd(", names(s$vc_sd_components), ")"),
                estimate = unlist(s$vc_sd_components),
                se = NA_real_, z = NA_real_, p = NA_real_, odds_ratio = NA_real_)
  bind_rows(fe, vcs)
}) |>
  mutate(across(c(estimate, se, z, odds_ratio), ~ round(.x, 4)),
         p = signif(p, 4))
write_csv(t5, file.path(paths$outputs, "tables", "table5_regression_results.csv"))

m5s <- sums[["M5"]]
or_of <- function(term, model = "M5") exp(sums[[model]]$fe[[term]]$estimate)
narrate(sprintf("In the full model, one standard deviation of log cost carries an "),
        sprintf("odds ratio of %.2f and one standard deviation of log savings %.2f. ",
                or_of("z_log_cost"), or_of("z_log_savings")),
        sprintf("The ratio of the two coefficients is %.1f to 1. ",
                abs(m5s$fe$z_log_cost$estimate) / m5s$fe$z_log_savings$estimate),
        sprintf("Rebate-flagged measures implement more often (%.2f), later ",
                or_of("rebate_flag")),
        sprintf("positions in the report do worse (%.2f per SD), and one standard ",
                or_of("z_rec_order")),
        sprintf("deviation of the center distribution is worth %.2f.",
                exp(m5s$vc_sd_components$center)))

interpret("This is RQ3, and the ordering is the answer. Cost deters about ",
          sprintf("%.1f times more strongly than equivalent savings attract, ",
                  abs(m5s$fe$z_log_cost$estimate) / m5s$fe$z_log_savings$estimate),
          "which is a real asymmetry and not what a purely financial account ",
          "of the decision would predict. And the center effect outranks ",
          "savings: which center writes the recommendation matters more for ",
          "whether it gets done than how much money it would save. Only ",
          "upfront cost beats it.")

interpret("Facility characteristics contribute almost nothing. Sales, ",
          "employment and plant area all carry odds ratios within a few points ",
          "of one. Where a recommendation stands economically matters ",
          "enormously; how large the client is barely matters at all.")

#' ## 2. The variance across the ladder (Table 6, Figure 5)
#'
#' The same numbers script 07 printed, assembled into the table the manuscript
#' prints and the figure that makes the point visually. The column to read is
#' `var_center`: flat across the whole control sequence, then rising when the
#' assessment level enters.
null_var <- (sums$M0$vc_sd_components$center)^2
t6 <- map_dfr(intersect(LADDER, names(sums)), function(n) {
  d <- decomposition(sums[[n]])
  tibble(model = n, var_center = d$var_center, var_assessment = d$var_assessment,
         icc_center = d$icc_center, icc_assessment = d$icc_assessment,
         mor_center = d$mor_center,
         pct_center_var_reduction_vs_null = 100 * (null_var - d$var_center) / null_var)
}) |>
  mutate(across(where(is.numeric), ~ round(.x, 4)))
write_csv(t6, file.path(paths$outputs, "tables", "table6_variance_decomposition.csv"))
cat("Table 6:\n"); print(as.data.frame(t6), row.names = FALSE)

interpret("A flat line is the result here. Readers are used to seeing a ",
          "variance component shrink as controls are added, and its refusal to ",
          "shrink is the paper's central empirical fact. The percentage ",
          "reduction column is negative throughout, meaning the center ",
          "variance is marginally larger after conditioning than before.")

#' ## 3. Which centers (Figure 4)
#'
#' The aggregate variance says centers differ. This says which ones, and with
#' what confidence. Each point is a center's empirical Bayes estimate from the
#' full model, with a 95 percent interval; centers whose interval excludes zero
#' are distinguishable from the program mean.
#'
#' Centers are anonymised C01 to C37 in adjusted-effect order. The named
#' mapping goes to the appendix rather than onto the figure, because the paper
#' is making a claim about a distribution of institutional performance, not
#' publishing a league table of named universities.
src <- if ("M5" %in% names(sums)) "M5" else "M4"
re  <- sums[[src]]$re$center
cat_df <- tibble(center = re$labels, effect = re$mean, sd = re$sd) |>
  arrange(effect) |>
  mutate(anon = sprintf("C%02d", row_number()),
         lo = effect - 1.96 * sd, hi = effect + 1.96 * sd,
         sig = lo > 0 | hi < 0,
         band = if_else(sig, "CI excludes zero", "CI crosses zero"))
write_csv(cat_df |> select(anon, center, effect, sd, lo, hi, sig),
          file.path(paths$outputs, "appendix", "center_effect_named_mapping.csv"))

narrate(sprintf("%d of the %d centers have intervals excluding zero. The ",
                sum(cat_df$sig), nrow(cat_df)),
        sprintf("adjusted effects run from %.2f to %.2f on the log-odds scale, ",
                min(cat_df$effect), max(cat_df$effect)),
        sprintf("a factor of %.1f in odds between the strongest and the weakest ",
                exp(max(cat_df$effect) - min(cat_df$effect))),
        "center for an identical recommendation profile.")

interpret("Adjustment moved the variance so little that the adjusted ranking ",
          "largely preserves the raw one. That is the substantive point: the ",
          "centers that looked strong on raw rates are not riding easy ",
          "caseloads. The intervals are wide for the smaller centers, which is ",
          "the shrinkage doing its job rather than a defect.")

p4 <- ggplot(cat_df, aes(effect, factor(anon, levels = anon))) +
  geom_vline(xintercept = 0, colour = ITAC_GRAY, linewidth = 0.35, linetype = "dashed") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0,
                 colour = "#C3C7CC", linewidth = 0.4) +
  geom_point(aes(colour = band), size = 1.1, stroke = 0.2) +
  scale_colour_manual(values = c("CI crosses zero" = ITAC_BLUE,
                                 "CI excludes zero" = ITAC_ORANGE), name = NULL) +
  labs(x = "Adjusted center effect (log-odds), full model", y = NULL) +
  theme_itac() +
  theme(axis.text.y = element_text(size = 5.5),
        panel.grid.major.y = element_blank(),
        legend.position = c(0.98, 0.03), legend.justification = c(1, 0))
save_fig(p4, "fig4_center_caterpillar", width = 7.2, height = 5.4)

# == Figure 5: variance across the control ladder ========================
lab <- c(M0 = "Null", M1B = "+ economics", M2 = "+ rec type",
         M3 = "+ facility", M4 = "+ year/region", M5 = "+ assessment RI")
fig5_df <- t6 |>
  filter(model %in% names(lab)) |>
  mutate(label = factor(unname(lab[model]), levels = unname(lab)))

p5 <- ggplot(fig5_df, aes(label, var_center)) +
  geom_col(width = 0.62, fill = ITAC_BLUE) +
  geom_text(aes(label = sprintf("%.3f", var_center)), vjust = -0.6,
            size = 2.6, colour = ITAC_DARK) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(x = NULL, y = "Center-level variance (latent logit scale)") +
  theme_itac() +
  theme(panel.grid.major.x = element_blank())
save_fig(p5, "fig5_variance_decomposition", width = 6.4, height = 3.6)

#' ## 4. What the coefficients mean in probability (Figure 6)
#'
#' Odds ratios are hard to feel. This translates the three economic
#' coefficients into predicted implementation probability across the range each
#' variable actually takes.
#'
#' Read it as a shape, not as a population average. The reference profile holds
#' every other z-scored predictor at its mean and every dummy at its base
#' level, so the curve is the intercept plus the term of interest. A different
#' reference profile shifts the level of the curves without changing their
#' slopes, and the slopes are the point.
# The reference profile holds every other z-scored predictor at its mean and
# every dummy at its base level, so the curve is the intercept plus the term
# of interest. It is a shape, not a population average.
curve_df <- function(model_name, raw_col, z_term, grid) {
  s <- sums[[model_name]]
  if (is.null(s) || is.null(s$fe[[z_term]])) return(NULL)
  beta  <- s$fe[[z_term]]$estimate
  icept <- s$fe[["(Intercept)"]]$estimate
  lg <- log1p(df[[raw_col]])
  z  <- (log1p(grid) - mean(lg)) / sd(lg)
  tibble(x = grid, p = plogis(icept + beta * z))
}

specs6 <- list(
  list(label = "Payback (years)", raw = "payback_years", z = "z_log_payback",
       grid = seq(0.05, 10, length.out = 200), model = "M5PB", logx = FALSE),
  list(label = "Recommended cost (2024 $)", raw = "recommended_cost_real", z = "z_log_cost",
       grid = exp(seq(log(100), log(1e6), length.out = 200)), model = "M5", logx = TRUE),
  list(label = "Annual savings (2024 $)", raw = "total_annual_savings_real", z = "z_log_savings",
       grid = exp(seq(log(100), log(1e6), length.out = 200)), model = "M5", logx = TRUE)
)
panels <- lapply(specs6, function(sp) {
  d <- curve_df(sp$model, sp$raw, sp$z, sp$grid)
  if (is.null(d)) return(NULL)
  list(data = d, spec = sp)
})
panels <- panels[!vapply(panels, is.null, logical(1))]
ylim6 <- range(unlist(lapply(panels, function(p) p$data$p)))

# The two dollar panels need a log x axis and payback needs a linear one, and
# ggplot cannot vary the x transform across facets, so the three are drawn
# separately and combined. They share a y range so the slopes are comparable.
p6_parts <- lapply(seq_along(panels), function(i) {
  pl <- ggplot(panels[[i]]$data, aes(x, p)) +
    geom_line(colour = ITAC_BLUE, linewidth = 0.8) +
    coord_cartesian(ylim = ylim6) +
    labs(x = panels[[i]]$spec$label,
         y = if (i == 1) "Pr(implemented), reference profile" else NULL) +
    theme_itac() +
    theme(axis.title.x = element_text(size = 8.5))
  if (panels[[i]]$spec$logx) {
    # Extra expansion keeps the 1,000,000 tick label inside the panel.
    pl <- pl + scale_x_log10(breaks = 10^(2:6), labels = scales::label_comma(),
                             expand = expansion(mult = 0.10))
  }
  if (i > 1) pl <- pl + theme(axis.text.y = element_blank())
  pl
})

p6 <- Reduce(`+`, p6_parts) +
  plot_layout(nrow = 1) +
  plot_annotation(theme = theme_itac(base_size = 10))
save_fig(p6, "fig6_marginal_effects", width = 9.6, height = 3.1)

#' ## 5. Counting dollars instead of recommendations (Table 7, Figure 7)
#'
#' Every result so far treats recommendations as equally important. They are
#' not. A measure saving 500 dollars a year and one saving 500,000 both count
#' once toward an implementation rate, which is how a program can implement
#' nearly half of what it recommends while capturing barely a third of the
#' value it identifies.
#'
#' Two tests. First, re-estimate center effects with recommendations weighted
#' by the dollars they would save, and see whether centers keep their places.
#' Second, compare each center's dollar capture rate to its count rate
#' directly.
# Center fixed effects, unweighted vs weighted by the dollars each
# recommendation would save. If centers ranked the same on dollars as on
# counts the two effect vectors would correlate near 1.
fe_form <- as.formula(paste("implemented ~", drop_constant(rhs("econ_cs", "rectype",
                                                               "facility", "timegeo"), mdf),
                            "+ CENTER"))
w <- pmax(df$total_annual_savings_real, 1)
w <- w / mean(w)

glm_u <- glm(fe_form, data = mdf, family = binomial())
# The dollar weights are continuous, so glm warns about non-integer successes.
# The warning is about the binomial likelihood's interpretation, not the fit:
# these are analytic weights and the coefficients are the weighted-score
# solution we want. Only the point estimates are used below, never the SEs.
glm_w <- suppressWarnings(
  glm(fe_form, data = mdf, family = binomial(), weights = w))

ctr_terms <- grep("^CENTER", names(coef(glm_u)), value = TRUE)
eff_u <- coef(glm_u)[ctr_terms]
eff_w <- coef(glm_w)[ctr_terms]

t7 <- tibble(
  quantity = c("center fixed-effect SD (count model)",
               "center fixed-effect SD (dollar-weighted model)",
               "correlation of center effects (count vs dollar)",
               "overall implementation rate (count)",
               "overall dollar capture rate"),
  value = c(sd(eff_u), sd(eff_w), cor(eff_u, eff_w),
            mean(df$implemented),
            sum(df$total_annual_savings_real * df$implemented) /
              sum(df$total_annual_savings_real))
) |> mutate(value = round(value, 4))
write_csv(t7, file.path(paths$outputs, "tables", "table7_dollar_capture.csv"))
cat("\nTable 7:\n"); print(as.data.frame(t7), row.names = FALSE)

narrate(sprintf("Weighting by dollars widens the spread of center effects from a "),
        sprintf("standard deviation of %.2f to %.2f, a %.0f percent increase, and the ",
                t7$value[1], t7$value[2], 100 * (t7$value[2] / t7$value[1] - 1)),
        sprintf("two sets of center effects correlate only %.2f. The program ",
                t7$value[3]),
        sprintf("implements %.1f percent of recommendations but captures %.1f percent ",
                100 * t7$value[4], 100 * t7$value[5]),
        sprintf("of the recommended dollars, and %.0f percent of centers capture ",
                100 * mean(cs$dollar_capture_rate < cs$raw_impl_rate)),
        "below their own count rate.")

interpret("A correlation of ",
          sprintf("%.2f is the number to take away. ", t7$value[3]),
          "Count-based and dollar-based rankings are related but far from the ",
          "same: some centers that look ordinary on counts are strong where ",
          "the money is, and some that look strong are converting mostly small ",
          "measures. An evaluation regime reporting only implementation counts ",
          "cannot see this at all.")

interpret("The direction is systematic rather than idiosyncratic. Dollar ",
          "capture falls below the count rate at the overwhelming majority of ",
          "centers, which means implemented measures skew cheap and small ",
          "everywhere, not at a few unusual places. That is consistent with ",
          "the cost coefficient in Table 5: the same force that makes ",
          "expensive recommendations less likely to be implemented also makes ",
          "the dollars harder to capture than the counts suggest.")

p7 <- ggplot(cs, aes(raw_impl_rate, dollar_capture_rate)) +
  geom_abline(slope = 1, intercept = 0, colour = ITAC_GRAY,
              linewidth = 0.35, linetype = "dashed") +
  geom_point(aes(size = recommended_dollars_real), colour = ITAC_BLUE,
             alpha = 0.75, stroke = 0.2) +
  scale_size_continuous(range = c(1.0, 4.6), guide = "none") +
  annotate("text", x = 0.75, y = 0.75, hjust = 1, vjust = -0.5, size = 2.6,
           colour = "#555555", label = "dollar capture = count rate") +
  coord_cartesian(xlim = c(0.15, 0.75), ylim = c(0.05, 0.75)) +
  labs(x = "Raw implementation rate (count basis)", y = "Dollar capture rate") +
  theme_itac(base_size = 10)
save_fig(p7, "fig7_dollar_capture", width = 6.2, height = 4.8)

cat(sprintf("\nCenters with dollar capture below their count rate: %.0f%%\n",
            100 * mean(cs$dollar_capture_rate < cs$raw_impl_rate)))
cat("Figures 4-7 and Tables 5-7 written.\n")

next_step("Everything to this point rests on one set of design choices: this ",
          "fiscal-year window, this center-size threshold, this treatment of ",
          "pending records, this model form. Script 09 varies each of them in ",
          "turn and reports what happens to the center effect. A result that ",
          "only holds under the analyst's preferred specification is not a ",
          "result, so this is where the finding is either confirmed or ",
          "qualified.")
