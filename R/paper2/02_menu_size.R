# 02_menu_size.R -- menu size and within-report conditional logit

source("R/paper2/00_config.R")
library(jsonlite)

banner("p2_02_menu_size")

df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

assess <- df |>
  group_by(assessment_id) |>
  summarise(menu_size = n(),
            impl_count = sum(implemented),
            impl_rate = mean(implemented),
            center = first(CENTER),
            year = first(assessment_year),
            employees = first(employees),
            log_cost_mean = mean(log_cost, na.rm = TRUE),
            log_savings_mean = mean(log_savings, na.rm = TRUE),
            .groups = "drop") |>
  mutate(log_menu = log(menu_size))

fit_dat <- assess |>
  filter(is.finite(log_menu), is.finite(log_cost_mean), is.finite(log_savings_mean))

ols_menu <- lm(impl_rate ~ log_menu + log_cost_mean + log_savings_mean, data = fit_dat)

ct <- coeftest(ols_menu, vcov. = vcovHC(ols_menu, type = "HC1"))
ci <- coefci(ols_menu, vcov. = vcovHC(ols_menu, type = "HC1"))

rq1 <- tibble(
  term  = rownames(ct),
  coef  = round(ct[, 1], 4),
  se    = round(ct[, 2], 4),
  t     = round(ct[, 3], 4),
  p     = round(ct[, 4], 4),
  ci_lo = round(ci[, 1], 4),
  ci_hi = round(ci[, 2], 4)
)
write_csv(rq1, p2_table("paper2_rq1_menu_regression.csv"))
cat("\nRQ1, per-report implementation rate on log menu size:\n")
print(as.data.frame(rq1), row.names = FALSE)

cnt <- lm(impl_count ~ menu_size, data = assess)
cnt_slope <- coef(cnt)[["menu_size"]]
cnt_r <- cor(assess$menu_size, assess$impl_count)

menu_coef <- rq1 |> filter(term == "log_menu")

narrate(sprintf("A doubling of report length moves the per-recommendation rate by %.1f ",
                100 * menu_coef$coef * log(2)),
        sprintf("percentage points (coefficient %.4f on log menu size, p = %.3f), ",
                menu_coef$coef, menu_coef$p),
        "after controlling for the report's mean cost and savings. The ",
        sprintf("number implemented rises %.2f per additional recommendation ",
                cnt_slope),
        sprintf("offered (r = %.2f).", cnt_r))

interpret("Flat in rate and rising in count is the signature of separable ",
          "decisions. A firm handed twice as many recommendations implements ",
          "roughly twice as many, not the same number spread thinner. Whatever ",
          "limits implementation, it is not the length of the list.")

vary_ids <- df |>
  group_by(assessment_id) |>
  summarise(m = mean(implemented), k = n(), .groups = "drop") |>
  filter(m > 0, m < 1, k >= 2) |>
  pull(assessment_id)

PRED <- c("log_cost", "log_savings", "log_payback", "rec_order")

dv <- df |>
  filter(assessment_id %in% vary_ids) |>
  filter(if_all(all_of(PRED), is.finite))

cat(sprintf("\nreports with within-report variation: %s of %s (%.1f percent)\n",
            format(length(vary_ids), big.mark = ","),
            format(n_distinct(df$assessment_id), big.mark = ","),
            100 * length(vary_ids) / n_distinct(df$assessment_id)))
cat(sprintf("recommendations contributing: %s\n", format(nrow(dv), big.mark = ",")))

dm <- dv |>
  group_by(assessment_id) |>
  mutate(across(all_of(c(PRED, "implemented")), ~ .x - mean(.x), .names = "{.col}_dm")) |>
  ungroup()

lpm <- lm(implemented_dm ~ 0 + log_cost_dm + log_savings_dm + log_payback_dm + rec_order_dm,
          data = dm)
lpm_ct <- coeftest(lpm, vcov. = vcovCL(lpm, cluster = dm$assessment_id))

lpm_tbl <- tibble(term = PRED,
                  coef = round(lpm_ct[, 1], 4), se = round(lpm_ct[, 2], 4),
                  t = round(lpm_ct[, 3], 4), p = round(lpm_ct[, 4], 4))
write_csv(lpm_tbl, p2_table("paper2_rq2_lpm_fe.csv"))
cat("\nRQ2, fixed-effects linear probability model:\n")
print(as.data.frame(lpm_tbl), row.names = FALSE)

write_json(list(
  model = "LPM_assessment_FE",
  n_obs = nrow(dm),
  n_assessments = n_distinct(dm$assessment_id),
  r2_within = round(summary(lpm)$r.squared, 4),
  coefficients = setNames(lapply(seq_len(nrow(lpm_tbl)), function(i)
    list(coef = lpm_tbl$coef[i], se = lpm_tbl$se[i],
         t = lpm_tbl$t[i], p = lpm_tbl$p[i])), lpm_tbl$term)
), p2_model("paper2_rq2_lpm_fe.json"), auto_unbox = TRUE, pretty = TRUE)

clogit_fit <- clogit(implemented ~ log_cost + log_savings + log_payback +
                       rec_order + strata(assessment_id), data = dv)
cs <- summary(clogit_fit)$coefficients

clog_tbl <- tibble(term = rownames(cs),
                   coef = round(cs[, "coef"], 4),
                   se   = round(cs[, "se(coef)"], 4),
                   z    = round(cs[, "z"], 4),
                   p    = round(cs[, "Pr(>|z|)"], 6),
                   OR   = round(exp(cs[, "coef"]), 4))
write_csv(clog_tbl, p2_table("paper2_rq2_conditional_logit.csv"))
cat("\nRQ2, within-report conditional logit:\n")
print(as.data.frame(clog_tbl), row.names = FALSE)

sds <- sapply(PRED, function(v) sd(dv[[v]]))
per_sd <- tibble(term = PRED,
                 sd = round(sds[PRED], 4),
                 or_per_sd = round(exp(clog_tbl$coef[match(PRED, clog_tbl$term)] * sds[PRED]), 4),
                 lo_per_sd = round(exp((clog_tbl$coef - 1.96 * clog_tbl$se)[match(PRED, clog_tbl$term)] * sds[PRED]), 4),
                 hi_per_sd = round(exp((clog_tbl$coef + 1.96 * clog_tbl$se)[match(PRED, clog_tbl$term)] * sds[PRED]), 4))
write_csv(per_sd, p2_table("paper2_rq2_or_per_sd.csv"))
cat("\nRQ2, odds ratios per sample standard deviation:\n")
print(as.data.frame(per_sd), row.names = FALSE)

write_json(list(
  model = "conditional_logit",
  n_obs = clogit_fit$n,
  n_groups = n_distinct(dv$assessment_id),
  loglik = round(as.numeric(clogit_fit$loglik[2]), 2),
  coefficients = setNames(lapply(seq_len(nrow(clog_tbl)), function(i)
    list(coef = clog_tbl$coef[i], se = clog_tbl$se[i], z = clog_tbl$z[i],
         p = clog_tbl$p[i], OR = clog_tbl$OR[i],
         OR_per_sd = per_sd$or_per_sd[match(clog_tbl$term[i], per_sd$term)])),
    clog_tbl$term)
), p2_model("paper2_rq2_clogit.json"), auto_unbox = TRUE, pretty = TRUE)

pb <- per_sd |> filter(term == "log_payback")
ct_ <- per_sd |> filter(term == "log_cost")
sv <- per_sd |> filter(term == "log_savings")

narrate(sprintf("Within a single report, one standard deviation of log payback carries "),
        sprintf("an odds ratio of %.2f, log cost %.2f and log savings %.2f. ",
                pb$or_per_sd, ct_$or_per_sd, sv$or_per_sd),
        sprintf("The estimates rest on %s recommendations in %s reports.",
                format(nrow(dv), big.mark = ","),
                format(n_distinct(dv$assessment_id), big.mark = ",")))

interpret("Conditioning on the report removes the firm, so these are not ",
          "estimates of which firms implement. They are estimates of how a ",
          "firm chooses among the options it was actually given, and payback ",
          "is what decides the contest. That the ranking survives differencing ",
          "away the firm is what makes it about the measures rather than about ",
          "who received them.")

next_step("Script 03 turns to whether the choices are separable at all, or ",
          "whether measures are adopted in bundles.")
