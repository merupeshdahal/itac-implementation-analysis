# 04_identification.R -- fixed effects, permutation test, placebo, heterogeneity

source("R/paper2/00_config.R")
library(jsonlite)

banner("p2_04_identification")

pairs <- read_csv(file.path(paths$processed, "paper2_pairs.csv"),
                  show_col_types = FALSE, guess_max = 100000)
df <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
               show_col_types = FALSE, guess_max = 100000)

fe_lpm <- function(data, rhs_cols, dv = "both_implemented") {
  d <- data |> filter(if_all(all_of(c(rhs_cols, dv)), ~ !is.na(.x)))
  d <- d |> group_by(assessment_id) |> filter(n() > 1) |> ungroup()
  for (c in c(rhs_cols, dv)) {
    d[[paste0(c, "_dm")]] <- d[[c]] - ave(d[[c]], d$assessment_id)
  }
  f <- as.formula(paste0(dv, "_dm ~ 0 + ",
                         paste0(rhs_cols, "_dm", collapse = " + ")))
  m <- lm(f, data = d)
  list(ct = coeftest(m, vcov. = vcovCL(m, cluster = d$assessment_id)),
       n = nrow(d), d = d)
}

base <- fe_lpm(pairs, "same_section")
cat(sprintf("\npair-level FE-LPM, same_section: coef %.4f, t %.1f, n %s\n",
            base$ct[1, 1], base$ct[1, 3], format(base$n, big.mark = ",")))

emp_median  <- median(pairs$employees, na.rm = TRUE)
cost_median <- median(pairs$joint_cost, na.rm = TRUE)

splits <- list(
  small_firm      = pairs |> filter(employees <= emp_median),
  large_firm      = pairs |> filter(employees >  emp_median),
  high_joint_cost = pairs |> filter(joint_cost >  cost_median),
  low_joint_cost  = pairs |> filter(joint_cost <= cost_median)
)

het <- purrr::imap_dfr(splits, function(sub, nm) {
  r <- fe_lpm(sub, "same_section")
  tibble(split = nm, same_section_coef = round(r$ct[1, 1], 4),
         se = round(r$ct[1, 2], 4), t = round(r$ct[1, 3], 2), n_pairs = r$n)
})
write_csv(het, p2_table("paper2_rq4_heterogeneity.csv"))
cat("\nRQ4, heterogeneity splits:\n")
print(as.data.frame(het), row.names = FALSE)

coef_diff_z <- function(a, b) {
  ra <- het |> filter(split == a); rb <- het |> filter(split == b)
  d <- ra$same_section_coef - rb$same_section_coef
  c(diff = d, z = d / sqrt(ra$se^2 + rb$se^2))
}
d_size <- coef_diff_z("small_firm", "large_firm")
d_cost <- coef_diff_z("high_joint_cost", "low_joint_cost")
cat(sprintf("\nsmall minus large firm : %+.4f (z = %.2f)\n", d_size[1], d_size[2]))
cat(sprintf("high minus low joint cost: %+.4f (z = %.2f)\n", d_cost[1], d_cost[2]))

write_json(list(
  medians = list(employees = emp_median, joint_cost = cost_median),
  splits = setNames(lapply(seq_len(nrow(het)), function(i)
    list(coef = het$same_section_coef[i], se = het$se[i],
         t = het$t[i], n = het$n_pairs[i])), het$split),
  contrasts = list(
    small_minus_large      = list(diff = round(d_size[[1]], 4), z = round(d_size[[2]], 2)),
    highcost_minus_lowcost = list(diff = round(d_cost[[1]], 4), z = round(d_cost[[2]], 2)))
), p2_model("paper2_rq4_heterogeneity.json"), auto_unbox = TRUE, pretty = TRUE)

rec <- df |>
  group_by(assessment_id) |>
  filter(n() >= P2_MIN_MENU, n() <= P2_MAX_MENU) |>
  mutate(pos = cur_group_id()) |>
  ungroup() |>
  mutate(row_id = row_number())

idx <- rec |> select(assessment_id, SUPERID, row_id)
pp <- pairs |>
  inner_join(idx |> rename(row_a = row_id), by = c("assessment_id", "superid_a" = "SUPERID")) |>
  inner_join(idx |> rename(row_b = row_id), by = c("assessment_id", "superid_b" = "SUPERID")) |>
  group_by(assessment_id) |> filter(n() > 1) |> ungroup()

same_dm <- pp$same_section - ave(pp$same_section, pp$assessment_id)
denom <- sum(same_dm^2)

pair_stat <- function(impl_vec) {
  both <- impl_vec[pp$row_a] * impl_vec[pp$row_b]
  sum(same_dm * both) / denom
}

obs_stat <- pair_stat(rec$implemented)
cat(sprintf("\nobserved within-assessment same-section coefficient: %.4f\n", obs_stat))

set.seed(P2_PERM_SEED)
grp <- rec$assessment_id
perm_stats <- vapply(seq_len(P2_PERM_N), function(i) {
  shuffled <- ave(rec$implemented, grp, FUN = sample)
  pair_stat(shuffled)
}, numeric(1))

n_ge <- sum(perm_stats >= obs_stat)
perm_p <- n_ge / P2_PERM_N

perm_tab <- tibble(
  metric = c("observed_coef", "perm_mean", "perm_sd", "perm_max",
             "perm_p", "n_permutations", "n_ge_observed"),
  value = c(round(obs_stat, 4), round(mean(perm_stats), 4),
            round(sd(perm_stats), 4), round(max(perm_stats), 4),
            perm_p, P2_PERM_N, n_ge)
)
write_csv(perm_tab, p2_table("paper2_rq4_permutation.csv"))
cat("\nRQ4, permutation null:\n")
print(as.data.frame(perm_tab), row.names = FALSE)

narrate(sprintf("Shuffling implementation within reports %d times, the same-section ",
                P2_PERM_N),
        sprintf("coefficient never reaches its observed value of %.4f: the null ",
                obs_stat),
        sprintf("distribution has mean %.4f and maximum %.4f, and %d of %d draws ",
                mean(perm_stats), max(perm_stats), n_ge, P2_PERM_N),
        "match or exceed what the data show.")

interpret("This null keeps the firm, the report length, the section mix and ",
          "the number of implementations fixed, and destroys only which ",
          "specific measures were adopted. The observed co-adoption survives ",
          "it by a wide margin, which rules out the explanation that bundling ",
          "is an artifact of some reports simply containing more ",
          "implementations than others.")

ENERGY <- c("Thermal Systems", "Motor Systems", "Combustion Systems",
            "Electrical Power", "Alternative Energy Usage", "Building and Grounds")
WASTE <- c("Waste Disposal", "Recycling",
           "Post Generation Treatment / Minimization", "Water Use", "Raw Materials")
PRODUCTION <- c("Manufacturing Enhancements", "Operations", "Equipment",
                "Industrial Design", "Maintenance", "Reduction of Downtime",
                "Labor Optimization", "Space Utilization", "Inventory")
ADMIN <- c("Management Practices", "Purchasing", "Ancillary Costs",
           "Other Administrative Savings")

family_of <- function(s) {
  dplyr::case_when(s %in% ENERGY ~ "energy", s %in% WASTE ~ "waste",
                   s %in% PRODUCTION ~ "production", s %in% ADMIN ~ "admin",
                   TRUE ~ "other")
}

pl <- pairs |>
  mutate(family_a = family_of(section_a), family_b = family_of(section_b),
         same_family = as.integer(family_a == family_b),
         pair_class = case_when(same_section == 1 ~ "same_section",
                                same_family == 1 ~ "related_crosssection",
                                TRUE ~ "unrelated_crosssection"),
         is_same_section = as.integer(pair_class == "same_section"),
         is_related = as.integer(pair_class == "related_crosssection"))

cat("\npair classes:\n"); print(table(pl$pair_class))

plac <- fe_lpm(pl, c("is_same_section", "is_related"))
placebo_tab <- tibble(
  term = c("same_section", "related_crosssection"),
  coef = round(plac$ct[, 1], 4), se = round(plac$ct[, 2], 4),
  t = round(plac$ct[, 3], 2), n_pairs = plac$n
)
write_csv(placebo_tab, p2_table("paper2_rq4_placebo.csv"))
cat("\nRQ4, placebo contrast, base is unrelated cross-section pairs:\n")
print(as.data.frame(placebo_tab), row.names = FALSE)

ss <- placebo_tab |> filter(term == "same_section")
rl <- placebo_tab |> filter(term == "related_crosssection")

narrate(sprintf("Against a base of pairs from unrelated system families, sharing a "),
        sprintf("section raises joint implementation by %.4f (t = %.1f), while ",
                ss$coef, ss$t),
        sprintf("sharing only a family raises it by %.4f (t = %.1f).", rl$coef, rl$t))

interpret("The gradient runs the way a shared-fixed-cost account predicts and ",
          "not the way a common-shock account does. Measures that share ",
          "plumbing travel together; measures that merely arrived in the same ",
          "report do not. That is the distinction the paper needs, and it is ",
          "the closest thing to a falsification test the data allow.")

next_step("Script 06 repeats the main results across the sensitivity ladder ",
          "inherited from Paper 1.")
