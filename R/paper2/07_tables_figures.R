# 07_tables_figures.R -- Paper 2 tables and figures

source("R/paper2/00_config.R")
library(jsonlite)

banner("p2_07_tables_figures")

formals(save_fig)$dpi <- 600

df    <- read_csv(file.path(paths$processed, "analysis_recommendation_level.csv"),
                  show_col_types = FALSE, guess_max = 100000)
pairs <- read_csv(file.path(paths$processed, "paper2_pairs.csv"),
                  show_col_types = FALSE, guess_max = 100000)
cooc  <- read_csv(file.path(paths$processed, "paper2_arc_cooccurrence.csv"),
                  show_col_types = FALSE)
tbl <- function(f) read_csv(p2_table(f), show_col_types = FALSE)

ms <- df |>
  group_by(assessment_id) |>
  summarise(menu_size = n(), impl_rate = mean(implemented),
            impl_count = sum(implemented), .groups = "drop") |>
  filter(menu_size >= 2, menu_size <= 20) |>
  group_by(menu_size) |>
  summarise(rate = mean(impl_rate), rate_se = sd(impl_rate) / sqrt(n()),
            count = mean(impl_count), count_se = sd(impl_count) / sqrt(n()),
            n = n(), .groups = "drop")

p1a <- ggplot(ms, aes(menu_size, rate)) +
  geom_hline(yintercept = mean(df$implemented), colour = ITAC_GRAY,
             linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = rate - 1.96 * rate_se, ymax = rate + 1.96 * rate_se),
                width = 0, colour = ITAC_BLUE, linewidth = 0.3) +
  geom_point(colour = ITAC_BLUE, size = 1.1) +
  geom_line(colour = ITAC_BLUE, linewidth = 0.3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Recommendations per report", y = "Per-recommendation implementation rate") +
  theme_itac(base_size = 11)

p1b <- ggplot(ms, aes(menu_size, count)) +
  geom_errorbar(aes(ymin = count - 1.96 * count_se, ymax = count + 1.96 * count_se),
                width = 0, colour = ITAC_ORANGE, linewidth = 0.3) +
  geom_point(colour = ITAC_ORANGE, size = 1.1) +
  geom_line(colour = ITAC_ORANGE, linewidth = 0.3) +
  labs(x = "Recommendations per report", y = "Recommendations implemented") +
  theme_itac(base_size = 11)

save_fig(p1a + p1b + patchwork::plot_annotation(tag_levels = "a") &
           theme(plot.tag = element_text(size = 11, face = "bold")),
         p2_fig(1, "menu_size"), width = 7.2, height = 3.0)

p1_fe <- function(model, term) {
  j <- fromJSON(file.path(paths$outputs, "models", paste0(model, ".json")),
                simplifyVector = FALSE)
  e <- j$fe[[term]]
  if (is.null(e)) return(NULL)
  c(est = e$estimate, se = e$se)
}

between <- bind_rows(
  tibble(term = "log_cost",    !!!p1_fe("M5",   "z_log_cost")),
  tibble(term = "log_savings", !!!p1_fe("M5",   "z_log_savings")),
  tibble(term = "log_payback", !!!p1_fe("M5PB", "z_log_payback")),
  tibble(term = "rec_order",   !!!p1_fe("M5",   "z_rec_order"))
) |>
  transmute(term, scope = "Between firms",
            or = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se))

within <- tbl("paper2_rq2_or_per_sd.csv") |>
  transmute(term, scope = "Within report",
            or = or_per_sd, lo = lo_per_sd, hi = hi_per_sd)

LBL <- c(log_cost = "Cost", log_savings = "Savings",
         log_payback = "Payback", rec_order = "Report position")

fig2_dat <- bind_rows(between, within) |>
  mutate(label = factor(LBL[term], levels = rev(unname(LBL))),
         scope = factor(scope, levels = c("Within report", "Between firms")))

p2 <- ggplot(fig2_dat, aes(or, label, colour = scope)) +
  geom_vline(xintercept = 1, colour = ITAC_GRAY, linetype = "dashed", linewidth = 0.3) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.4,
                 position = position_dodge(width = 0.55)) +
  geom_point(size = 1.6, position = position_dodge(width = 0.55)) +
  scale_colour_manual(values = c("Within report" = ITAC_BLUE,
                                 "Between firms" = ITAC_ORANGE), name = NULL) +
  labs(x = "Odds ratio per standard deviation", y = NULL) +
  theme_itac(base_size = 11) + theme(legend.position = "bottom")

save_fig(p2, p2_fig(2, "within_report"), width = 6.2, height = 3.2)

peer <- df |>
  group_by(assessment_id, arc_section) |>
  mutate(sec_impl = sum(implemented), sec_n = n()) |>
  ungroup() |>
  filter(sec_n > 1) |>
  mutate(any_peer = (sec_impl - implemented) > 0)

p3a_dat <- peer |>
  group_by(any_peer) |>
  summarise(rate = mean(implemented), se = sd(implemented) / sqrt(n()),
            n = n(), .groups = "drop") |>
  mutate(lab = factor(if_else(any_peer, "A same-section\nsibling implemented",
                              "No same-section\nsibling implemented"),
                      levels = c("No same-section\nsibling implemented",
                                 "A same-section\nsibling implemented")))

p3a <- ggplot(p3a_dat, aes(lab, rate, fill = any_peer)) +
  geom_col(width = 0.55) +
  geom_errorbar(aes(ymin = rate - 1.96 * se, ymax = rate + 1.96 * se),
                width = 0.12, linewidth = 0.3, colour = ITAC_DARK) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * rate)), vjust = -1.6, size = 3.1) +
  scale_fill_manual(values = c(`FALSE` = ITAC_GRAY, `TRUE` = ITAC_BLUE), guide = "none") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.18))) +
  labs(x = NULL, y = "Own implementation rate") +
  theme_itac(base_size = 11)

p3b_dat <- pairs |>
  group_by(same_section) |>
  summarise(rate = mean(both_implemented), se = sd(both_implemented) / sqrt(n()),
            .groups = "drop") |>
  mutate(lab = if_else(same_section == 1, "Same section", "Different sections"))

p3b <- ggplot(p3b_dat, aes(lab, rate, fill = factor(same_section))) +
  geom_col(width = 0.55) +
  geom_errorbar(aes(ymin = rate - 1.96 * se, ymax = rate + 1.96 * se),
                width = 0.12, linewidth = 0.3, colour = ITAC_DARK) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * rate)), vjust = -1.6, size = 3.1) +
  scale_fill_manual(values = c(`0` = ITAC_GRAY, `1` = ITAC_BLUE), guide = "none") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.18))) +
  labs(x = NULL, y = "Both members of the pair implemented") +
  theme_itac(base_size = 11)

save_fig(p3a + p3b + patchwork::plot_annotation(tag_levels = "a") &
           theme(plot.tag = element_text(size = 11, face = "bold")),
         p2_fig(3, "bundling"), width = 7.2, height = 3.2)

top_sections <- df |> count(arc_section, sort = TRUE) |> head(10) |> pull(arc_section)

heat <- cooc |>
  filter(section_a %in% top_sections, section_b %in% top_sections) |>
  select(section_a, section_b, lift)
heat <- bind_rows(heat, heat |> filter(section_a != section_b) |>
                    rename(section_a = section_b, section_b = section_a))

short <- function(x) {
  x <- gsub(" Systems", "", x)
  x <- gsub("Post Generation Treatment / Minimization", "Post-Gen Treatment", x)
  x <- gsub("Manufacturing Enhancements", "Mfg Enhancements", x)
  substr(x, 1, 22)
}

p4 <- ggplot(heat, aes(short(section_a), short(section_b), fill = lift)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.2f", lift)), size = 2.9, colour = ITAC_DARK) +
  scale_fill_gradient2(low = "#F2F5F9", mid = "#BBD0E6", high = ITAC_BLUE,
                       midpoint = 1, name = "Lift") +
  labs(x = NULL, y = NULL) +
  theme_itac(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(), axis.line = element_blank(),
        axis.ticks = element_blank())

save_fig(p4, p2_fig(4, "coadoption_heatmap"), width = 7.0, height = 5.6)

het <- tbl("paper2_rq4_heterogeneity.csv")
plac <- tbl("paper2_rq4_placebo.csv")
pooled_ct <- read_csv(p2_table("paper2_rq4_placebo.csv"), show_col_types = FALSE)

fig5 <- bind_rows(
  het |> transmute(label = recode(split,
                                  small_firm = "Small firms",
                                  large_firm = "Large firms",
                                  high_joint_cost = "High joint cost",
                                  low_joint_cost = "Low joint cost"),
                   coef = same_section_coef, se = se, grp = "Splits"),
  plac |> transmute(label = recode(term,
                                   same_section = "Same section (vs unrelated)",
                                   related_crosssection = "Related cross-section (placebo)"),
                    coef, se, grp = "Placebo")
) |>
  mutate(label = factor(label, levels = rev(label)))

p5 <- ggplot(fig5, aes(coef, label, colour = grp)) +
  geom_vline(xintercept = 0, colour = ITAC_GRAY, linetype = "dashed", linewidth = 0.3) +
  geom_errorbarh(aes(xmin = coef - 1.96 * se, xmax = coef + 1.96 * se),
                 height = 0, linewidth = 0.4) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = c(Splits = ITAC_BLUE, Placebo = ITAC_ORANGE), name = NULL) +
  labs(x = "Same-section effect on joint implementation (percentage points / 100)", y = NULL) +
  theme_itac(base_size = 11) + theme(legend.position = "bottom")

save_fig(p5, p2_fig(5, "heterogeneity"), width = 6.4, height = 3.4)

port <- tbl("paper2_rq5_center_portfolio.csv")
crate <- df |> group_by(center = CENTER) |>
  summarise(impl = mean(implemented), n = n(), .groups = "drop")
p6d <- port |> inner_join(crate, by = "center") |>
  tidyr::pivot_longer(c(mean_report_length, bundle_coherence, ordering_entropy),
                      names_to = "measure", values_to = "value") |>
  mutate(measure = recode(measure,
                          mean_report_length = "Mean report length",
                          bundle_coherence = "Bundle coherence",
                          ordering_entropy = "Ordering entropy"))

p6 <- ggplot(p6d, aes(value, impl)) +
  geom_point(aes(size = n), colour = ITAC_BLUE, alpha = 0.75) +
  geom_smooth(method = "lm", se = FALSE, colour = ITAC_GRAY, linewidth = 0.4) +
  facet_wrap(~ measure, scales = "free_x") +
  scale_size_continuous(range = c(0.8, 3.2), guide = "none") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = NULL, y = "Center implementation rate") +
  theme_itac(base_size = 11)

save_fig(p6, p2_fig(6, "center_portfolio"), width = 7.2, height = 2.9)

sens <- tbl("paper2_rq_sensitivity.csv")
p7d <- sens |>
  transmute(variant = factor(variant, levels = rev(variant)),
            `Payback (within report)` = or_payback,
            `Peer effect (bundling)` = rq3_peer_or) |>
  tidyr::pivot_longer(-variant, names_to = "quantity", values_to = "or")

p7 <- ggplot(p7d, aes(or, variant)) +
  geom_vline(xintercept = 1, colour = ITAC_GRAY, linetype = "dashed", linewidth = 0.3) +
  geom_point(colour = ITAC_BLUE, size = 1.8) +
  geom_text(aes(label = sprintf("%.2f", or)), hjust = -0.35, size = 3.1) +
  facet_wrap(~ quantity, scales = "free_x") +
  scale_x_continuous(expand = expansion(mult = c(0.12, 0.22))) +
  labs(x = "Odds ratio", y = NULL) +
  theme_itac(base_size = 11)

save_fig(p7, p2_fig(7, "sensitivity"), width = 7.2, height = 3.0)

cat("\nfigures written:\n")
for (n in 1:7) {
  f <- list.files(file.path(paths$outputs, "figures"),
                  pattern = sprintf("^paper2_fig%d_.*\\.png$", n))
  cat("  ", f, "\n")
}

next_step("Script 10 checks every number the manuscript states against the ",
          "artifacts these scripts wrote.")
