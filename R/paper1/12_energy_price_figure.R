# 12_energy_price_figure.R -- industrial energy prices over the analysis window

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

banner("12_energy_price_figure")

prices <- read_csv("raw_data/eia_energy_prices.csv", show_col_types = FALSE)

missing_elec <- prices$year[is.na(prices$electricity_cents_per_kwh)]
missing_gas  <- prices$year[is.na(prices$natgas_dollars_per_mcf)]

if (length(missing_elec) || length(missing_gas)) {
  cat("\nINCOMPLETE SERIES\n")
  if (length(missing_elec))
    cat("  electricity missing for:", paste(missing_elec, collapse = ", "), "\n")
  if (length(missing_gas))
    cat("  natural gas missing for:", paste(missing_gas, collapse = ", "), "\n")
  cat("\n  Fill the gaps in raw_data/eia_energy_prices.csv from the sources named\n")
  cat("  in this script's header, then rerun. Nothing downstream uses partial\n")
  cat("  series, so the figure is not written.\n\n")
  quit(status = 1)
}

long <- prices |>
  pivot_longer(-year, names_to = "series", values_to = "price") |>
  mutate(panel = if_else(series == "electricity_cents_per_kwh",
                         "Electricity (cents per kWh)",
                         "Natural gas (dollars per thousand cubic feet)"))

p <- ggplot(long, aes(year, price)) +
  geom_line(colour = ITAC_BLUE, linewidth = 0.8) +
  geom_point(colour = ITAC_BLUE, size = 1.4, stroke = 0.2) +
  facet_wrap(~ panel, scales = "free_y", nrow = 1) +
  scale_x_continuous(breaks = seq(min(prices$year), max(prices$year), by = 2)) +
  scale_y_continuous(expand = expansion(mult = c(0.10, 0.12))) +
  labs(x = "Year", y = NULL) +
  theme_itac() +
  theme(strip.text = element_text(size = 8.5, colour = ITAC_DARK))

save_fig(p, "fig11_energy_prices", width = 7.0, height = 3.2)
write_csv(prices, file.path(paths$outputs, "tables", "table10_energy_prices.csv"))

e <- prices$electricity_cents_per_kwh
g <- prices$natgas_dollars_per_mcf
yr <- prices$year

narrate(sprintf("Industrial electricity ran from %.2f to %.2f cents per kWh over ",
                min(e), max(e)),
        sprintf("FY%d-%d, a range of %.0f percent around the low, ending at %.2f. ",
                min(yr), max(yr), 100 * (max(e) / min(e) - 1), e[which.max(yr)]),
        sprintf("Industrial natural gas ran from $%.2f to $%.2f per thousand cubic ",
                min(g), max(g)),
        sprintf("feet, a far wider range of %.0f percent, ending at $%.2f.",
                100 * (max(g) / min(g) - 1), g[which.max(yr)]))

interpret("The two series behave differently, and the difference is the reason ",
          "the figure earns its place. Electricity was close to flat in nominal ",
          "terms for most of the window before rising at the end. Natural gas ",
          "moved several times more, falling through the shale expansion and ",
          "then rising sharply in 2021 and 2022. A recommendation's projected ",
          "savings therefore depended noticeably on the year it was written, ",
          "which is exactly why fiscal-year fixed effects belong in the models ",
          "and why the dollar figures in this paper are deflated.")

next_step("Nothing downstream consumes this. The figure is contextual, cited ",
          "once in the introduction, and the estimation is unaffected because ",
          "year effects already absorb common annual price movement.")
