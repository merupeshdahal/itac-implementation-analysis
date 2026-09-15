#' # 12. National industrial energy prices over the analysis window
#'
#' The point this figure serves is contextual rather than analytical. The paper argues
#' that upfront cost, not the value of the savings, is what deters
#' implementation. A reader is entitled to ask whether the energy prices that
#' determine those savings moved enough over FY2010-2022 to be driving the
#' result on their own. This figure answers that: it shows what industrial
#' buyers actually paid, so the reader can see the size of the movement rather
#' than take a claim about it on trust.
#'
#' The models already absorb any common annual price movement through the
#' fiscal-year fixed effects, so nothing in the estimation depends on this
#' figure. It is orientation for the reader.
#'
#' ## Data provenance
#'
#' Both series are transcribed into `raw_data/eia_energy_prices.csv` rather
#' than downloaded, because every EIA endpoint is blocked by this environment's
#' network proxy. That makes provenance a manual responsibility, so it is
#' recorded exactly:
#'
#' **Electricity.** U.S. Energy Information Administration, Electric Power
#' Annual, Table 2.4, "Average Price of Electricity to Ultimate Customers by
#' End-Use Sector". Industrial column, **Total Electric Industry** panel (not
#' the Full-Service, Competitive, Energy-Only or Delivery-Only sub-panels,
#' which cover only parts of the market). Units: cents per kilowatthour,
#' nominal.
#'
#' **Natural gas.** U.S. Energy Information Administration, Natural Gas Prices,
#' series **N3035US3**, "United States Natural Gas Industrial Price", annual.
#' Units: dollars per thousand cubic feet, nominal. Extracted from the EIA
#' workbook `NG_PRI_SUM_DCU_NUS_A.xls`.
#'
#' Both are nominal, deliberately. The figure describes what firms faced in the
#' year they faced it, which is the quantity relevant to an investment decision
#' taken that year. The analysis dataset itself is deflated to 2024 dollars;
#' these two series are not part of it.
#'
#' Output: `outputs/figures/fig11_energy_prices.{png,pdf}`,
#'         `outputs/tables/table10_energy_prices.csv`

source("R/paper1/00_config.R")
source("R/common/theme_itac.R")

banner("12_energy_price_figure")

prices <- read_csv("raw_data/eia_energy_prices.csv", show_col_types = FALSE)

#' ## Completeness gate
#'
#' The figure must cover the same window as the analysis. If either series has
#' gaps, the script says which years are missing and stops rather than quietly
#' drawing a shorter line than the paper claims.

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

#' ## The figure
#'
#' Two panels rather than two axes on one panel. A dual axis invites the reader
#' to infer a relationship between the two lines from where they happen to
#' cross, which is an artifact of the axis scaling and not a fact about energy
#' markets.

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
