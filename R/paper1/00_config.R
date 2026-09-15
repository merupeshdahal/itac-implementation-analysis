# 00_config.R -- shared configuration and helpers for the Paper 1 R pipeline
#
# Sourced by every other script in R/paper1/. Design decisions are fixed in
# docs/PAPER_1_MASTER_PLAN.md.
#
# This is the canonical pipeline. The Python implementation that produced the
# pre-2026-08 artifacts is archived under archive/python/paper1/ and is no
# longer run; see docs/PYTHON_TO_R_RECONCILIATION.md for the number-by-number
# comparison between the two.
#
# Sample definition can be overridden by environment variables so that
# 09_robustness.R can rebuild alternative samples without editing this file:
#   ITAC_WINDOW_MIN / ITAC_WINDOW_MAX  assessment FY window (inclusive)
#   ITAC_CENTER_MIN                    center inclusion threshold
#   ITAC_PENDING_AS_N                  "1" counts status P as not implemented
#   ITAC_OUT_SUFFIX                    suffix appended to output filenames

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readr)
  library(tibble)
})

options(stringsAsFactors = FALSE)

# == paths ===============================================================
paths <- list(
  db        = "raw_data/ITAC_Database_20260512.xlsx",
  arc       = "raw_data/ARC_List_V19_1_converted.xlsx",
  naics     = "raw_data/2022_NAICS_Structure_Summary_Table.xlsx",
  processed = "processed_data",
  cache     = "processed_data/r_cache",
  outputs   = "outputs",
  logs      = "logs"
)

for (d in c(paths$processed, paths$cache, paths$logs,
            file.path(paths$outputs, "tables"),
            file.path(paths$outputs, "figures"),
            file.path(paths$outputs, "models"),
            file.path(paths$outputs, "appendix"))) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# == sample definition ===================================================
env_int <- function(name, default) {
  v <- Sys.getenv(name, unset = NA_character_)
  if (is.na(v) || v == "") default else as.integer(v)
}

WINDOW_MIN       <- env_int("ITAC_WINDOW_MIN", 2010L)
WINDOW_MAX       <- env_int("ITAC_WINDOW_MAX", 2022L)
CENTER_MIN_KNOWN <- env_int("ITAC_CENTER_MIN", 100L)
PENDING_AS_N     <- identical(Sys.getenv("ITAC_PENDING_AS_N"), "1")
OUT_SUFFIX       <- Sys.getenv("ITAC_OUT_SUFFIX")

# Suffixed path helper: main build writes analysis_recommendation_level.csv,
# a variant build writes analysis_recommendation_level_min50.csv, etc.
sfx <- function(stem, ext) paste0(stem, OUT_SUFFIX, ".", ext)

# == CPI-U ===============================================================
# Source: U.S. Bureau of Labor Statistics, Consumer Price Index for All Urban
# Consumers (CPI-U), U.S. city average, all items, not seasonally adjusted.
#   Series ID : CUUR0000SA0
#   Statistic : annual average (the 13th value BLS publishes per year, not a
#               December-to-December change or a monthly figure)
#   Index base: 1982-84 = 100
#   Retrieved : https://data.bls.gov/timeseries/CUUR0000SA0 (BLS series report),
#               2026-05, covering 2010 through 2024
#
# Why these values are hard-coded rather than fetched. The series is final and
# never revised, so a pinned table is reproducible where a live API call is
# not, and the analysis must give identical dollars on any machine and in any
# year it is rerun. Anyone can check the fifteen numbers against the BLS series
# report in about a minute.
#
# Why CPI-U rather than a producer or capital-goods deflator. The quantities
# being deflated are recommended project costs and annual savings recorded by
# the center at assessment time. A general consumer price index is the
# conventional choice for expressing them in comparable dollars across years,
# and it is what the ITAC literature uses. The choice is not load-bearing: all
# dollar variables enter the models in logs, and year fixed effects absorb any
# common annual price movement, so a different deflator would shift the
# intercept and leave the coefficients essentially unchanged.
#
# Real base year is 2024. Years outside the table are left nominal (factor
# 1.0); that only bites in the full-history robustness build, where pre-2010
# dollars stay nominal and the log scale plus year effects absorb it.
CPI <- c(`2010` = 218.056, `2011` = 224.939, `2012` = 229.594, `2013` = 232.957,
         `2014` = 236.736, `2015` = 237.017, `2016` = 240.007, `2017` = 245.120,
         `2018` = 251.107, `2019` = 255.657, `2020` = 258.811, `2021` = 270.970,
         `2022` = 292.655, `2023` = 304.702, `2024` = 313.689)
CPI_BASE <- unname(CPI["2024"])

cpi_factor <- function(year) {
  key <- as.character(year)
  out <- CPI_BASE / unname(CPI[key])
  ifelse(is.na(out), 1.0, out)
}

# == census regions ======================================================
CENSUS_REGION <- c(
  CT = "Northeast", ME = "Northeast", MA = "Northeast", NH = "Northeast",
  RI = "Northeast", VT = "Northeast", NJ = "Northeast", NY = "Northeast",
  PA = "Northeast",
  IL = "Midwest", IN = "Midwest", MI = "Midwest", OH = "Midwest",
  WI = "Midwest", IA = "Midwest", KS = "Midwest", MN = "Midwest",
  MO = "Midwest", NE = "Midwest", ND = "Midwest", SD = "Midwest",
  DE = "South", FL = "South", GA = "South", MD = "South", NC = "South",
  SC = "South", VA = "South", DC = "South", WV = "South", AL = "South",
  KY = "South", MS = "South", TN = "South", AR = "South", LA = "South",
  OK = "South", TX = "South",
  AZ = "West", CO = "West", ID = "West", MT = "West", NV = "West",
  NM = "West", UT = "West", WY = "West", AK = "West", CA = "West",
  HI = "West", OR = "West", WA = "West"
)

region_of <- function(state) {
  key <- str_trim(as.character(state))
  out <- unname(CENSUS_REGION[key])
  ifelse(is.na(out), "Other/Unknown", out)
}

# == helpers =============================================================

# Numeric coercion matching the archived Python `to_num`: strip thousands
# separators, treat the usual null spellings as missing, never warn.
to_num <- function(x) {
  s <- str_trim(gsub(",", "", as.character(x)))
  s[s == "" | toupper(s) %in% c("NA", "N/A", "NULL", ".")] <- NA_character_
  suppressWarnings(as.numeric(s))
}

# First two NAICS digits with the standard 31-33 / 44-45 / 48-49 merges.
sector_group <- function(naics) {
  s <- str_trim(as.character(naics))
  two <- substr(s, 1, 2)
  out <- case_when(
    two %in% c("31", "32", "33") ~ "31-33",
    two %in% c("44", "45")       ~ "44-45",
    two %in% c("48", "49")       ~ "48-49",
    TRUE                          ~ two
  )
  out[is.na(s) | nchar(s) < 2] <- NA_character_
  out
}

# 99th percentile by the inverse-ECDF rule sorted[ceiling(p * n)], which is what
# the archived Python used. R's default quantile type 7 interpolates and would
# give a slightly different threshold, changing the outlier flag on a handful of
# rows, so the rule is pinned here rather than left to quantile()'s default.
pct_threshold <- function(x, p = 0.99) {
  s <- sort(x[!is.na(x)])
  if (!length(s)) return(NA_real_)
  s[min(length(s), max(1L, ceiling(p * length(s))))]
}

zscore <- function(x) {
  sdv <- sd(x, na.rm = TRUE)
  if (is.na(sdv) || sdv == 0) rep(0, length(x)) else (x - mean(x, na.rm = TRUE)) / sdv
}

# Median-impute in place and return both the filled vector and the flag.
impute_median <- function(x) {
  med <- median(x, na.rm = TRUE)
  if (is.na(med)) med <- 0
  list(value = ifelse(is.na(x), med, x), flag = as.integer(is.na(x)), median = med)
}

# Latent residual variance of the standard logistic distribution, used for the
# ICC and the median odds ratio.
LOGIT_RESID_VAR <- pi^2 / 3

mor_from_var <- function(v) exp(sqrt(2 * v) * qnorm(0.75))

banner <- function(...) {
  msg <- paste0(...)
  cat("\n", strrep("-", nchar(msg)), "\n", msg, "\n",
      strrep("-", nchar(msg)), "\n", sep = "")
}

# == analysis narration ==================================================
# Scripts 05 through 10 read as an analysis, not just as code: each step states
# what it found, in words, with the live numbers substituted in. These two
# helpers print those statements so the finding travels with the run rather
# than living only in a document that can drift from it.
#
# Use narrate() for what the numbers say and interpret() for what it means.
# Both wrap to 78 characters so the console and the rendered narrative in
# outputs/analysis_narrative/ read the same way.

.wrap_block <- function(label, lines) {
  # Concatenated without separators so callers control their own spacing and
  # can splice sprintf() fragments mid-sentence without stray gaps.
  txt <- paste0(unlist(lines), collapse = "")
  cat("\n", label, " ", strrep("-", max(0, 72 - nchar(label))), "\n", sep = "")
  cat(strwrap(txt, width = 76, prefix = "  "), sep = "\n")
  cat("\n")
}

narrate   <- function(...) .wrap_block("FINDING", list(...))
interpret <- function(...) .wrap_block("READING", list(...))
next_step <- function(...) .wrap_block("NEXT",    list(...))
