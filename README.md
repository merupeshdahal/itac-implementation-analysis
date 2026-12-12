# ITAC implementation analysis

Code and data for two studies of the U.S. Industrial Training and Assessment
Center (ITAC) database:

- **Paper 1:** Statistical analysis of the implementation of energy assessment
  recommendations across U.S. Industrial Training and Assessment Centers
  (`R/paper1/`).
- **Paper 2:** How U.S. manufacturers choose which energy audit
  recommendations to implement (`R/paper2/`).

## Requirements

R 4.3 or later with:

```r
install.packages(c("lme4", "dplyr", "tidyr", "readr", "readxl", "ggplot2",
                   "patchwork", "systemfonts", "jsonlite", "writexl",
                   "forcats", "purrr", "stringr", "survival", "sandwich",
                   "lmtest"))
```

Tested with R 4.3.3 and lme4 1.1-35.1.

## Running

From the repository root, Paper 1 first, since Paper 2 uses its analysis
dataset:

```bash
for f in R/paper1/0[1-9]_*.R R/paper1/1[1-3]_*.R; do Rscript "$f"; done
Rscript R/paper1/10_validate.R

for f in R/paper2/0[1-7]_*.R; do Rscript "$f"; done
Rscript R/paper2/10_validate.R
```

`10_validate.R` in each folder checks the reported numbers against the saved
outputs. The model fits in `R/paper1/07_models.R` take 20 to 40 minutes and are
cached in `processed_data/r_cache/`.

## Contents

| Folder | Contents |
|---|---|
| `raw_data/` | ITAC database snapshot of 12 May 2026, ARC taxonomy, 2022 NAICS structure, EIA industrial energy prices |
| `R/paper1/`, `R/paper2/` | analysis scripts, numbered in run order |
| `R/common/` | shared figure settings |
| `outputs/tables/`, `outputs/models/` | result tables (CSV) and model summaries (JSON) |
| `outputs/appendix/` | correspondence between the Center codes used in the papers and Center names |
| `logs/` | sample construction, missingness, and outlier reports |

`processed_data/` is created by the scripts and is not stored here.

## Data

The ITAC database is published by the U.S. Department of Energy at
[itac.university](https://itac.university). The snapshot used in both papers
is included because the live database is updated over time. It is unmodified.

## License

Code is MIT licensed (see `LICENSE`). The ITAC database is a public work of
the U.S. Department of Energy.
