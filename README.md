# Implementation of energy assessment recommendations across U.S. Industrial Training and Assessment Centers

Analysis code and data for the paper of that name, submitted to *Energy Policy*.

The paper asks whether it matters which of the 37 university-based Centers
performs an industrial energy assessment. It decomposes 43,479 recommendations
from 5,748 assessments, fiscal years 2010 to 2022, into recommendation-,
facility- and Center-level components using multilevel logistic regression.

Everything in the paper is produced here. One command rebuilds the analysis
dataset from the raw database, refits every model, regenerates every table and
figure, and then checks each of the 77 numerical claims in the manuscript
against the artifact that produced it.

## Running it

Requires R 4.3 or later.

```r
install.packages(c("lme4", "dplyr", "tidyr", "readr", "readxl", "ggplot2",
                   "patchwork", "systemfonts", "jsonlite", "writexl",
                   "forcats", "purrr", "stringr"))
```

Then, from the repository root:

```bash
for f in R/paper1/0[1-9]_*.R R/paper1/1[1-4]_*.R; do Rscript "$f"; done
Rscript R/paper1/10_validate.R
```

`10_validate.R` is the one to run if you only run one. It reports 77 of 77
checks passing, or names what disagrees and exits non-zero.

The model ladder in `07_models.R` is the slow step, roughly 20 to 40 minutes
depending on the machine; the three-level specification with an assessment
random intercept is most of that. Fits are cached in `processed_data/r_cache/`,
so a second run is fast. Everything else takes a few minutes.

The scripts are plain R and also readable as a report: the prose is written in
`#'` blocks, so `knitr::spin()` renders any of them to a narrative document
without changing how they run.

## Layout

| | |
|---|---|
| `R/paper1/` | the pipeline, numbered in run order |
| `R/common/theme_itac.R` | figure styling |
| `raw_data/` | inputs, unmodified |
| `processed_data/` | built by the pipeline; not in version control |
| `outputs/tables/` | every table in the paper, as CSV |
| `outputs/models/` | fitted model summaries, as JSON |
| `outputs/figures/` | figures, PNG at 300 dpi and PDF |
| `outputs/figure_data/` | the numbers behind each figure, one sheet per figure |
| `outputs/appendix/` | the named Center mapping |
| `docs/` | methods note and the Python-to-R reconciliation |
| `reference/python/` | the retired first implementation, kept for comparison |

### What each script does

| | |
|---|---|
| `00_config.R` | paths, the CPI-U deflator and its source, shared helpers |
| `01`–`04` | import, clean the assessment and recommendation tables, merge |
| `05_variable_engineering.R` | builds `analysis_recommendation_level.csv` |
| `06_descriptive_statistics.R` | sample description, funnel plot |
| `07_models.R` | the model ladder, M0 through M5 plus variants |
| `08_figures_tables.R` | main tables and figures |
| `09_robustness.R` | seven sample variants, the LPM check, the ARC-group refit |
| `10_validate.R` | checks every number in the manuscript |
| `11_party_analysis.R` | federal administration check |
| `12_energy_price_figure.R` | energy price context figure |
| `13_arc_profile.R` | measure technology and payback analysis |
| `14_export_figure_data.R` | writes the per-figure data workbook |

### Figure names

Filenames are pipeline artifacts and stable; the numbers in the paper follow
order of first mention, so the two do not match. Figures 1 and 2 in the paper
are reprinted from previously published work by other authors and are not
redistributed here.

| Paper | File in `outputs/figures/` |
|---|---|
| Figure 3 | `figB_program_history` |
| Figure 4 | `fig11_energy_prices` |
| Figure 5 | `fig3_funnel_plot` |
| Figure 6 | `fig12_arc_group_implementation` |
| Figure 7 | `fig13_payback_gradient` |
| Figure 8 | `fig5_variance_decomposition` |
| Figure 9 | `fig6_marginal_effects` |
| Figure 10 | `fig7_dollar_capture` |
| Figure 11 | `fig4_center_caterpillar` |
| Figure 12 | `fig8_robustness` |

`outputs/figure_data/figure_data.xlsx` carries the plotted series for each of
these, one sheet per figure, in plotting order and with columns named as the
axes are labelled.

## Data

`raw_data/ITAC_Database_20260512.xlsx` is the public Industrial Training and
Assessment Center database as downloaded on 12 May 2026, from
[itac.university](https://itac.university). It is included because the live
database is updated, and without the exact snapshot the numbers in the paper
cannot be reproduced. Nothing in it has been modified. No confidential or
client-identifying data is used anywhere in this work; the database is
published by the U.S. Department of Energy and the analysis adds nothing to it.

Also included: the ARC measure taxonomy (`ARC_List_V19_1_converted.xlsx`), the
2022 NAICS structure, and industrial energy prices from the U.S. Energy
Information Administration.

### Named Centers

The paper reports Centers anonymised as C01 to C37, and
`outputs/appendix/center_effect_named_mapping.csv` gives the corresponding
names, as the paper states it does.

The anonymisation is presentational rather than protective: the Center
identifier is a field in the public database, so anyone running this code
obtains the same mapping. It is provided so that the figures can be checked
against the data.

It should not be read as a league table. The paper's own limitations section
is explicit that implementation status is self-reported through client
follow-up, that Centers may differ in follow-up diligence as well as in
delivery, and that the two cannot be separated in these data. The intervals in
Figure 11 are wide enough that fine distinctions in the middle of the
distribution are not meaningful. The useful reading is which Centers are worth
learning from, not which are worth criticising.

## Method

`docs/PAPER_1_METHODS_AND_VALIDATION.md` covers the sample construction,
variable definitions, model specification and the validation approach.

`docs/PYTHON_TO_R_RECONCILIATION.md` compares this implementation against the
earlier Python one in `reference/python/`. The two agree to the second decimal
on every fixed effect and to within 0.2 percent on the median odds ratio. They
differ in estimator: the Python version used a variational Bayes approximation,
and mean-field variational methods understate variance components, which is the
quantity this paper is about. The R implementation uses maximum likelihood with
the Laplace approximation, via `lme4`.

## Reproducibility

Every number stated in the manuscript has a corresponding check in
`10_validate.R`, which recomputes it from the committed artifacts and compares.
A failure is treated as a defect in the pipeline or in the manuscript, never as
a threshold to adjust.

Built and verified with:

```
R 4.3.3
lme4 1.1-35.1    dplyr 1.1.4      tidyr 1.3.1       readr 2.1.5
ggplot2 3.4.4    patchwork 1.2.0  systemfonts 1.0.5 readxl 1.4.3
jsonlite 1.8.8   writexl 1.5.0    forcats 1.0.0     stringr 1.5.1
```

## Licence

Code is MIT licensed; see `LICENSE`. The ITAC database is a public work of the
U.S. Department of Energy. Figures and documentation in this repository may be
reused with attribution.

## Citation

Dahal, R., Jnawali, S., Subnom, R., Li, H., Gopalakrishnan, B. Statistical
analysis of the implementation of energy assessment recommendations across U.S.
Industrial Training and Assessment Centers. Under review.
