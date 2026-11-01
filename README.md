# Heterogenous Determinants of Inflation (In-)Attention

Replication code and LaTeX source of a paper on revealed inflation attention across sociodemographic groups (Raphael Vochtel, University of Bonn).

## 1. Goal of the paper

1. **Do groups differ in revealed inflation attention?** Attention is the steady-state Kalman gain γ with which respondents update their inflation expectations. Groups: gender, age, income, education.
2. **What drives each group's attention?** Following the rational-inattention framework of Pfäuti (2023, Lemma 1), γ is decomposed into perceived inflation persistence ρ_π, prior uncertainty σ_π², perceived shock variance σ_ν² and information costs λ̃. Two groups with the same γ can differ in *why* they are (in)attentive.

**Data.** ECB Consumer Expectations Survey (CES, euro area, 2020–2026) and NY Fed Survey of Consumer Expectations (SCE, US, 2013–2025). The two surveys serve as mutual replication.

**Identification.** Within-individual variation: Anderson–Hsiao IV on the first-differenced updating equation with a measurement-error-robust instrument. σ_π² comes from the respondents' probability bins; σ_ν² and λ̃ follow from the steady-state and optimality relations. The two groups of each split are estimated jointly, with tests of equal group estimates.

## 2. Repository layout

```
inflation_exp/
├── README.md
├── CLAUDE.md                  # project notes for Claude Code (rules, status, decisions)
├── to_do.md                   # open tasks
├── code/
│   ├── 00_master.R            # entry point: switches, packages, paths, global parameters
│   ├── 01_EA.R                # ECB CES (euro area): data -> sample -> sigma_pi^2 -> estimation -> res_EA
│   ├── 02_US.R                # NY Fed SCE (US): same flow -> res_US
│   ├── 03_assemble.R          # joint EA | US tables and plots
│   └── helper_functions/      # one function per file (sourced by the master)
├── input_data/                # NOT in git, see section 3
│   ├── ECB CES/
│   └── FED SCE/
├── output/                    # all tables (.tex) and plots (.png) written by the pipeline
├── latex/
│   ├── main.tex               # root file (abstract, JEL, \input of the contents files)
│   ├── settings.tex           # preamble
│   ├── literature.bib
│   ├── contents/              # 01_introduction ... 07_conclusion, 08_references, 09_appendix
│   └── notes_for_later/       # technical notes (derivations, pipeline notes, literature)
├── documentation/             # survey methodology guides and questionnaires (PDF)
└── claude_logs/               # day-by-day session logs with the rationale for decisions
```

## 3. Data

The raw data are not in the repository (`input_data/` is git-ignored). Download them into the folders below, keeping the file names.

| Source | Where to get it | Files expected by the code |
|---|---|---|
| **ECB CES microdata** (monthly and background module) | [ECB CES data and methodology](https://www.ecb.europa.eu/stats/ecb_surveys/consumer_exp_survey/html/data_methodological.en.html) | `input_data/ECB CES/ecb.CES_data_<year>_monthly.en.csv` for 2020–2026 and `ecb.CES_data_background.en.csv` |
| **Eurostat HICP** (total index, monthly, all euro area countries, CSV 2.0) | [prc_hicp_minr](https://doi.org/10.2908/PRC_HICP_MINR) (DOI) or the [customised bookmark](https://ec.europa.eu/eurostat/databrowser/bookmark/b49f357e-dd11-4208-8e37-3533b38f236d?lang=en&createdAt=2026-10-23T08:41:13Z) | `input_data/ECB CES/prc_hicp_minr_page_linear_2_0.csv` |
| **NY Fed SCE microdata** | [NY Fed SCE databank](https://www.newyorkfed.org/microeconomics/databank.html) | `input_data/FED SCE/`: `FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx`, `FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx`, `frbny-sce-public-microdata-20-24.xlsx`, `frbny-sce-public-microdata-latest.xlsx` |
| **US CPI-U** (seasonally adjusted, national) | [FRED, CPIAUCSL](https://fred.stlouisfed.org/series/CPIAUCSL) | `input_data/FED SCE/cpi_data_US.csv` (first column: date, second column: index) |

**Refreshing the data.**
- CES: when a new year of monthly data appears, add the file and extend the year loop `for (y in 2020:2026)` in `code/01_EA.R`.
- SCE: replace `frbny-sce-public-microdata-latest.xlsx` by the newest release; if the NY Fed publishes an additional split file, add its name to `sce_files` in `code/02_US.R`.
- Download the HICP and CPI series up to the last survey month; the sample period labels in the tables are generated from the data.
- The regional CPI files (`cpi_data_{Midwest,Northeast,South,West}.csv`) in `input_data/FED SCE/` are not used by the current pipeline.

Documentation of the surveys (methodology guides, questionnaires) is in `documentation/`. Survey wording used in the paper is in the appendix.

## 4. Requirements and set-up

- **R** with the packages `ggplot2`, `dplyr`, `lubridate`, `fixest`, `seasonal` (X-13ARIMA-SEATS for the HICP seasonal adjustment), `readxl`, `showtext`. Missing packages are installed by `00_master.R` on the first run.
- **Two machine-specific lines in `code/00_master.R`** must be adapted:
  - `setwd("/Users/raphaelvochtel/Documents/inflation_exp")`: path to the project folder.
  - `font_add("LM Roman", ...)`: path to the Latin Modern Roman font files of the local TeX Live installation (plots use the font of the paper).
- **LaTeX** (for the paper only): `latexmk`, biblatex (bibtex backend), `pdflscape`.

## 5. Running the code

```r
source("code/00_master.R")      # runs 01_EA.R, 02_US.R and 03_assemble.R; ~6 minutes
```

- All output files are written into `output/`.
- Results stay in the R session as the objects `res_EA` and `res_US` (long data frames of estimates, group tests, descriptive statistics, robustness results). They are written to disk only with `save_results <- TRUE`.
- The master first clears the session, except for the raw survey data `core` (CES) and `core_us` (SCE), which are cached so that repeated runs skip reading the large files.

## 6. Switches and parameters of `00_master.R`

**Switches** (top of the file)

| Switch | Default | Effect |
|---|---|---|
| `run_EA` | `TRUE` | Run `01_EA.R` (CES). |
| `run_US` | `TRUE` | Run `02_US.R` (SCE). |
| `run_assemble` | `TRUE` | Run `03_assemble.R` (joint tables and plots). Needs `res_EA` and `res_US` from the *same* run, so `run_EA` and `run_US` must both be `TRUE`. |
| `save_results` | `FALSE` | `TRUE`: also write `res_EA.rds` and `res_US.rds` into `output/`. |
| `show_sigma_nu` | `TRUE` | Add the row for the perceived shock variance σ̂_ν² to the table (always estimated). |
| `show_sigma_eps` | `FALSE` | Add the row for the implied signal-noise variance σ̂_ε² to the table (always estimated). |

To rerun one survey only, set `run_assemble <- FALSE` and switch the other survey off. The estimates are then available in `res_EA` or `res_US` in the session.

**Global parameters**

| Parameter | Default | Meaning |
|---|---|---|
| `lob`, `upb` | −40, 60 | Bounds of the annual 12-month-ahead point forecast; forecasts outside are excluded. |
| `swt` | 20 | Swing threshold: respondents with any quarter-on-quarter forecast change above it are dropped entirely. |
| `n_min_bin` | 50 | Minimum number of point forecasts per bracket-wave cell for the bin moments; below it the code falls back to the bracket midpoint and w²/12. |
| `max_raw_ea`, `max_raw_us` | 24, 12 | Cap on raw observations per respondent (CES maximum tenure, SCE rotation horizon). |
| `sigma_se` | `"pigeonhole"` | SEs of the σ̂_π² group means: `"pigeonhole"` (two-way bootstrap over respondents and country-wave cells / waves) or `"naive"` (sd / √n). |
| `B_sigma`, `boot_seed` | 1000, 42 | Bootstrap draws and seed. |
| `income_window`, `income_window_len` | `"forward"`, 24 | SCE income groups: the income distribution is taken over a window of entry months that starts (`"forward"`) or ends (`"trailing"`) with the respondent's entry month, of the given length in months. |
| `tw_us` | `list(w1 = c(NA, "2019-12"), w2 = c("2020-01", NA))` | Calendar windows of the two sub-period columns in the US population table. Each window must contain every observation an estimate uses, so the first dependent observation lies nine months after the window start. |

## 7. What the pipeline does

1. **`01_EA.R` / `02_US.R`**, in seven blocks each: (1) read data and build the panel, merge seasonally adjusted inflation; (2) estimation sample and binary groups; (3) respondent-level prior uncertainty σ_π² from the bin question; (4) diagnostic plots and descriptive statistics; (5) main estimation (instrument π_{i,t−7|t−9}, "iv9") and the contaminated instrument π_{i,t−4|t−6} ("iv6") on the same sample; (6) robustness checks; (7) collect everything in `res_EA` / `res_US`.
2. **`03_assemble.R`**: joint EA | US tables and plots for every specification, the US 2013–2019 group comparison, the country table, rounding propensities, descriptive statistics.

**Groups** (always binary): gender (male / female), age (< 50 / 50+), income (bottom two vs top two quintiles), education (no college / college).

**Robustness checks:** contaminated instrument (iv6); control for the change in log survey tenure; rounding-based stand-in for σ_π²; SEs clustered by individual only; country estimates (EA: DE, IT, FR, ES, rest of the euro area); US estimate for the EA sample period (2020–2025); US sub-periods.

## 8. Outputs (all in `output/`)

| Files | Content |
|---|---|
| `tab_<kind>_population.tex` | Population estimates (EA, US full sample, US 2013–2019, US 2020–2025). |
| `tab_<kind>_gender_age.tex`, `tab_<kind>_quint_educ.tex` | Group estimates for the four splits, EA \| US, with p-values of group differences for γ̂, ρ̂, σ̂_π², σ̂_ν², λ̃̂. |
| `gamma_differences_<kind>.png` | Log decomposition of the group differences in γ, EA above US. |
| `tab_unit.tex` | Country robustness: EA countries, with the US estimate for the EA sample period as last column. |
| `tab_us_groups_w1.tex` | US 2013–2019: the four group comparisons in one table. |
| `desc_stats.tex` | Descriptive statistics of μ_it and σ_it, EA and US blocks. |
| `rounding_propensities.tex` | Rounding propensities used for the rounding-based σ_π². |
| `EA_*.png`, `US_*.png` | Diagnostics: panel depth, observations per wave, attrition by group. |
| `res_EA.rds`, `res_US.rds` | Result objects, only with `save_results <- TRUE`. |

The table and plot specifications `<kind>` are `main` (iv9, main specification), `iv6` (contaminated instrument), `tenure` (log-tenure control), `rounding` (rounding-based σ²) and `indiv` (SEs clustered by individual only).

Used in the paper: `main`, `iv6`, `rounding` and `tenure` tables, `tab_unit`, `tab_us_groups_w1`, `desc_stats`, `rounding_propensities`, `gamma_differences_main` and the diagnostic plots. Produced but not used: `tab_indiv_*`, `gamma_differences_{iv6,rounding,tenure}.png`.

## 9. Compiling the paper

The LaTeX files include tables and figures directly from `../output/`, so run the pipeline first. From `latex/`:

```sh
latexmk -pdf -interaction=nonstopmode main.tex
```
