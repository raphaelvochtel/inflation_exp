# Heterogeneous Determinants of Inflation (In-)Attention

Replication code and LaTeX source of a paper on revealed inflation attention across sociodemographic groups (Raphael Vochtel, University of Bonn).

## 1. Goal of the paper

1. **Do groups differ in revealed inflation attention?** Attention is the steady-state Kalman gain γ with which respondents update their inflation expectations. Groups: gender, age, income, education.
2. **What drives each group's attention?** Following the rational-inattention framework, γ is decomposed into perceived inflation persistence ρ_π, perceived shock variance σ_ν² and information costs λ̃. Two groups with the same γ can differ in *why* they are (in)attentive.

**Data.** ECB Consumer Expectations Survey (CES, euro area, 2020–2026) and NY Fed Survey of Consumer Expectations (SCE, US, 2013–2025). The two surveys serve as mutual replication.

**Identification.** Within-individual variation: Anderson–Hsiao IV on the first-differenced updating equation with a measurement-error-robust instrument. Prior uncertainty, σ_π², comes from the respondents' probability bins; σ_ν² follows from the steady-state relation alone, λ̃ is backed out residually from the optimality condition (it cannot test optimality). The two groups of each split are estimated jointly, with tests of equal group estimates.

## 2. Repository layout

```
inflation_exp/
├── README.md
├── inflation_exp.Rproj        # RStudio project (working directory = project root)
├── CLAUDE.md                  # project notes for Claude Code (rules, status, decisions)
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
│   ├── contents/              # 01_introduction ... 07_conclusion, 08_references, 09_appendix│   └── notes_for_later.md     # arguments, derivations and prepared replies for later (not part of the paper)
├── documentation/             # survey methodology guides and questionnaires (PDF)
└── claude_logs/               # day-by-day session logs with the rationale for decisions
```

## 3. Data

The raw data are not in the repository (`input_data/` is git-ignored). Download them into the folders below, keeping the file names.

| Source | Where to get it | Files expected by the code |
|---|---|---|
| **ECB CES microdata** (monthly and background module) | [ECB CES data and methodology](https://www.ecb.europa.eu/stats/ecb_surveys/consumer_exp_survey/html/data_methodological.en.html) | `input_data/ECB CES/ecb.CES_data_<year>_monthly.en.csv` for 2020–2026 and `ecb.CES_data_background.en.csv` |
| **Eurostat HICP** (monthly index, 11 euro area countries, CSV 2.0, four items: total = `TOTAL` (headline, main specification), core = overall index excluding energy, food, alcohol and tobacco (`TOT_X_NRG_FOOD`), food including alcohol and tobacco (`FOOD`), energy (`NRG`); the last three only for the inflation robustness) | [prc_hicp_minr](https://doi.org/10.2908/PRC_HICP_MINR) (DOI) or the [customised bookmark](https://ec.europa.eu/eurostat/databrowser/bookmark/90b59484-c8b6-40b0-b9a2-cd7c294e2ab2?lang=en&createdAt=2026-11-02T09:28:10Z) (`prc_hicp_minr__custom_23916193`) | `input_data/ECB CES/prc_hicp_minr_page_linear_2_0.csv` (rename the downloaded file) |
| **NY Fed SCE microdata** | [NY Fed SCE databank](https://www.newyorkfed.org/microeconomics/databank.html) | `input_data/FED SCE/`: `FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx`, `FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx`, `frbny-sce-public-microdata-20-24.xlsx`, `frbny-sce-public-microdata-latest.xlsx` |
| **US CPI-U** (seasonally adjusted, national): headline (main specification), core (all items less food and energy), food, energy (the last three only for the inflation robustness) | FRED: [CPIAUCSL](https://fred.stlouisfed.org/series/CPIAUCSL), [CPILFESL](https://fred.stlouisfed.org/series/CPILFESL), [CPIUFDSL](https://fred.stlouisfed.org/series/CPIUFDSL), [CPIENGSL](https://fred.stlouisfed.org/series/CPIENGSL) | `input_data/FED SCE/`: `cpi_data_US.csv`, `cpi_data_core_US.csv`, `cpi_data_food_US.csv`, `cpi_data_energy.csv` (first column: date, second column: index) |

Documentation of the surveys (methodology guides, questionnaires) is in `documentation/`. Survey wording used in the paper is in the appendix.

## 4. Replicating the results

### Requirements

- **R** and the raw data in `input_data/` (section 3).
- **R packages.** Packages that are not yet installed are installed automatically from CRAN on the first run of `code/00_master.R` (internet connection needed once), so nothing has to be installed by hand. They are:

  | Package | Use |
  |---|---|
  | `ggplot2` | plots |
  | `dplyr` | data manipulation |
  | `lubridate` | date arithmetic |
  | `fixest` | Anderson–Hsiao IV estimation (`feols`) |
  | `seasonal` | X-13ARIMA-SEATS seasonal adjustment of the HICP |
  | `readxl` | reading the SCE microdata (xlsx) |

- **LaTeX** (for the paper only): `latexmk`, biblatex (bibtex backend), `pdflscape`.

### Working with RStudio

1. Open `inflation_exp.Rproj` (File > Open Project). This makes the project folder the working directory, so no path has to be set.
2. Run the whole pipeline in the console:
   ```r
   source("code/00_master.R")      # runs 01_EA.R, 02_US.R and 03_assemble.R
   ```
   The first run also installs the missing packages listed above.

### Working with VS Code

1. Open the folder `inflation_exp` itself (File > Open Folder), not a parent or sub-folder, so that the project root is the workspace folder.
2. Start an R session in the integrated terminal (for example with `R`, or with the R extension's "Create R Terminal") and check that `getwd()` ends in `inflation_exp`.
3. Run the whole pipeline from the project root:
   ```r
   source("code/00_master.R")
   ```

Alternatives and fallbacks:
- **Plain shell**, from the project root: `Rscript code/00_master.R`. The output files are written as usual, but `res_EA` and `res_US` are lost when the session ends; set `save_results <- TRUE` in the master to keep them as `.rds` files.
- **R session not in the project root:** either `setwd("/full/path/to/inflation_exp")` first, or call `source("/full/path/to/inflation_exp/code/00_master.R")`. In the second case the master finds the project root from the script location. (With `Rscript` always start in the project root.)

### What a run does

- It takes about 8 minutes from a fresh session. The master first clears the session, except for the raw survey data `core` (CES) and `core_us` (SCE), which are cached so that repeated runs skip reading the large files.
- All output files are written into `output/` (section 7).
- Results stay in the R session as the objects `res_EA` and `res_US` (long data frames of estimates, group tests, descriptive statistics, robustness results). They are written to disk only with `save_results <- TRUE`.
- Switches and parameters of the pipeline are described in section 5. To compile the paper afterwards, see section 8.

## 5. Switches and parameters of `00_master.R`

**Switches** (top of the file)

| Switch | Default | Effect |
|---|---|---|
| `run_EA` | `TRUE` | Run `01_EA.R` (CES). |
| `run_US` | `TRUE` | Run `02_US.R` (SCE). |
| `run_assemble` | `TRUE` | Run `03_assemble.R` (joint tables and plots). Needs `res_EA` and `res_US` from the *same* run, so `run_EA` and `run_US` must both be `TRUE`. |
| `save_results` | `FALSE` | `TRUE`: also write `res_EA.rds` and `res_US.rds` into `output/`. |

These switches are meant for cases where one only wants to see the raw R estimation results of one survey, without the properly formatted tables and plots and without running both surveys (which takes more time). For example, `run_US <- FALSE` together with `run_assemble <- FALSE` runs the EA part only; the estimates are then available in `res_EA` in the session. For the full set of results leave all switches at their defaults.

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
| `basket_shares`, `w_food` | EA: food 19.3%, energy 9.4% (HICP item weights 2025); US: food 13.7%, energy 6.4% (CPI-U relative importance, December 2025); `w_food` = c(EA = 0.673, US = 0.682) | Inflation robustness: food + energy inflation = `w_food` × food + (1 − `w_food`) × energy, an average of the seasonally adjusted quarter-on-quarter rates, with one constant weight per survey equal to the food share of the food + energy block (`basket_shares`, % of the all-items index). The relative weight is stable over 2020–2025 (EA 0.66–0.70, US 0.65–0.70). Overwrite `w_food` to change it, e.g. `c(EA = 0.5, US = 0.5)` for equal weights. |
| `tw_us` | `list(w1 = c(NA, "2019-12"), w2 = c("2020-01", NA))` | Calendar windows of the two sub-period columns in the US population table. Each window must contain every observation an estimate uses, so the first dependent observation lies nine months after the window start. |

## 6. What the pipeline does

1. **`01_EA.R` / `02_US.R`**, in seven blocks each: (1) read data and build the panel, merge seasonally adjusted inflation; (2) estimation sample and binary groups; (3) respondent-level prior uncertainty σ_π² from the bin question; (4) diagnostic plots and descriptive statistics; (5) main estimation (instrument π_{i,t−7|t−9}, "iv9") and the contaminated instrument π_{i,t−4|t−6} ("iv6") on the same sample; (6) robustness checks; (7) collect everything in `res_EA` / `res_US`.
2. **`03_assemble.R`**: joint EA | US tables and plots for every specification, the US 2013–2019 group comparison, the country table, rounding propensities, descriptive statistics.

**Groups** (always binary): gender (male / female), age (< 50 / 50+), income (bottom two vs top two quintiles), education (no college / college).

**Robustness checks:** contaminated instrument (iv6); control for the change in log survey tenure; rounding-based stand-in for σ_π²; country estimates (EA: DE, IT, FR, ES, rest of the euro area); US estimate for the EA sample period (2020–2025); US sub-periods (two columns in the population table) and the US 2013–2019 group comparisons.

**Inflation robustness** (baseline specification only): the realized-inflation regressor is replaced by core inflation (EA: HICP excluding energy, food, alcohol and tobacco; US: CPI-U less food and energy) and by a food + energy composite (one constant weight `w_food` on food per survey, from the basket shares). The series are processed like the headline series (X-13 seasonal adjustment for the EA, already adjusted in the US; 3-month rates). Everything else is unchanged: the estimation sample is rebuilt with each series and the code stops unless it is identical to the main sample, the instrument is π_{i,t−7|t−9}, and σ̂_π² (bin-based) is the same, so only ĉ₁, ĉ₂ and the quantities derived from them (γ̂, ρ̂, σ̂_ν², λ̃̂) change. Because ĉ₁ (≈ 0.6) does not depend on the regressor and ĉ₂ is small, ρ̂ = ĉ₁ + ĉ₂, σ̂_ν² and λ̃̂ barely move; the series changes ĉ₂ and with it γ̂, whose level is therefore series-specific (the weight on *that* series) and not comparable across series. With core inflation ĉ₂ is statistically indistinguishable from zero, so γ̂ is not informative there (point estimates can be negative). The US population tables also show the two sub-periods of `tw_us` (population row only; the windows are cut from the same sample as for the main specification).

## 7. Outputs (all in `output/`)

| Files | Content |
|---|---|
| `tab_<kind>_population.tex` | Population estimates (EA, US full sample, US 2013–2019, US 2020–2025). |
| `tab_<kind>_gender_age.tex`, `tab_<kind>_quint_educ.tex` | Group estimates for the four splits, EA \| US, with p-values of group differences for γ̂, ρ̂, σ̂_π², σ̂_ν², λ̃̂. |
| `gamma_differences_<kind>.png` | Log decomposition of the group differences in γ into prior uncertainty σ_π², persistence ρ_π and information cost λ̃, EA above US. |
| `tab_unit.tex` | Country robustness: EA countries, with the US estimate for the EA sample period as last column. |
| `tab_us_groups_w1.tex` | US 2013–2019: the four group comparisons in one table. |
| `desc_stats.tex` | Descriptive statistics of μ_it and σ_it, EA and US blocks. |
| `rounding_propensities.tex` | Rounding propensities used for the rounding-based σ_π². |
| `EA_*.png`, `US_*.png` | Diagnostics: panel depth, observations per wave, attrition by group. |
| `res_EA.rds`, `res_US.rds` | Result objects, only with `save_results <- TRUE`. |

The table and plot specifications `<kind>` are `main` (iv9, main specification), `iv6` (contaminated instrument), `tenure` (log-tenure control), `rounding` (rounding-based σ²), `core` (core inflation as the regressor) and `foodenergy` (food + energy inflation as the regressor).
Used in the paper: the `main` tables (Results), the `iv6`, `rounding`, `tenure`, `core` and `foodenergy` tables (appendix robustness checks), `tab_unit`, `tab_us_groups_w1`, `desc_stats`, `rounding_propensities`, `gamma_differences_main` and the diagnostic plots. Produced but not used: `gamma_differences_{iv6,rounding,tenure,core,foodenergy}.png`.

## 8. Compiling the paper

The LaTeX files include tables and figures directly from `../output/`, so run the pipeline first. From `latex/`:

```sh
latexmk -pdf -interaction=nonstopmode main.tex
```

## 9. Extending the data (not needed for replication)

Replication uses the data vintage of section 3. To extend the sample to newer data (the estimates and tables then change):

- CES: when a new year of monthly data appears, add the file and extend the year loop `for (y in 2020:2026)` in `code/01_EA.R`.
- SCE: replace `frbny-sce-public-microdata-latest.xlsx` by the newest release; if the NY Fed publishes an additional split file, add its name to `sce_files` in `code/02_US.R`.
- Download the HICP and CPI series up to the last survey month; the sample period labels in the tables are generated from the data.
- The EA HICP file holds all four items in one table (column `coicop18`); to change an item, adapt the codes in `code/01_EA.R`. The US series are read one file per series.
