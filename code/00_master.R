#### 00_master.R: set-up and run of the whole pipeline ####
# Usage: source("code/00_master.R")   (runs 01_EA.R, 02_US.R and 03_assemble.R; plan and conventions: code/PLAN.md)
# Results stay in the session as the objects `res_EA` and `res_US` (no saving unless save_results <- TRUE).

# Raw survey data are cached across runs; everything else is cleared.
rm(list = ls()[!(ls() %in% c("core", "core_us"))])

setwd("/Users/raphaelvochtel/Documents/inflation_exp")
my_dir <- getwd()


#### Switches ####

run_EA       <- TRUE
run_US       <- TRUE
run_assemble <- TRUE    # joint tables and plots (needs res_EA and res_US in the session)
save_results <- FALSE   # TRUE: also write res_EA / res_US as .rds files into out_dir


#### Packages ####

packages <- c(
  "ggplot2",    # plots
  "dplyr",      # data manipulation (also re-exports tibble, sym)
  "lubridate",  # date arithmetic (ym, interval, months)
  "fixest",     # feols: AH-IV estimation
  "seasonal",   # seas(): X-13ARIMA-SEATS for the HICP seasonal adjustment
  "readxl",     # SCE microdata (xlsx)
  "showtext"    # LM Roman font for plots
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}
rm(packages, pkg)

font_add(
  "LM Roman",
  regular    = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-regular.otf",
  bold       = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-bold.otf",
  italic     = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-italic.otf",
  bolditalic = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-bolditalic.otf"
)
showtext_auto()
showtext_opts(dpi = 300)


#### Helper functions (one function per file) ####

for (f in sort(list.files(file.path(my_dir, "code", "helper_functions"), pattern = "\\.R$", full.names = TRUE))) {
  source(f)
}
rm(f)


#### Paths ####

input_ea <- file.path(my_dir, "input_data", "ECB CES")
input_us <- file.path(my_dir, "input_data", "FED SCE")

# ALL outputs of the pipeline (diagnostic plots, descriptive stats, joint tables, plots) go directly into output/;
# files of the survey scripts carry the prefix "EA_" / "US_"
out_dir <- file.path(my_dir, "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


#### Global parameters ####

lob          <- -40   # annual lower bound for the 12m-ahead point forecast (winsorization)
upb          <-  60   # annual upper bound
swt          <-  20   # swing threshold: individuals with a |d_E_t| above it (qoq) are dropped entirely
n_min_bin    <-  50   # min. point forecasts per bracket-wave cell; below: midpoint + w^2/12 fallback
max_raw_ea   <-  24   # cap on raw observations (survey rows) per respondent, CES: only the first 24 are used anywhere
max_raw_us   <-  12   # same for the SCE (12-month rotation)
inc_seed     <-  42   # seed of the stochastic income-half assignment
sigma_se     <- "pigeonhole"   # SEs of the group means of sigma_pi^2: "pigeonhole" (two-way bootstrap, respondents x wave cells) or "naive" (sd / sqrt(n))
B_sigma      <- 1000   # bootstrap draws for sigma_se = "pigeonhole"

set.seed(inc_seed)


#### Time windows (robustness; ADJUSTABLE) ####
# Each window = c(from, to) as calendar months "YYYY-MM" of the dependent observation E_t (the wave of the current
# expectation); NA = open end. Add / remove / rename windows freely; the estimation loops over all entries.

tw_ea <- list(
  w1 = c(NA,        "2023-12"),
  w2 = c("2024-01", NA)
)

tw_us <- list(
  w1 = c(NA,        "2019-12"),
  w2 = c("2020-01", NA)
)


#### Surveys ####

if (run_EA) source(file.path(my_dir, "code", "01_EA.R"))
if (run_US) source(file.path(my_dir, "code", "02_US.R"))
if (run_assemble) source(file.path(my_dir, "code", "03_assemble.R"))
