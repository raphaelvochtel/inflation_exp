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
run_alt_infl <- TRUE    # robustness with core and food + energy inflation as the regressor (baseline specification only; X-13 of the EA series takes ~2 min)
run_assemble <- TRUE    # joint tables and plots (needs res_EA and res_US in the session)
save_results <- FALSE   # TRUE: also write res_EA / res_US as .rds files into out_dir
show_sigma_nu  <- TRUE  # extra table row: perceived innovation variance sigma_nu^2 = sigma_pi^2 (1 - c1 (c1 + c2)) (always estimated)
show_sigma_eps <- FALSE # extra table row: implied signal-noise variance sigma_eps^2 = sigma_pi^2 c1 / c2 (always estimated)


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
boot_seed    <-  42   # seed of the pigeonhole bootstrap (SEs of the sigma_pi^2 group means)
sigma_se     <- "pigeonhole"   # SEs of the group means of sigma_pi^2: "pigeonhole" (two-way bootstrap, respondents x wave cells) or "naive" (sd / sqrt(n))
B_sigma      <- 1000   # bootstrap draws for sigma_se = "pigeonhole"
income_window <- "forward"   # SCE income groups: window of entry months that starts with the respondent's own entry month ("forward") or ends with it ("trailing", used until 2026-10-28)
income_window_len <- 24       # length of that window in entry months (12 until 2026-10-28; 24 keeps the wave-1 stock from flipping the 50-60k bracket between the first two windows)

# Food + energy robustness: inflation = w_food * food + (1 - w_food) * energy (average of the seasonally adjusted qoq rates), with
# the weight of food per survey = its share in the food + energy block of the all-items index. Shares in % of the all-items index
# (latest published weights; the relative weight of food is stable over 2020-2025: EA 0.66-0.70, US 0.65-0.70). Overwrite w_food
# to use other weights (e.g. c(EA = 0.5, US = 0.5) for equal weights).
basket_shares <- list(
  EA = c(food = 19.326, energy = 9.398),   # Eurostat HICP item weights 2025 (prc_hicp_inw), per mille / 10: FOOD (food incl. alcohol and tobacco) 193.26, NRG 93.98
  US = c(food = 13.698, energy = 6.383)    # BLS CPI-U relative importance, December 2025: food, energy
)
w_food     <- vapply(basket_shares, function(b) b[["food"]] / sum(b), numeric(1))   # EA 0.673, US 0.682

set.seed(boot_seed)


#### US time windows (the two window columns of the US population tables; ADJUSTABLE) ####
# Each window = c(from, to) as calendar months "YYYY-MM" that contain EVERY observation the estimate uses: the dependent
# observation E_t (<= to) and its lags E_{t-3}, E_{t-6}, E_{t-9} (>= from), so the first dependent observation of a
# window with a start date lies 9 months after it (window_sample()); NA = open end. There is no EA window analysis (the
# EA second half is too short to identify the model once the lags are kept inside the window; dropped 2026-10-29).

tw_us <- list(
  w1 = c(NA,        "2019-12"),
  w2 = c("2020-01", NA)
)


#### Surveys ####

if (run_EA) source(file.path(my_dir, "code", "01_EA.R"))
if (run_US) source(file.path(my_dir, "code", "02_US.R"))
if (run_assemble) source(file.path(my_dir, "code", "03_assemble.R"))
