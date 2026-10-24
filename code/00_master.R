rm(list = ls()[!(ls() %in% c("core", "core_us"))])

setwd("/Users/raphaelvochtel/Documents/inflation_exp")
my_dir <- getwd()


#### Packages ####

packages <- c(
  "ggplot2",    # plots
  "dplyr",      # data manipulation (also re-exports tibble, sym)
  "lubridate",  # date arithmetic (ym, interval, months)
  "fixest",     # feols — AH-IV estimation
  "seasonal",   # seas() — X-13ARIMA-SEATS for CPI seasonal adjustment
  "kableExtra", # LaTeX table construction
  "numDeriv",   # jacobian() — delta method in Wald tests
  "showtext",   # LM Roman font for plots
  "patchwork"   # combining ggplot panels side by side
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


#### Helper functions ####

source("code/hf_Conduct_Analysis.R")
source("code/hf_Make_Tex_Table.R")


#### Paths ####

input_data_path  <- paste0(my_dir, "/input_data/ECB CES")
base_output_path <- paste0(my_dir, "/output/EA")


#### Global parameters ####

lob <- -40   # annual lower bound for exp_infl_1y_pf
upb <-  60   # annual upper bound for exp_infl_1y_pf
swt <-  20   # swing threshold: max |Δ₃E| within individual
n_min_bin <- 50   # min. point forecasts per bracket-wave cell; below: midpoint + w^2/12 fallback

set.seed(42)
