rm(list = ls())
setwd("/Users/raphaelvochtel/Documents/inflation_exp")
my_dir <- getwd()


#### Packages ####

packages <- c(
  "readxl",   # SCE and CPI xlsx files
  "dplyr",
  "lubridate",
  "fixest",   # feols — AH-IV estimation
  "seasonal"  # seas() — X-13ARIMA-SEATS
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}
rm(packages, pkg)


#### Paths ####

input_data_path  <- paste0(my_dir, "/input_data/FED SCE")
base_output_path <- paste0(my_dir, "/output/US")


#### Global parameters ####

lob <- -40   # annual lower bound for exp_infl_1y_pf (winsorization)
upb <-  60   # annual upper bound for exp_infl_1y_pf
swt <-  20   # swing threshold: max |Δ₃E| within individual

set.seed(42)
