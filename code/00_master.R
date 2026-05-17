rm(list=ls()[!(ls() %in% c("core"))])

setwd("/Users/raphaelvochtel/Documents/inflation_exp")
my_dir                 <- getwd()


if ("ggplot2" %in% rownames(installed.packages()) == FALSE) {
  install.packages("ggplot2")
}
library(ggplot2)

if ("msm" %in% rownames(installed.packages()) == FALSE) {
  install.packages("msm")
}
library(msm)

if ("fixest" %in% rownames(installed.packages()) == FALSE) {
  install.packages("fixest")
}
library(fixest)

if ("readxl" %in% rownames(installed.packages()) == FALSE) {
  install.packages("readxl")
}
library(readxl)

if ("lmtest" %in% rownames(installed.packages()) == FALSE) {
  install.packages("lmtest")
}
library(lmtest)

if ("sandwich" %in% rownames(installed.packages()) == FALSE) {
  install.packages("sandwich")
}
library(sandwich)

if ("openxlsx" %in% rownames(installed.packages()) == FALSE) {
  install.packages("openxlsx")
}
library(openxlsx)

if ("modelsummary" %in% rownames(installed.packages()) == FALSE) {
  install.packages("modelsummary")
}
library(modelsummary)

if ("pandoc" %in% rownames(installed.packages()) == FALSE) {
  install.packages("pandoc")
}
library(pandoc)

if ("tidyverse" %in% rownames(installed.packages()) == FALSE) {
  install.packages("tidyverse")
}
library(tidyverse)

if ("seasonal" %in% rownames(installed.packages()) == FALSE) {
  install.packages("seasonal")
}
library(seasonal)

if ("kableExtra" %in% rownames(installed.packages()) == FALSE) {
  install.packages("kableExtra")
}
library(kableExtra)

if ("numDeriv" %in% rownames(installed.packages()) == FALSE) {
  install.packages("numDeriv")
}
library(numDeriv)

if ("showtext" %in% rownames(installed.packages()) == FALSE) {
  install.packages("showtext", repos = "https://cloud.r-project.org")
}
library(showtext)
font_add(
  "LM Roman",
  regular    = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-regular.otf",
  bold       = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-bold.otf",
  italic     = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-italic.otf",
  bolditalic = "/usr/local/texlive/2026basic/texmf-dist/fonts/opentype/public/lm/lmroman10-bolditalic.otf"
)
showtext_auto()
showtext_opts(dpi = 300)


#### Load helper functions ####
source("code/hf_Conduct_Analysis.R")
source("code/hf_Make_Tex_Table.R")


#### paths #####
input_data_path  <- paste0(my_dir, "/input_data/ECB CES")
base_output_path <- paste0(my_dir, "/output")


#### Winsorizing thresholds ####

winsor_lower <- -40   # lower bound for annual exp_infl_1y_pf
winsor_upper <-  60   # upper bound for annual exp_infl_1y_pf

swing_threshold <- 20 # max swing between waves within individual

min_obs_fe <- 15      # min complete observations per individual

set.seed(42)
