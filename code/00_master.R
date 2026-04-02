rm(list=ls())

setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()


if ("ggplot2" %in% rownames(installed.packages()) == FALSE) {
  install.packages("ggplot2")
}
library(ggplot2)

if ("msm" %in% rownames(installed.packages()) == FALSE) {
  install.packages("msm")
}
library(msm)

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


#### Load helper functions ####
source(paste0(my_dir,'/code/hf_Weighted_Percentile.R') )
source(paste0(my_dir,'/code/hf_Interpolated_Percentile.R') )

source(paste0(my_dir,'/code/hf_Bring_to_QoQ.R') )
source(paste0(my_dir,'/code/hf_Conduct_Analysis.R'))
source(paste0(my_dir,'/code/hf_Make_Tex_Table.R'))


#### Winsorizing thresholds ####

winsor_lower <- -30   # annual %, lower bound for exp_infl_1y_pf
winsor_upper <-  50   # annual %, upper bound for exp_infl_1y_pf

swing_threshold <- 20 # annual %, max allowed consecutive-month change in exp_infl_1y_pf per individual

min_obs_fe <- 6       # min observations per individual required for FE demeaning