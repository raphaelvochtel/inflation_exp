rm(list = ls()[!(ls() %in% c("core", "core_us"))])

setwd("/Users/raphaelvochtel/Documents/inflation_exp")
my_dir <- getwd()

# Packages, fonts, helper functions and global parameters (lob, upb, swt, ...) are shared with EA
source("code/00_master.R")

library(readxl)   # SCE microdata (xlsx)


#### Paths (override the EA paths set in 00_master.R) ####

input_data_path  <- paste0(my_dir, "/input_data/FED SCE")
base_output_path <- paste0(my_dir, "/output/US")
dir.create(base_output_path, showWarnings = FALSE)
