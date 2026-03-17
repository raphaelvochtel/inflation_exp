rm(list=ls()[!(ls() %in% c("core"))])

setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()

CES_data_filepath      <- paste0(my_dir,'/input_data')
base_output_path       <- paste0(my_dir,'/output')

#### set parameters ####

# for threshold testing
minimum_share_in_reg = 0.15
pi_bars = seq(from = -15, to = 15, by = 0.1) # range of thresholds to test

# critical value for threshold CIs
crit_LR_95 = 7.35

# bootstrap size
B = 500

# set seed for reproducible bootstrap
set.seed(42)


if ("tidyverse" %in% rownames(installed.packages()) == FALSE) {
  install.packages("tidyverse")
}
library(tidyverse)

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


#### Load helper functions ####
source(paste0(my_dir,'/code/hf_Weighted_Percentile.R') )
source(paste0(my_dir,'/code/hf_Interpolated_Percentile.R') )
source(paste0(my_dir,'/code/hf_Unify_Brackets.R') )

source(paste0(my_dir,'/code/hf_find_thresholds.R') )
source(paste0(my_dir,'/code/hf_find_thresholds_ind_anchor.R') )


#### Load Data ####
# monthly module
if (exists("core") == FALSE) {
  years <- 2020:2025
  
  core_list <- list()
  for (y in years) {
    file_path <- file.path(CES_data_filepath, paste0("ecb.CES_data_", y, "_monthly.en.csv"))
    
    core_list[[as.character(y)]] <- read.csv(file_path)
  }
  core <- do.call(rbind, core_list)
  rm(core_list, years, y)
}

df_udf <- core %>%
  mutate(
    round_to_5_score = rowSums(across(c(c4020, c4030, c4031, c1020, c1120), ~ .x %% 5 == 0)), # from wave 1 onward
    
    age_var = factor(a1010_age_prec),
    emp_stat = factor(emp_status)
  ) %>%
  rename(
    quint_var = b7040_quintile,
    exp_macro_growth_1y = c4020,
    macro_unemp_now = c4030,
    exp_macro_unemp_1y = c4031,
    infl_past_pf = c1020,
    exp_infl_1y_pf = c1120, # from wave 1 onward
    exp_infl_3y_pf = c1220, # from wave 1 onward
    exp_infl_5y_pf = e2020  # from wave 32 onward
  ) %>%
  select(
    a0010, a0020, a0030, wgt, age_var, emp_stat, quint_var, round_to_5_score,
    exp_infl_1y_pf, exp_infl_3y_pf, exp_infl_5y_pf, infl_past_pf, 
    exp_macro_growth_1y, macro_unemp_now, exp_macro_unemp_1y
  )


# background module
rec_backg <- read.csv(file.path(CES_data_filepath, "ecb.CES_data_background.en.csv"))

rec_backg <- rec_backg %>%
  mutate(
    quiz_score = rowSums(
      cbind(
        b5020 == 1,
        b5030 == 3,
        b5040 == 2,
        b5050 == 2
      ),
      na.rm = TRUE
    )
  ) %>%
  mutate (
    gender_var = factor(a1020_prec),
    educ_var = factor(b2100_prec)
  ) %>%
  select(a0010, quiz_score, gender_var, educ_var)


# cpi data
cpi_data <- read.csv(file.path(CES_data_filepath, "prc_hicp_minr__custom_20496399_linear_2_0.csv"))
cpi_data <- cpi_data %>%
  filter(Maßeinheit == "Index, 2025=100") %>%
  select(geo, TIME_PERIOD, OBS_VALUE) %>%
  rename(a0020 := "geo",
         a0030 := "TIME_PERIOD",
         cpi   := "OBS_VALUE") %>%
  group_by(a0020) %>%
  arrange(a0030) %>%
  mutate(
    a0030 = row_number(),
    infl_qoq = (cpi - lag(cpi,3))/lag(cpi,3) * 100,
    lag_infl_qoq = ifelse(a0020 == lag(a0020, 1), lag(infl_qoq, 1L), NA_real_)
  ) %>%
  ungroup()

# create EA4 cpi 
# (not really relevant for analysis but just to compute mean attention for each regime when we allow for within-reg-change)
weights = data.frame(
  a0020 = c("DE","ES","FR","IT"),
  w   = c(0.32, 0.18, 0.28, 0.22)
)
cpi_data_EA4 <- cpi_data %>%
  filter(a0020 %in% c("DE","ES","FR","IT")) %>%
  left_join(weights, by = c("a0020")) %>%
  group_by(a0030) %>%
  summarise(
    cpi = sum(cpi * w, na.rm = TRUE) / sum(w),
    infl_qoq = sum(infl_qoq * w, na.rm = TRUE) / sum(w),
    lag_infl_qoq = sum(lag_infl_qoq * w, na.rm = TRUE) / sum(w),
  ) %>%
  arrange(a0030)


# combine to one df
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))
rm(rec_backg, df_udf)

# Winsorize quant variables
quan_variables <- c("exp_infl_1y_pf", "exp_infl_3y_pf", "exp_infl_5y_pf") # if used later add "infl_past_pf", "exp_macro_growth_1y", "macro_unemp_now", "exp_macro_unemp_1y"

for (quanvar in quan_variables) {
  helper_df <- df %>%
    select(a0010, a0020, a0030, wgt, all_of(quanvar)) %>%
    rename(answer = all_of(quanvar)) %>%
    filter(answer != -999)
  
  winsorized_helper_df <- helper_df %>%
    group_by(a0030, a0020) %>%
    group_modify(function(group_data, group_keys) {
      cuts <- weighted_percentile(group_data$answer, group_data$wgt, c(0.02, 0.98))
      lower_bound <- cuts[1]
      upper_bound <- cuts[2]
      
      group_data <- group_data %>%
        mutate(
          answer = ifelse( (answer < lower_bound | answer > upper_bound), NA_real_, answer) # set observations that are oustide the 0.02, 0.98 to NA
        )
      return(group_data)
    }) %>%
    ungroup() %>%
    select(a0010, a0030, answer)
  
  df <- df %>%
    left_join(winsorized_helper_df, by = c("a0030", "a0010")) %>%
    select(-all_of(quanvar)) %>%
    rename(!!quanvar := answer)
}

rm(helper_df, winsorized_helper_df, quanvar, quan_variables, weights)

full_samp_countries = c("BE", "DE", "ES", "FR", "IT", "NL") # from wave 1 (2020) onward
full_and_plenty_samp = c("DE", "ES", "FR", "IT")
short_samp_countries = c("AT", "EL", "FI", "IE", "PT") # from wave 24 (2022) onward
all_countries = unique(df$a0020)

slct_sample = full_and_plenty_samp

df <- df %>%
  filter(
    a0020 %in% slct_sample
  )

################################################################################

# source(paste0(my_dir,'/code/01_analysis_country') )



#### selection of minimum in threshold testing
# if unique min -> selected
# if two mins -> the first selected
# if any uneven number of mins -> median min selected
# if any even number of mins -> the min below the "true" median is selected