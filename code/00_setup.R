rm(list=ls()[!(ls() %in% c("core"))])

setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()

CES_data_filepath      <- paste0(my_dir,'/input_data')
base_output_path       <- paste0(my_dir,'/output')

#### set parameters ####

# countries to include
slct_sample = c("DE", "ES", "FR", "IT")
freq = "Q" # possibilities Q, Y

# for threshold testing
minimum_share_in_reg = 0.2
pi_bars = seq(from = -15, to = 15, by = 0.1) # range of thresholds to test

# critical value for threshold CIs
crit_LR_95 = 7.35

# bootstrap size
B = 5

# set seed for reproducible bootstrap
set.seed(1)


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

if ("plm" %in% rownames(installed.packages()) == FALSE) {
  install.packages("plm")
}
library(plm)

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


#### Load helper functions ####
source(paste0(my_dir,'/code/hf_Weighted_Percentile.R') )
source(paste0(my_dir,'/code/hf_Interpolated_Percentile.R') )
source(paste0(my_dir,'/code/hf_Unify_Brackets.R') )

source(paste0(my_dir,'/code/hf_find_thresholds.R') )
source(paste0(my_dir,'/code/hf_bring_to_qoq.R') )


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
  ) %>%
  filter(
    a0020 %in% slct_sample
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
cpi_data <- read.csv(file.path(CES_data_filepath, "infl_flash_estimate.csv"))

if (freq == "Q") {
  cpi_data <- cpi_data %>%
    filter(unit == "RCH_M") %>%
    select(geo, TIME_PERIOD, OBS_VALUE) %>%
    rename(a0020 := "geo",
           a0030 := "TIME_PERIOD",
           m_change := "OBS_VALUE") %>%
    group_by(a0020) %>%
    arrange(a0030) %>%
    mutate(
      m_change = ifelse(a0030 == "2023-01" & a0020 == "DE", 1, m_change),
      cpi = 100 * cumprod(1 + m_change / 100),
      cpi = cpi / cpi[a0030 == "2020-01"] * 100,
      a0030 = row_number() - 12,
      infl_t = (cpi - dplyr::lag(cpi,3))/dplyr::lag(cpi,3) * 100, # qoq inflation
      infl_tm1 = ifelse(a0020 == dplyr::lag(a0020, 1L), dplyr::lag(infl_t, 1L), NA_real_)
      ) %>%
    ungroup() %>%
    filter(a0030 >= 1) %>%
    select(a0020, a0030, infl_t, infl_tm1) %>%
    arrange(a0020, a0030)
}
if (freq == "Y") {
  cpi_data <- cpi_data %>%
    filter(unit == "RCH_A") %>%
    select(geo, TIME_PERIOD, OBS_VALUE) %>%
    rename(a0020 := "geo",
           a0030 := "TIME_PERIOD",
           infl_t := "OBS_VALUE") %>%
    group_by(a0020) %>%
    arrange(a0030) %>%
    mutate(
      infl_t = ifelse(a0030 == "2023-01" & a0020 == "DE", 8.7, infl_t),
      infl_tm1 = ifelse(a0020 == dplyr::lag(a0020, 1L), dplyr::lag(infl_t, 1L), NA_real_),
      a0030 = row_number() - 12,
    ) %>%
    ungroup() %>%
    filter(a0030 >= 1) %>%
    arrange(a0020, a0030)
}

# combine to one df
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))
rm(rec_backg, df_udf)

# Winsorize quant variables
quan_variables <- c("exp_infl_1y_pf") # can add "infl_past_pf", "exp_macro_growth_1y", "macro_unemp_now", "exp_macro_unemp_1y", "exp_infl_3y_pf", "exp_infl_5y_pf"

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

rm(helper_df, winsorized_helper_df, quanvar, quan_variables)

if (freq == "Q") {
  df <- df %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100, # bring to qoq
  
      # infl_LRlt = ((1+exp_infl_3y_pf/100)^(1/4)-1) * 100, # bring to qoq
  
      lag_exp_infl = ifelse(a0030 - dplyr::lag(a0030, 3) == 3, dplyr::lag(exp_infl, 3L), NA_real_),
  
      FE_tm1 = infl_tm1 - lag_exp_infl,
  
      infl_tm1_X_lag_exp_infl = infl_tm1 * lag_exp_infl,
      
      infl_tm1_X_FE_tm1 = infl_tm1 * FE_tm1
      ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df$exp_infl,
    # df$infl_LRlt,
    df$lag_exp_infl
  )
  
  df <- df[non_NA,]
  
  df <- df %>%
    group_by(a0010) %>%
    filter(n() > 1) %>%
    mutate(
      exp_infl_dm = exp_infl - mean(exp_infl, na.rm=TRUE),
      lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm=TRUE),
      FE_tm1_dm = FE_tm1 - mean(FE_tm1, na.rm=TRUE),
      infl_tm1_X_lag_exp_infl_dm = infl_tm1_X_lag_exp_infl - mean(infl_tm1_X_lag_exp_infl, na.rm=TRUE),
      infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1 - mean(infl_tm1_X_FE_tm1, na.rm=TRUE)
    ) %>%
    ungroup()
  
  nr_of_waves <- length(unique(df$a0030))
  
  # scale wave in each country-wave s.t. sum = 1 (so each wave has the same weight)
  df <- df %>%
    group_by(a0030, a0020) %>%
    mutate(
      wgt = wgt / (sum(wgt) * nr_of_waves)
    ) %>%
    ungroup()
}

rm(non_NA, nr_of_waves)


if (freq == "Y") {
  df_using <- df %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl = exp_infl_1y_pf,
      
      # infl_LRlt = exp_infl_3y_pf,
      
      lag_exp_infl = ifelse(a0030 - dplyr::lag(a0030, 12) == 12, dplyr::lag(exp_infl, 12L), NA_real_),
      
      FE_tm1 = infl_tm1 - lag_exp_infl,
      
      infl_tm1_X_FE_tm1 = infl_tm1 * FE_tm1,
      
      infl_tm1_X_lag_exp_infl = infl_tm1 * lag_exp_infl
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_using$exp_infl,
    # df_using$infl_LRlt,
    df_using$lag_exp_infl
  )
  
  df_using <- df_using[non_NA,]
}


################################################################################

# source(paste0(my_dir,'/code/01_analysis_country.R') )


# negative attention by theoretical derivation not possible but maybe if infl is higher 
# than expected you expect more policies that reduce inflation or mean reversion (so lower)

# infl_tp2lt -> exp_infl
# infl_tm1ltm3 -> lag_exp_infl
# infl_tm1_X_infl_tm1ltm3 -> infl_tm1_X_lag_exp_infl

#### selection of minimum in threshold testing
# if unique min -> selected
# if two mins -> the first selected
# if any uneven number of mins -> median min selected
# if any even number of mins -> the min below the "true" median is selected

# #######
# cpi_data <- read.csv(file.path(CES_data_filepath, "infl_m_2017-2026.csv"))
# 
# cpi_data <- cpi_data %>%
#   select(geo, TIME_PERIOD, OBS_VALUE) %>%
#   rename(a0020 := "geo",
#          a0030 := "TIME_PERIOD",
#          cpi := "OBS_VALUE") %>%
#   group_by(a0020) %>%
#   arrange(a0030) %>%
#   mutate(
#     infl_3y = (cpi - lag(cpi,36))/lag(cpi,36) * 100,
#     infl_2y = (cpi - lag(cpi,24))/lag(cpi,24) * 100,
#     a0030 = row_number() - 36
#   ) %>%
#   ungroup() %>%
#   filter(a0030 >= 1) %>%
#   select(a0020, a0030, infl_2y, infl_3y) %>%
#   arrange(a0020, a0030)
# 
# country = "FR"
# cpi_data %>%
#   filter(a0020 == country) %>%
#   ggplot(aes(x = a0030, y = infl_3y)) +
#   geom_line() +
#   labs(
#     title = paste("Inflation ", country),
#     x = "survey wave (1 = Jan 2020)",
#     y = "(%)"
#   ) +
#   theme_minimal()

