rm(list=ls()[!(ls() %in% c("core"))])

setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()

CES_data_filepath      <- paste0(my_dir,'/input_data')
base_output_path       <- paste0(my_dir,'/output')

#### set parameters ####

# countries to include
countries = c("DE", "ES", "FR", "IT")


# for threshold testing
minimum_share_in_reg = 0.2
pi_bars = seq(from = -15, to = 15, by = 0.1) # range of thresholds to test

# critical value for threshold CIs
crit_LR_95 = 7.35

# bootstrap size
B = NA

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


#### Load helper functions ####
source(paste0(my_dir,'/code/hf_Weighted_Percentile.R') )
source(paste0(my_dir,'/code/hf_Interpolated_Percentile.R') )

source(paste0(my_dir,'/code/hf_find_thresholds.R') )
source(paste0(my_dir,'/code/hf_bring_to_qoq.R') )
source(paste0(my_dir,'/code/hf_make_tex_table.R') )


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
    a0020 %in% countries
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


cpi_data <- read.csv(file.path(CES_data_filepath, "cpi_data.csv"))

cpi_data <- cpi_data %>%
  rename(a0020 := "geo",
         cpi := "OBS_VALUE") %>%
  group_by(a0020) %>%
  mutate(date = ym(TIME_PERIOD)) %>%
  arrange(date) %>%
  group_modify(~{
    
    df = .x
    
    ts_obj = ts(
      df$cpi,
      frequency = 12,
      start = c(year(min(df$date)), month(min(df$date)))
    )
    
    df$cpi_sa = as.numeric(final(seas(ts_obj)))
    
    df
  }) %>%
  mutate(
    a0030 = interval(lubridate::ym("2020-01"), date) %/% months(1) + 1,
    # infl_t = (cpi - dplyr::lag(cpi,3))/dplyr::lag(cpi,3) * 100, # qoq inflation non seasonal adjusted
    infl_t = (cpi_sa - dplyr::lag(cpi_sa,3))/dplyr::lag(cpi_sa,3) * 100, # qoq inflation
    infl_tm1 = ifelse(a0020 == dplyr::lag(a0020, 1L), dplyr::lag(infl_t, 1L), NA_real_),
    infl_tm2 = ifelse(a0020 == dplyr::lag(a0020, 2L), dplyr::lag(infl_t, 2L), NA_real_),
    infl_tm3 = ifelse(a0020 == dplyr::lag(a0020, 3L), dplyr::lag(infl_t, 3L), NA_real_),
    sd_infl_tm1 = sqrt(apply(cbind(infl_tm1, infl_tm2, infl_tm3), 1, var))
  ) %>%
  ungroup() %>%
  filter(a0030 >= 7) %>%
  select(a0020, a0030, infl_t, infl_tm1, sd_infl_tm1) %>%
  arrange(a0020, a0030)

cpi_EA4 <- cpi_data %>%
  group_by(a0030) %>%
  summarise(
    infl_t = mean(infl_t, na.rm = TRUE),
    infl_tm1 = mean(infl_tm1, na.rm = TRUE),
  ) %>%
  arrange(a0030)

# combine to one df
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))

rm(rec_backg, df_udf, weights)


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


# variables are always quarter based BUT regime defining infl_tm1 can either be QOQ or YOY
df <- df %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  mutate(
    exp_infl = bring_to_qoq(exp_infl_1y_pf),

    lag_exp_infl = ifelse(a0030 - dplyr::lag(a0030, 3) == 3, dplyr::lag(exp_infl, 3L), NA_real_),

    FE_tm1 = infl_tm1 - lag_exp_infl,

    infl_tm1_X_lag_exp_infl = infl_tm1 * lag_exp_infl,
    
    infl_tm1_X_FE_tm1 = infl_tm1 * FE_tm1,
    
    sd_infl_tm1_X_FE_tm1 = sd_infl_tm1 * FE_tm1,
    ) %>%
  ungroup()

non_NA <- complete.cases(
  df$exp_infl,
  df$lag_exp_infl
)

df <- df[non_NA,]

df <- df %>%
  group_by(a0010) %>%
  filter(n() >= 3) %>%
  mutate(
    exp_infl_dm = exp_infl - mean(exp_infl, na.rm=TRUE),
    lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm=TRUE),
    FE_tm1_dm = FE_tm1 - mean(FE_tm1, na.rm=TRUE),
    infl_tm1_X_lag_exp_infl_dm = infl_tm1_X_lag_exp_infl - mean(infl_tm1_X_lag_exp_infl, na.rm=TRUE),
    infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1 - mean(infl_tm1_X_FE_tm1, na.rm=TRUE),
    sd_infl_tm1_X_FE_tm1_dm = sd_infl_tm1_X_FE_tm1 - mean(sd_infl_tm1_X_FE_tm1, na.rm=TRUE)
  ) %>%
  ungroup()

nr_of_waves <- length(unique(df$a0030))


################################################################################

# source(paste0(my_dir,'/code/01_country.R') )
# source(paste0(my_dir,'/code/02_gender.R') )
# source(paste0(my_dir,'/code/03_age.R') )
# source(paste0(my_dir,'/code/04_quint.R') )
# source(paste0(my_dir,'/code/05_educ.R') )
