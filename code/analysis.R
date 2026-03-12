rm(list=ls()[!(ls() %in% c("core"))])
setwd('/Users/raphaelvochtel/Documents/inflation_exp')
my_dir                 <- getwd()

CES_data_filepath      <- paste0(my_dir,'/input_data')
output_path            <- paste0(my_dir,'/output')


if ("tidyverse" %in% rownames(installed.packages()) == FALSE) {
  install.packages("tidyverse")
}
library(tidyverse)

if ("ggplot2" %in% rownames(installed.packages()) == FALSE) {
  install.packages("ggplot2")
}
library(ggplot2)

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


#### Load Data ####
source(paste0(my_dir,'/code/Weighted_Percentile.R') )
source(paste0(my_dir,'/code/Interpolated_Percentile.R') )
source(paste0(my_dir,'/code/Unify_Brackets.R') )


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
    # standardize the subjective distribution to 100% and do re-coding s.t. higher coding for higher expected inflation
    wsk_masse   = ifelse(a0030 <= 30, rowSums(across(starts_with("c1150_"))), rowSums(across(starts_with("c1152_")))),
    
    c1152_n_1 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_10/wsk_masse * 100, c1152_10),
    c1152_n_2 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_9/wsk_masse * 100, c1152_9),
    c1152_n_3 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_8/wsk_masse * 100, c1152_8),
    c1152_n_4 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_7/wsk_masse * 100, c1152_7),
    c1152_n_5 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_6/wsk_masse * 100, c1152_6),
    c1152_n_6 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_5/wsk_masse * 100, c1152_5),
    c1152_n_7 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_4/wsk_masse * 100, c1152_4),
    c1152_n_8 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_3/wsk_masse * 100, c1152_3),
    c1152_n_9 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_2/wsk_masse * 100, c1152_2),
    c1152_n_10 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1152_1/wsk_masse * 100, c1152_1),
    
    c1150_n_1 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_8/wsk_masse * 100, c1150_8),
    c1150_n_2 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_7/wsk_masse * 100, c1150_7),
    c1150_n_3 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_6/wsk_masse * 100, c1150_6),
    c1150_n_4 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_5/wsk_masse * 100, c1150_5),
    c1150_n_5 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_4/wsk_masse * 100, c1150_4),
    c1150_n_6 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_3/wsk_masse * 100, c1150_3),
    c1150_n_7 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_2/wsk_masse * 100, c1150_2),
    c1150_n_8 = ifelse(wsk_masse > 0 & wsk_masse != 100, c1150_1/wsk_masse * 100, c1150_1),
    
    wsk_masse   = ifelse(a0030 <= 30, rowSums(across(starts_with("c1150_n_"))), rowSums(across(starts_with("c1152_n_")))),
  ) %>%
  filter(
    wsk_masse == 100
  ) %>%
  mutate(
    # compute subjective mean and variance
    exp_infl_subj_mean_1  = (c1150_1 * (-8) + c1150_2 * (-6) + c1150_3 * (-3) + c1150_4 * (-1) +
                               c1150_5 * (1) + c1150_6 * (3) + c1150_7 * (6) + c1150_8  * (8))/100,
    exp_infl_subj_mean_2  = (c1152_1 * (-12) + c1152_2 * (-10) + c1152_3 * (-6) + c1152_4 * (-3) + c1152_5 * (-1) +
                               c1152_6 * (1) + c1152_7 * (3) + c1152_8 * (6) + c1152_9 * (10) + c1152_10 * (12))/100,
    
    exp_infl_sq_subj_mean_1 = (c1150_1 * (-8)^2 + c1150_2 * (-6)^2 + c1150_3 * (-3)^2 + c1150_4 * (-1)^2 +
                                 c1150_5 * (1)^2 + c1150_6 * (3)^2 + c1150_7 * (6)^2 + c1150_8 * (8)^2)/100,
    exp_infl_sq_subj_mean_2 = (c1152_1 * (-12)^2 + c1152_2 * (-10)^2 + c1152_3 * (-6)^2 + c1152_4 * (-3)^2 + c1152_5 * (-1)^2 +
                                 c1152_6 * (1)^2 + c1152_7 * (3)^2 + c1152_8 * (6)^2 + c1152_9 * (10)^2 + c1152_10 * (12)^2)/100,
    
    exp_infl_1y_mean = ifelse(a0030 <= 30, exp_infl_subj_mean_1, exp_infl_subj_mean_2),
    exp_infl_sq_subj_mean = ifelse(a0030 <= 30, exp_infl_sq_subj_mean_1, exp_infl_sq_subj_mean_2), # from wave 1 onward
    
    exp_infl_1y_var      = exp_infl_sq_subj_mean - exp_infl_1y_mean^2, # from wave 1 onward
    
    round_to_5_score = rowSums(across(c(c4020, c4030, c4031, c1020, c1120), ~ .x %% 5 == 0)), # from wave 1 onward

    age_g = factor(a1010_age_prec),
    emp_stat = factor(emp_status)
  ) %>%
  rename(
    hh_inc_quint = b7040_quintile,
    exp_macro_growth_1y = c4020,
    macro_unemp_now = c4030,
    exp_macro_unemp_1y = c4031,
    infl_past_pf = c1020,
    exp_infl_1y_pf = c1120, # from wave 1 onward
    exp_infl_3y_pf = c1220, # from wave 1 onward
    exp_infl_5y_pf = e2020  # from wave 32 onward
  ) %>%
  select(
    a0010, a0020, a0030, wgt, age_g, emp_stat, hh_inc_quint, exp_infl_1y_mean, exp_infl_1y_var, round_to_5_score,
    exp_infl_1y_pf, exp_infl_3y_pf, exp_infl_5y_pf, infl_past_pf, 
    exp_macro_growth_1y, macro_unemp_now, exp_macro_unemp_1y
  )


# background module
rec_backg              <- read.csv(file.path(CES_data_filepath, "ecb.CES_data_background.en.csv"))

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
    Nchildren = factor(b1010_nrchildren_prec),
    partner = factor(b1040_partner),
    educ = factor(b2100_prec),
    plan_hor = b4020,
    plan_hor = ifelse(plan_hor == -888, NA_real_, plan_hor)
  ) %>%
  select(a0010, quiz_score, Nchildren, partner, educ, plan_hor)


# cpi data
cpi_data               <- read.csv(file.path(CES_data_filepath, "prc_hicp_minr__custom_20496399_linear_2_0.csv"))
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


# combine to one df
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))
rm(rec_backg, df_udf)

# Winsorize quant variables
quan_variables <- c("exp_infl_1y_pf", "exp_infl_3y_pf", "exp_infl_5y_pf", "infl_past_pf", 
                    "exp_macro_growth_1y", "macro_unemp_now", "exp_macro_unemp_1y")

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

#### start analysis ###
countries = unique(df$a0020)

### test for attention thresholds ####

# put in if condition that checks whether the result csv already lies in output folder

best_thresh = rep(0, length(countries))
best_thresh = setNames(best_thresh, countries)

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_mean = exp_infl_1y_mean/4,
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_mean = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_mean, 3L), NA_real_),
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_mean = infl_qoq - lag_exp_infl_1q_mean,
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  # plot qoq-inflation
  p1 <- cpi_data %>%
    filter(a0020 == country) %>%
    ggplot(aes(x = a0030, y = infl_qoq)) +
    geom_line() +
    labs(
      title = paste("Quarter-on-Quarter Inflation ", country),
      x = "survey wave (1 = Jan 2020)",
      y = "Inflation qoq (%)"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(output_path, paste0("qoq_infl_", country, ".png")),,
    plot = p1,
    width = 8,
    height = 5,
    dpi = 300
  )
  

  # threshold testing
  threshs = seq(from = 0, to = 15, by = 0.01)
  
  SSRs = rep(0, length(threshs))
  
  for (i in 1:length(threshs)) {
    thresh = threshs[i]
    
    df_country_extension <- df_country %>% 
      mutate( 
        ath = ifelse(lag_infl_qoq > thresh/4, 1, 0), 
        bth = ifelse(lag_infl_qoq <= thresh/4, 1, 0), 
        
        ath_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * ath, 
        bth_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * bth, 
        
        ath_FE_past_q_pf = FE_past_q_pf * ath, 
        bth_FE_past_q_pf = FE_past_q_pf * bth
      )
    
    m <- lm(exp_infl_1q_pf ~ 0 + 
              bth + bth_lag_exp_infl_1q_pf + bth_FE_past_q_pf + 
              ath + ath_lag_exp_infl_1q_pf + ath_FE_past_q_pf, 
            data = df_country_extension, weights = wgt)
    SSR = sum(resid(m)^2)
    
    SSRs[i] = SSR
  }

  best_thresh[country] = threshs[which.min(SSRs)]
  
  p2 <- ggplot(data.frame(threshs, SSRs), aes(x=threshs, y=SSRs)) +
    geom_line() +
    geom_vline(xintercept=best_thresh[country], color="red") +
    labs(
      title = paste("SSRs for different thresholds ", country),
      x = "attention threshold",
      y = "SSR"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(output_path, paste0("SSRs_", country, ".png")),,
    plot = p2,
    width = 8,
    height = 5,
    dpi = 300
  )
  
}

best_thresh
path = file.path(output_path, paste0("best_attention_threshold.csv"))
write.csv(best_thresh, file = path, row.names = TRUE )

best_thresh_test = as.vector(read.csv(path)[1:2,11:2]) # format als vector

best_thresh_backup = c(3.80, 4.59, 5.16, 4.33, 0.97, 7.99, 9.28, 9.58, 6.59, 6.78, 8.65)
best_thresh_backup = setNames(best_thresh_backup, countries)

### test for attention differences across the threshold ####

params = matrix(0, 6, length(countries))
colnames(params) = countries

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_mean = exp_infl_1y_mean/4,
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_mean = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_mean, 3L), NA_real_),
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_mean = infl_qoq - lag_exp_infl_1q_mean,
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  # test given the "optimal threshold"
  thresh = 
    
  df_country_extension <- df_country %>% 
    mutate( 
      ath = ifelse(lag_infl_qoq > thresh/4, 1, 0), 
      bth = ifelse(lag_infl_qoq <= thresh/4, 1, 0), 
      
      ath_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * ath, 
      bth_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * bth, 
      
      ath_FE_past_q_pf = FE_past_q_pf * ath, 
      bth_FE_past_q_pf = FE_past_q_pf * bth
    )
    
  m <- lm(exp_infl_1q_pf ~ 0 + 
            bth + bth_lag_exp_infl_1q_pf + bth_FE_past_q_pf + 
            ath + ath_lag_exp_infl_1q_pf + ath_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  
}


# df_country_extension <- df_country %>% 
#   mutate( 
#     ath = ifelse(lag_infl_qoq > thresh/4, 1, 0), 
#     bth = ifelse(lag_infl_qoq <= thresh/4, 1, 0), 
#     
#     ath_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * ath, 
#     bth_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * bth, 
#     
#     ath_FE_past_q_pf = FE_past_q_pf * ath, 
#     bth_FE_past_q_pf = FE_past_q_pf * bth
#   )
# 
# m <- lm(exp_infl_1q_pf ~ 0 + 
#           bth + bth_lag_exp_infl_1q_pf + bth_FE_past_q_pf + 
#           ath + ath_lag_exp_infl_1q_pf + ath_FE_past_q_pf, 
#         data = df_country_extension, weights = wgt)
# SSR = sum(resid(m)^2)
# 
# summary(m2)
# 
# beta = coefficients(m2)
# 
# rho_L = beta["bth_lag_exp_infl_1q_pf"]
# rho_H = beta["ath_lag_exp_infl_1q_pf"]
# 
# pi_L = (beta["bth"]/(1-rho_L))*4
# pi_H = (beta["ath"]/(1-rho_H))*4
# 
# gamma_L = beta["bth_FE_past_q_pf"]/coefficients(m2)["bth_lag_exp_infl_1q_pf"]
# gamma_H = beta["ath_FE_past_q_pf"]/coefficients(m2)["ath_lag_exp_infl_1q_pf"]
# 
# unname(c(rho_L, rho_H, pi_L, pi_H, gamma_L, gamma_H))
