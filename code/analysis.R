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

#######################
#### start analysis ###
#######################
full_samp_countries = c("BE", "DE", "ES", "FR", "IT", "NL") # from wave 1 (2020) onward
short_samp_countries = c("AT", "EL", "FI", "IE", "PT") # from wave 24 (2022) onward
all_countries = unique(df$a0020)

countries = full_samp_countries

crit_LR = 7.35

#### test for singular attention thresholds ####
gammas = seq(from = 0, to = 10, by = 0.05) # range of thresholds to test

gamma_hats = matrix(0, length(countries), 5)
rownames(gamma_hats) = countries
colnames(gamma_hats) = c("CI_lower", "gamma_hat", "CI_upper", "BIC", "AIC")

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
  

  # actual threshold testing
  SSRs = rep(0, length(gammas))
  
  for (i in 1:length(gammas)) {
    gamma_0 = gammas[i]
    
    df_country_extension <- df_country %>% 
      mutate( 
        reg2 = ifelse(lag_infl_qoq > gamma_0/4, 1, 0), 
        reg1 = ifelse(lag_infl_qoq <= gamma_0/4, 1, 0), 
        
        reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
        reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
        
        reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
        reg1_FE_past_q_pf = FE_past_q_pf * reg1
      )
    
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
            data = df_country_extension, weights = wgt)
    SSR = sum(resid(m)^2)
    
    SSRs[i] = SSR
  }
  
  SSR_min = min(SSRs)
  gamma_hat = gammas[which.min(SSRs)]
  
  gamma_hats[country, "gamma_hat"] = gamma_hat
  
  # compute LR 95% CI
  df_country_extension <- df_country %>% 
    mutate( 
      reg2 = ifelse(lag_infl_qoq > gamma_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= gamma_hat/4, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  gamma_hats[country, "BIC"] = BIC(m)
  gamma_hats[country, "AIC"] = AIC(m)
  
  sigma_hat_sq = SSR_min/nobs(m)
  
  LR = (SSRs - SSR_min)/sigma_hat_sq
  
  CI = gammas[LR <= crit_LR]
  
  gamma_hats[country, "CI_lower"] = min(CI)
  gamma_hats[country, "CI_upper"] = max(CI)

  p2 <- ggplot(data.frame(gammas, SSRs), aes(x=gammas, y=SSRs)) +
    geom_line() +
    geom_vline(xintercept=gamma_hat, color="red") +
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

gamma_hats
path = file.path(output_path, paste0("gamma_hats_one_threshhold.csv"))
write.csv(gamma_hats, file = path, row.names = TRUE )


#### test for two attention thresholds ####
gammas = seq(from = 0, to = 10, by = 0.25) # range of thresholds to test

gamma_hats = matrix(0, length(countries), 4)
rownames(gamma_hats) = countries
colnames(gamma_hats) = c("gamma1_hat", "gamma2_hat", "BIC", "AIC")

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
  
  
  # actual threshold testing
  SSRs = matrix(Inf, length(gammas), length(gammas))
  
  for(i in 1:(length(gammas)-1)){
    for(j in (i+1):length(gammas)){
      gamma_1 = gammas[i]
      gamma_2 = gammas[j]
      
      df_country_extension <- df_country %>% 
        mutate(
          reg3 = ifelse(lag_infl_qoq >= gamma_2/4, 1, 0),
          reg2 = ifelse(lag_infl_qoq > gamma_1/4 & lag_infl_qoq < gamma_2/4, 1, 0), 
          reg1 = ifelse(lag_infl_qoq <= gamma_1/4, 1, 0), 
          
          reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
          reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
          reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
          
          reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
          reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
          reg1_FE_past_q_pf = FE_past_q_pf * reg1
        )
      
      m <- lm(exp_infl_1q_pf ~ 0 + 
                reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
              data = df_country_extension, weights = wgt)
      
      SSR = sum(resid(m)^2)
      
      SSRs[i,j] = SSR
    }
  }
  
  SSR_min = min(SSRs)
  gamma1_hat = gammas[which(SSRs == min(SSRs), arr.ind = TRUE)[1,1]]
  gamma2_hat = gammas[which(SSRs == min(SSRs), arr.ind = TRUE)[1,2]]
  
  gamma_hats[country, "gamma1_hat"] = gamma1_hat
  gamma_hats[country, "gamma2_hat"] = gamma2_hat
  
  # compute LR 95% CI
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(lag_infl_qoq >= gamma2_hat/4, 1, 0),
      reg2 = ifelse(lag_infl_qoq > gamma1_hat/4 & lag_infl_qoq < gamma2_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= gamma1_hat/4, 1, 0), 
      
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
          data = df_country_extension, weights = wgt)

  
  gamma_hats[country, "BIC"] = BIC(m)
  gamma_hats[country, "AIC"] = AIC(m)
  
}

gamma_hats
path = file.path(output_path, paste0("gamma_hats_two_threshholds.csv"))
write.csv(gamma_hats, file = path, row.names = TRUE )

path = file.path(output_path, paste0("gamma_hats_one_threshhold.csv"))
gamma_hat_one = read_csv(path)


comb = data.frame(cbind(gamma_hats, gamma_hat_one))
comb <- comb %>%
  mutate(
    BIC_favor_1 = ifelse(BIC.1 < BIC, 1, 0),
    AIC_favor_1 = ifelse(AIC.1 < AIC, 1, 0)
  )









gamma_hats = as.vector(read.csv(path)[1:11,2])
gamma_hats = setNames(best_thresh_test, countries)









### test for attention differences when crossing the threshold ####

params = matrix(0,length(countries), 6)
rownames(params) = countries
colnames(params) = c("rho_L", "rho_H", "pi_L", "pi_H", "gamma_L", "gamma_L_SE", "gamma_H", "gamma_H_SE")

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
  gamma_hat = gamma_hats[country, "gamma_hat"]
    
  df_country_extension <- df_country %>% 
    mutate(
      reg2 = ifelse(lag_infl_qoq > gamma_hat/4, 1, 0),
      reg1 = ifelse(lag_infl_qoq <= gamma_hat/4, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
    
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + ath_lag_exp_infl_1q_pf + ath_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  beta = coefficients(m)
  
  params["rho_L", country] = unname(beta["reg1_lag_exp_infl_1q_pf"])
  params["rho_H", country] = unname(beta["reg2_lag_exp_infl_1q_pf"])

  params["pi_L", country] = unname((beta["reg1"]/(1-beta["reg1_lag_exp_infl_1q_pf"]))*4)
  params["pi_H", country] = unname((beta["reg2"]/(1-beta["reg2_lag_exp_infl_1q_pf"]))*4)

  params["gamma_L", country] = unname(beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"])
  params["gamma_H", country] = unname(beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"])
  
  coeftest(m, vcov = NeweyWest(m, lag = 12))
  
  
}

round(params, 2)


# smooth changes in attention -> this is basically the null
# attention changes within regime
# long run expectations






