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
full_and_plenty_samp = c("DE", "ES", "FR", "IT")
short_samp_countries = c("AT", "EL", "FI", "IE", "PT") # from wave 24 (2022) onward
all_countries = unique(df$a0020)

countries = full_and_plenty_samp


###########################
#### threshold testing ####
###########################

# assuming attention changes only across thresholds what are those thresholds

minimum_share_in_reg = 0.15
pi_bars = seq(from = 0, to = 15, by = 0.1) # range of thresholds to test


#### test for 1 attention thresholds ####
pi_bar_hats_1t = matrix(0, length(countries), 1)
rownames(pi_bar_hats_1t) = countries
colnames(pi_bar_hats_1t) = c("pi_bar_hat_1t")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  SSRs = rep(Inf, length(pi_bars))
  
  for (i in 1:length(pi_bars)) { # length(pi_bars) many iterations (for 0-15, 0.25 -> 61)
    pi_bar_0 = pi_bars[i]
    
    df_country_extension <- df_country %>% 
      mutate( 
        reg2 = ifelse(lag_infl_qoq > pi_bar_0/4, 1, 0), 
        reg1 = ifelse(lag_infl_qoq <= pi_bar_0/4, 1, 0), 
        
        reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
        reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
        
        reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
        reg1_FE_past_q_pf = FE_past_q_pf * reg1
      )
    
    non_NA <- complete.cases(
      df_country_extension$exp_infl_1q_pf,
      df_country_extension$lag_exp_infl_1q_pf,
      df_country_extension$FE_past_q_pf
      )
    
    df_country_extension <- df_country_extension[non_NA,]
    
    n_total <- nrow(df_country_extension)
    
    p1 <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
    p2 <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
    
    if (p1 < minimum_share_in_reg |
        p2 < minimum_share_in_reg) next
    
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
            data = df_country_extension, weights = wgt)
    
    SSR = sum(resid(m)^2)
    
    SSRs[i] = SSR
    
    print(paste(pi_bars[i], " completed"))
  }
  
  SSR_min = min(SSRs)
  pi_bar_hat = pi_bars[which.min(SSRs)]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t"] = pi_bar_hat
}

pi_bar_hats_1t
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
write.csv(pi_bar_hats_1t, file = path_1t, row.names = TRUE )



#### test for 2 attention thresholds ####
pi_bar_hats_2t = matrix(0, length(countries), 2)
rownames(pi_bar_hats_2t) = countries
colnames(pi_bar_hats_2t) = c("pi_bar1_hat_t2", "pi_bar2_hat_t2")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  SSRs = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for(i in 1:(length(pi_bars)-1)){ # length(pi_bars) over 2 many iterations (for 0-15, 0.25 -> 1830 iterations)
    for(j in (i+1):length(pi_bars)){
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]
      
      df_country_extension <- df_country %>% 
        mutate(
          reg3 = ifelse(lag_infl_qoq >= pi_bar2_0/4, 1, 0),
          reg2 = ifelse(lag_infl_qoq > pi_bar1_0/4 & lag_infl_qoq < pi_bar2_0/4, 1, 0), 
          reg1 = ifelse(lag_infl_qoq <= pi_bar1_0/4, 1, 0), 
          
          reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
          reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
          reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
          
          reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
          reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
          reg1_FE_past_q_pf = FE_past_q_pf * reg1
        )
      
      non_NA <- complete.cases(
        df_country_extension$exp_infl_1q_pf,
        df_country_extension$lag_exp_infl_1q_pf,
        df_country_extension$FE_past_q_pf
      )
      
      df_country_extension <- df_country_extension[non_NA,]
      
      n_total <- nrow(df_country_extension)
      
      p1 <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
      p2 <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
      p3 <- sum(df_country_extension$reg3, na.rm = TRUE) / n_total

      if (p1 < minimum_share_in_reg |
          p2 < minimum_share_in_reg |
          p3 < minimum_share_in_reg) next
      
      m <- lm(exp_infl_1q_pf ~ 0 + 
                reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
              data = df_country_extension, weights = wgt)
      
      SSR = sum(resid(m)^2)
      
      SSRs[i,j] = SSR
      
      print(paste(pi_bars[i], pi_bars[j], " completed"))
    }
  }
  
  SSR_min = min(SSRs)
  pi_bar1_hat = pi_bars[which(SSRs == min(SSRs), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars[which(SSRs == min(SSRs), arr.ind = TRUE)[1,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t"] = pi_bar2_hat
  
}

pi_bar_hats_2t
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )



#### test for 3 attention thresholds ####
pi_bars_reduced = seq(from = 0, to = 15, by = 0.5) # range of thresholds to test
pi_bar_hats_3t = matrix(0, length(countries), 3)
rownames(pi_bar_hats_3t) = countries
colnames(pi_bar_hats_3t) = c("pi_bar1_hat_t3", "pi_bar2_hat_t3", "pi_bar3_hat_t3")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  SSRs =array(Inf, dim = c(length(pi_bars), length(pi_bars), length(pi_bars)))
  
  for(i in 1:(length(pi_bars_reduced)-1)){ # length(pi_bars) over 3 many iterations (for 0-15, 0.5 -> 4495 iterations)
    for(j in (i+1):length(pi_bars_reduced)){
      for(k in (j+1):length(pi_bars_reduced)){
        pi_bar1_0 = pi_bars_reduced[i]
        pi_bar2_0 = pi_bars_reduced[j]
        pi_bar3_0 = pi_bars_reduced[k]
        
        df_country_extension <- df_country %>% 
          mutate(
            reg4 = ifelse(lag_infl_qoq >= pi_bar3_0/4, 1, 0),
            reg3 = ifelse(lag_infl_qoq > pi_bar2_0/4 & lag_infl_qoq < pi_bar3_0/4, 1, 0),
            reg2 = ifelse(lag_infl_qoq > pi_bar1_0/4 & lag_infl_qoq <= pi_bar2_0/4, 1, 0), 
            reg1 = ifelse(lag_infl_qoq <= pi_bar1_0/4, 1, 0), 
            
            reg4_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg4,
            reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
            reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
            reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
            
            reg4_FE_past_q_pf = FE_past_q_pf * reg4, 
            reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
            reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
            reg1_FE_past_q_pf = FE_past_q_pf * reg1
          )
        
        non_NA <- complete.cases(
          df_country_extension$exp_infl_1q_pf,
          df_country_extension$lag_exp_infl_1q_pf,
          df_country_extension$FE_past_q_pf
        )
        
        df_country_extension <- df_country_extension[non_NA,]
        
        n_total <- nrow(df_country_extension)
        
        p1 <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
        p2 <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
        p3 <- sum(df_country_extension$reg3, na.rm = TRUE) / n_total
        p4 <- sum(df_country_extension$reg4, na.rm = TRUE) / n_total
        
        if (p1 < minimum_share_in_reg |
            p2 < minimum_share_in_reg |
            p3 < minimum_share_in_reg |
            p4 < minimum_share_in_reg) next
        
        m <- lm(exp_infl_1q_pf ~ 0 + 
                  reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                  reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                  reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf + 
                  reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
                data = df_country_extension, weights = wgt)
        
        SSR = sum(resid(m)^2)
        
        SSRs[i,j,k] = SSR
        print(paste(pi_bars_reduced[i], pi_bars_reduced[i], pi_bars_reduced[i], " completed"))
      }
    }
  }
  
  SSR_min = min(SSRs)
  pi_bar1_hat = pi_bars_reduced[which(SSRs == min(SSRs), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars_reduced[which(SSRs == min(SSRs), arr.ind = TRUE)[1,2]]
  pi_bar3_hat = pi_bars_reduced[which(SSRs == min(SSRs), arr.ind = TRUE)[1,3]]
  
  pi_bar_hats_3t[country, "pi_bar1_hat_3t"] = pi_bar1_hat
  pi_bar_hats_3t[country, "pi_bar2_hat_3t"] = pi_bar2_hat
  pi_bar_hats_3t[country, "pi_bar3_hat_3t"] = pi_bar3_hat
  
}

pi_bar_hats_3t
path_3t = file.path(output_path, paste0("pi_bar_hats_3t.csv"))
write.csv(pi_bar_hats_3t, file = path_3t, row.names = TRUE )



############################################
#### model testing for given thresholds ####
############################################

# given the "optimal thresholds", do threshold models perform better than 
# smooth attention changes/ within regime attention changes

pi_bar_hats_1t = read.csv(path_1t)
pi_bar_hats_2t = read.csv(path_2t)[,2:3]
pi_bar_hats_3t = read.csv(path_3t)[2:5,2:4] # contains all 6 full sample countries
pi_bar_hats = data.frame(cbind(pi_bar_hats_1t, pi_bar_hats_2t, pi_bar_hats_3t)[, 2:7])
rownames(pi_bar_hats) = countries
pi_bar_hats

results <- list()

for (country in countries) {
  results[[country]] <- matrix(NA, 18, 8)
  
  rownames(results[[country]]) <- c(
    "pi_bar_1","pi_bar_2","pi_bar_3",
    "beta_3", "beta_4",
    "gamma_1","gamma_2","gamma_3","gamma_4",
    "n_obs","n1_share","n2_share","n3_share","n4_share",
    "individuals","BIC", "BIC_indiv", "SSR"
  )
  
  colnames(results[[country]]) <- c(
    "0t", "0t_smch", "1t", "1t_wrch", "2t", "2t_wrch", "3t", "3t_wrch"
  )
  
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  # compute country specific mean inflation in each regime
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  ### 0 threshold models ###
  df_country_extension <- df_country
  
  non_NA <- complete.cases(
    df_country_extension$exp_infl_1q_pf,
    df_country_extension$lag_exp_infl_1q_pf,
    df_country_extension$FE_past_q_pf
  )
  
  df_country_extension <- df_country_extension[non_NA,]
  
  n_total <- nrow(df_country_extension)
  individuals <- length(unique(df_country_extension$a0010))
  
  results[[country]]["n_obs", c("0t","0t_smch")] <- n_total
  results[[country]]["n1_share", c("0t","0t_smch")] <- 1
  results[[country]]["individuals", c("0t","0t_smch")] <- individuals
  
  # 0t model
  m <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "0t"] = BIC(m)
  results[[country]]["BIC_indiv", "0t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "0t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "0t"] = beta["FE_past_q_pf"]/beta["lag_exp_infl_1q_pf"]

  # 0t_smch model
  m <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf + lag_infl_qoq_X_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "0t_smch"] = BIC(m)
  results[[country]]["BIC_indiv", "0t_smch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "0t_smch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl = mean(cpi_country$infl_qoq, na.rm = TRUE)
  
  results[[country]]["gamma_1", "0t_smch"] = (beta["FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl)/beta["lag_exp_infl_1q_pf"]
  
  results[[country]]["beta_3", "0t_smch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  
  
  
  ### 1 threshold model ###
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t"]
  results[[country]]["pi_bar_1", "1t"] = pi_bar_hat
  
  df_country_extension <- df_country %>% 
    mutate( 
      reg2 = ifelse(lag_infl_qoq > pi_bar_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= pi_bar_hat/4, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  non_NA <- complete.cases(
    df_country_extension$exp_infl_1q_pf,
    df_country_extension$lag_exp_infl_1q_pf,
    df_country_extension$FE_past_q_pf
  )
  
  df_country_extension <- df_country_extension[non_NA,]
  
  n_total <- nrow(df_country_extension)
  individuals <- length(unique(df_country_extension$a0010))
  
  results[[country]]["n_obs", c("1t", "1t_wrch")] <- n_total
  results[[country]]["n1_share", c("1t", "1t_wrch")] <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
  results[[country]]["n2_share", c("1t", "1t_wrch")] <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
  results[[country]]["individuals", c("1t", "1t_wrch")] <- individuals
  
  # 1t model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)

  results[[country]]["BIC", "1t"] = BIC(m)
  results[[country]]["BIC_indiv", "1t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "1t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "1t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  
  # 1t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "1t_wrch"] = BIC(m)
  results[[country]]["BIC_indiv", "1t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar_hat/4], na.rm = TRUE)
  m_infl2_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar_hat/4], na.rm = TRUE)
  
  results[[country]]["gamma_1", "1t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_1t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_1t)
  results[[country]]["gamma_2", "1t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_1t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_1t)
  
  results[[country]]["beta_3", "1t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[country]]["beta_4", "1t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]

  
  
  ### 2 thresholds model ###
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t"]
  results[[country]]["pi_bar_1", "2t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t"] = pi_bar2_hat
  
  
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(lag_infl_qoq >= pi_bar2_hat/4, 1, 0),
      reg2 = ifelse(lag_infl_qoq > pi_bar1_hat/4 & lag_infl_qoq < pi_bar2_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= pi_bar1_hat/4, 1, 0), 
      
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  non_NA <- complete.cases(
    df_country_extension$exp_infl_1q_pf,
    df_country_extension$lag_exp_infl_1q_pf,
    df_country_extension$FE_past_q_pf
  )
  
  df_country_extension <- df_country_extension[non_NA,]
  
  n_total <- nrow(df_country_extension)
  individuals <- length(unique(df_country_extension$a0010))
  
  results[[country]]["n_obs", c("2t", "2t_wrch")] <- n_total
  results[[country]]["n1_share", c("2t", "2t_wrch")] <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
  results[[country]]["n2_share", c("2t", "2t_wrch")] <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
  results[[country]]["n3_share", c("2t", "2t_wrch")] <- sum(df_country_extension$reg3, na.rm = TRUE) / n_total
  results[[country]]["individuals", c("2t", "2t_wrch")] <- individuals
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "2t"] = BIC(m)
  results[[country]]["BIC_indiv", "2t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "2t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "2t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_3", "2t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  
  # 2t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "2t_wrch"] = BIC(m)
  results[[country]]["BIC_indiv", "2t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar1_hat/4], na.rm = TRUE)
  m_infl2_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar1_hat/4 & cpi_country$infl_qoq < pi_bar2_hat/4], na.rm = TRUE)
  m_infl3_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat/4], na.rm = TRUE)
  
  results[[country]]["gamma_1", "2t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_2t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_2t)
  results[[country]]["gamma_2", "2t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_2t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_2t)
  results[[country]]["gamma_3", "2t_wrch"] = 
    (beta["reg3_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl3_2t)/
    (beta["reg3_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl3_2t)
  
  results[[country]]["beta_3", "2t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[country]]["beta_4", "2t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]
  
  
  
  ### 3 thresholds model ###
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_3t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_3t"]
  pi_bar3_hat = pi_bar_hats[country, "pi_bar3_hat_3t"]
  results[[country]]["pi_bar_1", "3t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "3t"] = pi_bar2_hat
  results[[country]]["pi_bar_3", "3t"] = pi_bar3_hat
  
  df_country_extension <- df_country %>% 
    mutate(
      reg4 = ifelse(lag_infl_qoq >= pi_bar3_hat/4, 1, 0),
      reg3 = ifelse(lag_infl_qoq > pi_bar2_hat/4 & lag_infl_qoq < pi_bar3_hat/4, 1, 0),
      reg2 = ifelse(lag_infl_qoq > pi_bar1_hat/4 & lag_infl_qoq <= pi_bar2_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= pi_bar1_hat/4, 1, 0), 
      
      reg4_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg4,
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg4_FE_past_q_pf = FE_past_q_pf * reg4, 
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  non_NA <- complete.cases(
    df_country_extension$exp_infl_1q_pf,
    df_country_extension$lag_exp_infl_1q_pf,
    df_country_extension$FE_past_q_pf
  )
  
  df_country_extension <- df_country_extension[non_NA,]
  
  n_total <- nrow(df_country_extension)
  individuals <- length(unique(df_country_extension$a0010))
  
  results[[country]]["n_obs", c("3t", "3t_wrch")] <- n_total
  results[[country]]["n1_share", c("3t", "3t_wrch")] <- sum(df_country_extension$reg1, na.rm = TRUE) / n_total
  results[[country]]["n2_share", c("3t", "3t_wrch")] <- sum(df_country_extension$reg2, na.rm = TRUE) / n_total
  results[[country]]["n3_share", c("3t", "3t_wrch")] <- sum(df_country_extension$reg3, na.rm = TRUE) / n_total
  results[[country]]["n4_share", c("3t", "3t_wrch")] <- sum(df_country_extension$reg3, na.rm = TRUE) / n_total
  results[[country]]["individuals", c("3t", "3t_wrch")] <- individuals
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf + 
            reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "3t"] = BIC(m)
  results[[country]]["BIC_indiv", "3t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "3t"] = sum(resid(m)^2)
  
  beta = coefficients(m)
  
  results[[country]]["gamma_1", "3t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "3t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_3", "3t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_4", "3t"] = beta["reg4_FE_past_q_pf"]/beta["reg4_lag_exp_infl_1q_pf"]
  
  # 3t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "3t_wrch"] = BIC(m)
  results[[country]]["BIC_indiv", "3t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "3t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar1_hat/4], na.rm = TRUE)
  m_infl2_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar1_hat/4 & cpi_country$infl_qoq < pi_bar2_hat/4], na.rm = TRUE)
  m_infl3_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat/4 & cpi_country$infl_qoq < pi_bar3_hat/4], na.rm = TRUE)
  m_infl4_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar3_hat/4], na.rm = TRUE)
  
  results[[country]]["gamma_1", "3t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_3t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_3t)
  results[[country]]["gamma_2", "3t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_3t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_3t)
  results[[country]]["gamma_3", "3t_wrch"] = 
    (beta["reg3_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl3_3t)/
    (beta["reg3_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl3_3t)
  results[[country]]["gamma_4", "3t_wrch"] = 
    (beta["reg4_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl4_3t)/
    (beta["reg4_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl4_3t)
  
  results[[country]]["beta_3", "3t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[country]]["beta_4", "3t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]
  
  
  
  results[[country]] = round(results[[country]], 3)
}

write.xlsx(results,
           rowNames = TRUE,
           file = file.path(output_path,"estimation_results.xlsx"),
           overwrite = TRUE)

# ggf beschränken auf DE ES FR IT

# smooth changes in attention -> this is basically the null
# attention changes within regime
# long run expectations

