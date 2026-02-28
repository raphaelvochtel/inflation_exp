rm(list=ls())
setwd('/Users/raphaelvochtel/Documents/inflation_exp_and_balance_sheets')
my_dir              <- getwd()

CES_data_filepath      <- paste0(my_dir,'/input_data')


if ("tidyverse" %in% rownames(installed.packages()) == FALSE) {
  install.packages("tidyverse")
}
library(tidyverse)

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


years <- 2020:2025

# monthly
core_list <- list()
for (y in years) {
  file_path <- file.path(CES_data_filepath, paste0("ecb.CES_data_", y, "_monthly.en.csv"))
  
  core_list[[as.character(y)]] <- read.csv(file_path)
}
core1 <- do.call(rbind, core_list)

file_path <- file.path(CES_data_filepath, "ecb.CES_data_monthly_non_regular.en.csv")
non_regulars <- read.csv(file_path)
non_regulars <- non_regulars %>% select(-a0020)

core <- full_join(
  core1,
  non_regulars,
  by = c("a0010", "a0030")
)

# quarterly
quarterly_list <- list()
for (y in years) {
  file_path <- file.path(CES_data_filepath, paste0("ecb.CES_data_", y, "_quarterly.en.csv"))
  
  quarterly_list[[as.character(y)]] <- read.csv(file_path)
}
quarterly <- do.call(rbind, quarterly_list)

# yearly topical
yearly_cf              <- read.csv(file.path(CES_data_filepath, "ecb.CES_modules_topical_cf.en.csv"))
yearly_ho              <- read.csv(file.path(CES_data_filepath, "ecb.CES_modules_topical_ho.en.csv"))

# other stuff
rec_backg              <- read.csv(file.path(CES_data_filepath, "ecb.CES_data_background.en.csv"))

cpi_data               <- read.csv(file.path(CES_data_filepath, "ei_cphi_m__custom_20195849_linear_2_0.csv"))
cpi_data <- cpi_data %>%
  select(geo, TIME_PERIOD, OBS_VALUE) %>%
  rename(a0020 := "geo",
         a0030 := "TIME_PERIOD",
         cpi   := "OBS_VALUE") %>%
  group_by(a0020) %>%
    mutate(
      a0030 = row_number()
    ) %>%
  ungroup()

# filter data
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

# filter core file
df_udf <- core %>%
  # filter(a0030 >= 30) %>% # due to "expansion" of scales (if one includes both, many variables make jump in wave 30)
  rename_with(
    ~ paste0(.x, "_old"),
    .cols = matches("^(c1150|c1152)_\\d+$")
  ) %>%
  mutate( # watch out: coded differently than before (to get higher coding for higher values)
    c1152_1 = c1152_10_old,
    c1152_2 = c1152_9_old,
    c1152_3 = c1152_8_old,
    c1152_4 = c1152_7_old,
    c1152_5 = c1152_6_old,
    c1152_6 = c1152_5_old,
    c1152_7 = c1152_4_old,
    c1152_8 = c1152_3_old,
    c1152_9 = c1152_2_old,
    c1152_10 = c1152_1_old,
    
    c1150_1 = c1150_8_old,
    c1150_2 = c1150_7_old,
    c1150_3 = c1150_6_old,
    c1150_4 = c1150_5_old,
    c1150_5 = c1150_4_old,
    c1150_6 = c1150_3_old,
    c1150_7 = c1150_2_old,
    c1150_8 = c1150_1_old
  ) %>%
  select(-contains("_old")) %>%
  mutate(
    # standardize the subjective distribution to 100%
    wsk_masse_inf   = ifelse(a0030 <= 30, rowSums(across(starts_with("c1150_"))), rowSums(across(starts_with("c1152_")))),

    c1152_1 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_1/wsk_masse_inf * 100, c1152_1),
    c1152_2 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_2/wsk_masse_inf * 100, c1152_2),
    c1152_3 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_3/wsk_masse_inf * 100, c1152_3),
    c1152_4 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_4/wsk_masse_inf * 100, c1152_4),
    c1152_5 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_5/wsk_masse_inf * 100, c1152_5),
    c1152_6 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_6/wsk_masse_inf * 100, c1152_6),
    c1152_7 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_7/wsk_masse_inf * 100, c1152_7),
    c1152_8 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_8/wsk_masse_inf * 100, c1152_8),
    c1152_9 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_9/wsk_masse_inf * 100, c1152_9),
    c1152_10 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1152_10/wsk_masse_inf * 100, c1152_10),
    
    c1150_1 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_1/wsk_masse_inf * 100, c1150_1),
    c1150_2 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_2/wsk_masse_inf * 100, c1150_2),
    c1150_3 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_3/wsk_masse_inf * 100, c1150_3),
    c1150_4 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_4/wsk_masse_inf * 100, c1150_4),
    c1150_5 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_5/wsk_masse_inf * 100, c1150_5),
    c1150_6 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_6/wsk_masse_inf * 100, c1150_6),
    c1150_7 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_7/wsk_masse_inf * 100, c1150_7),
    c1150_8 = ifelse(wsk_masse_inf > 0 & wsk_masse_inf != 100, c1150_8/wsk_masse_inf * 100, c1150_8),
    
    wsk_masse_inf   = ifelse(a0030 <= 30, rowSums(across(starts_with("c1150_"))), rowSums(across(starts_with("c1152_")))),
  ) %>%
  filter(
    wsk_masse_inf == 100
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
    
    exp_infl_subj_mean = ifelse(a0030 <= 30, exp_infl_subj_mean_1, exp_infl_subj_mean_2),
    exp_infl_sq_subj_mean = ifelse(a0030 <= 30, exp_infl_sq_subj_mean_1, exp_infl_sq_subj_mean_2),
    
    exp_infl_subj_sd      = sqrt(exp_infl_sq_subj_mean - exp_infl_subj_mean^2),
    
    round_to_5_score = rowSums(across(c(c4020, c4030, c4031, c1020, c1120), ~ .x %% 5 == 0)),
  
    exp_D_real_inc_12m = c3220 - c1120,
    D_subj_infl = c1120 - c1020,
    
    age_g = factor(a1010_age_prec),
    emp_stat = factor(emp_status),
    
    mortg_int_rate_12m = ifelse(a0030 < 30, c5111, c5113)
  ) %>%
  rename(
    own_fin_sit_12m = c3110,
    exp_D_nom_inc_12m = c3220,
    suf_liq = c7010,
    hh_inc_quint = b7040_quintile,
    exp_macro_growth_12m = c4020,
    macro_unemp_now = c4030,
    exp_macro_unemp_12m = c4031,
    infl_past_pf = c1020,
    exp_infl_12m_pf = c1120,
    exp_infl_3y_pf = c1220,
    exp_infl_5y_pf = e2020,
    # saving_int_rate_12m = c5013, #### NOT IN DATASET ############################################################################################
    ECB_infl_target = flc2000 # only from wave 60 on-wards
  ) %>%
  select(
    a0010, a0020, a0030, wgt, exp_infl_subj_mean, exp_infl_subj_sd, exp_infl_12m_pf,
    exp_infl_3y_pf, exp_infl_5y_pf, exp_D_nom_inc_12m, exp_D_real_inc_12m, infl_past_pf, D_subj_infl,
    emp_stat, age_g, hh_inc_quint, own_fin_sit_12m, suf_liq, round_to_5_score,
    exp_macro_growth_12m, macro_unemp_now, exp_macro_unemp_12m, mortg_int_rate_12m, ECB_infl_target,
    c6120
         )

# unify spending variable
df_udf <- unify_brackets(df_udf, "c6120")

quarterly_spending_and_saving <- quarterly %>%
  select(
    a0010, a0030,
    contains("q1010_2"), contains("q1010_3"), - q1010_2, -q1010_3, q1111 #### NOT IN DATASET ######################################################
  ) %>%
  mutate(
    a0030 = a0030 - 1, # because all realized spending questions refer to the previous month/ previous quarter

    nom_total_cons = rowSums(across(paste0("q1010_", 21:32)), na.rm = TRUE),
    nom_non_durable_cons = rowSums(across(paste0("q1010_", c(21, 22, 23, 24, 28, 29, 30, 31))), na.rm = TRUE),
    nom_durable_cons = rowSums(across(paste0("q1010_", c(25, 27))), na.rm = TRUE),
    
    nom_debt_repayment = q1010_26,
    
    nom_saving = case_when(
      is.na(q1111)      ~ NA_real_,
      q1111 < 0         ~ NA_real_,
      q1111 == 1        ~ 0,
      q1111 == 2        ~ 100,
      q1111 == 3        ~ 300,
      q1111 == 4        ~ 750,
      q1111 == 5        ~ 1500,
      q1111 == 6        ~ 3000,
      q1111 == 7        ~ 5000,
      q1111 == 8        ~ 8000,
      q1111 == 9        ~ 15000,
      q1111 == 10       ~ 25000,
      q1111 == 11       ~ 30000
    )
  ) %>%
  left_join(cpi_data, by = c("a0020", "a0030")) %>%
  mutate(
    real_total_cons = nom_total_cons / (cpi/100),
    log_real_total_cons = log(real_total_cons + (real_total_cons^2+1)^0.5),
    real_non_durable_cons = nom_non_durable_cons / (cpi/100),
    log_real_non_durable_cons = log(real_non_durable_cons + (real_non_durable_cons^2+1)^0.5),
    real_durable_cons = nom_durable_cons / (cpi/100),
    log_real_durable_cons = log(real_durable_cons + (real_durable_cons^2+1)^0.5),
    
    real_debt_repayment = nom_debt_repayment / (cpi/100),
    log_real_debt_repayment = log(real_debt_repayment + (real_debt_repayment^2 + 1)^0.5 ),
    
    real_saving = nom_saving / (cpi/100),
    log_real_saving = log(real_saving + (real_saving^2 + 1)^0.5 )
  ) %>%
  select(
    a0010, wave, contains("real_"), contains("nom_")
  )



yearly_ho_udf <- yearly_ho %>%
  filter(
    !(a0030 == 26 & is.na(g1010)),
    !(a0030 == 26 & (g1310 < 0 | is.na(g1310))),
    !(a0030 != 26 & g1311 < 0 ),
    !(a0030 == 26 & !is.na(g2010_1) & g2010_1 < 0),
    !(a0030 == 26 & !is.na(g2010_2) & g2010_2 < 0),
    !(a0030 == 26 & !is.na(g2020_1) & g2020_1 < 0),
    !(a0030 == 26 & !is.na(g2020_2) & g2020_2 < 0),
    !(a0030 != 26 & !is.na(g2210)   & g2210 < 0),
    !(a0030 != 26 & !is.na(g2110_prec) & g2110_prec < 0),
    !(a0030 != 26 & !is.na(g2220_prec) & g2220_prec < 0),
    !(a0030 == 26 & !is.na(g1110_prec) & g1110_prec < 0),
    !(a0030 != 26 & !is.na(g1111_prec) & g1111_prec < 0),
    !(a0030 == 26 & !is.na(g1330_prec) & g1330_prec < 0),
    !(a0030 != 26 & !is.na(g1331_prec) & g1331_prec < 0),
    !(a0030 == 26 & g1010 == 1 & is.na(g1110_prec)),
    !(a0030 == 26 & g1310 == 1 & is.na(g1330_prec))
    # !(a0030 != 26 & g1411 < 0),
    # !(a0030 == 26 & !is.na(g1420_prec) & g1420_prec < 0),
    # !(a0030 != 26 & !is.na(g1421_prec) & g1421_prec < 0)
  ) %>%
  mutate(
    own_main_prop = case_when(
      a0030 == 26 & g1010 == 1        ~ 1,
      a0030 == 26 & g1010 != 1        ~ 0,
      a0030 >  26 & g1011 %in% c(1,2) ~ 1,
      a0030 >  26 & g1011 %in% c(3,4) ~ 0,
      TRUE                           ~ NA_real_
    ),
    
    own_other_prop = case_when(
      a0030 == 26 & g1310 == 1 ~ 1,
      a0030 == 26 & g1310 == 2 ~ 0,
      a0030 >  26 & g1311 == 1 ~ 1,
      a0030 >  26 & g1311 == 2 ~ 0,
      TRUE                    ~ NA_real_
    ),
    
    D_own_prop = ifelse(own_main_prop == 1 | own_other_prop == 1, 1, 0),
    
    
    
    mortg_main = case_when(
      own_main_prop == 0                             ~ 0,
      a0030 == 26 & own_main_prop == 1 & g2010_1 == 1 ~ 1,
      a0030 == 26 & own_main_prop == 1 & g2010_1 == 0 ~ 0,
      a0030 >  26 & g1011 == 1                     ~ 1,
      a0030 >  26 & g1011 != 1                     ~ 0,
      TRUE                                        ~ NA_real_
    ),
    mortg_other = case_when(
      own_other_prop == 0                             ~ 0,
      a0030 == 26 & own_other_prop == 1 & g2010_2 == 1 ~ 1,
      a0030 == 26 & own_other_prop == 1 & g2010_2 == 0 ~ 0,
      a0030 >  26 & own_other_prop == 1 & g2210   == 1 ~ 1,
      a0030 >  26 & own_other_prop == 1 & g2210   == 0 ~ 0,
      TRUE                                   ~ NA_real_
    ),
    
    D_mortg = ifelse(mortg_main == 1 | mortg_other == 1, 1, 0),
    
    # g2030 g2031 g2130 NOT IN DATA ######################################################################
    D_fixed_mortg = case_when(
      D_mortg == 0   ~ 0,
      is.na(D_mortg) ~ NA_real_,
      a0030 == 26     ~ ifelse(g2030 == 2, 1, 0),
      a0030 == 38     ~ ifelse(g2031 == 2 | (g2031 == 3 & g2130 == 2), 1, 0),
      a0030 >= 50     ~ ifelse(g2410 == 2 & g2420 >= 3, 1, 0)
    ),

    D_adj_mortg = case_when(
      D_mortg == 0   ~ 0,
      is.na(D_mortg) ~ NA_real_,
      a0030 == 26 ~ ifelse(g2030 %in% c(1,3), 1, 0),
      a0030 == 38 ~ ifelse(g2031 == 1 | (g2031 == 3 & g2130 == 1), 1, 0),
      a0030 >= 50 ~ ifelse(g2410 == 1 | (g2410 == 2 & g2420 < 3), 1, 0)
    ),
  
    
    
    outst_mortg_main_26 = case_when(
      a0030 != 26          ~ NA_real_,
      mortg_main == 0   ~ 0,
      is.na(mortg_main) ~ NA_real_,
      g2020_1 < 0         ~ NA_real_,
      g2020_1 == 1        ~ 25000,
      g2020_1 == 2        ~ 75000,
      g2020_1 == 3        ~ 125000,
      g2020_1 == 4        ~ 175000,
      g2020_1 == 5        ~ 250000,
      g2020_1 == 6        ~ 350000,
      g2020_1 == 7        ~ 450000,
      g2020_1 == 8        ~ 750000,
      g2020_1 == 9        ~ 1000000
    ),
    
    outst_mortg_main_else = case_when(
      !(a0030 %in% c(38,50,62))  ~ NA_real_,
      mortg_main == 0         ~ 0,
      is.na(mortg_main)       ~ NA_real_,
      g2110_prec < 0                 ~ NA_real_,
      g2110_prec == 1                ~ 12500,
      g2110_prec == 2                ~ 37500,
      g2110_prec == 3                ~ 62500,
      g2110_prec == 4                ~ 87500,
      g2110_prec == 5                ~ 125000,
      g2110_prec == 6                ~ 175000,
      g2110_prec == 7                ~ 250000,
      g2110_prec == 8                ~ 350000,
      g2110_prec == 9                ~ 450000,
      a0030 != 62 & g2110_prec == 10  ~ 750000,
      a0030 != 62 & g2110_prec == 11  ~ 1000000,
      a0030 == 62 & g2110_prec == 10  ~ 600000,
      a0030 == 62 & g2110_prec == 11  ~ 850000,
      a0030 == 62 & g2110_prec == 12  ~ 1000000
    ),
    outst_mortg_main = ifelse(a0030 == 26, outst_mortg_main_26, outst_mortg_main_else),

    
    outst_mortg_other_26 = case_when(
      a0030 != 26          ~ NA_real_,
      mortg_other == 0  ~ 0,
      is.na(mortg_other)~ NA_real_,
      g2020_2 < 0         ~ NA_real_,
      g2020_2 == 1        ~ 25000,
      g2020_2 == 2        ~ 75000,
      g2020_2 == 3        ~ 125000,
      g2020_2 == 4        ~ 175000,
      g2020_2 == 5        ~ 250000,
      g2020_2 == 6        ~ 350000,
      g2020_2 == 7        ~ 450000,
      g2020_2 == 8        ~ 750000,
      g2020_2 == 9        ~ 1000000
    ),
    
    outst_mortg_other_else = case_when(
      !(a0030 %in% c(38,50,62))  ~ NA_real_,
      mortg_other == 0        ~ 0,
      is.na(mortg_other)      ~ NA_real_,
      g2220_prec < 0                 ~ NA_real_,
      g2220_prec == 1                ~ 12500,
      g2220_prec == 2                ~ 37500,
      g2220_prec == 3                ~ 62500,
      g2220_prec == 4                ~ 87500,
      g2220_prec == 5                ~ 125000,
      g2220_prec == 6                ~ 175000,
      g2220_prec == 7                ~ 250000,
      g2220_prec == 8                ~ 350000,
      g2220_prec == 9                ~ 450000,
      a0030 != 62 & g2220_prec == 10  ~ 750000,
      a0030 != 62 & g2220_prec == 11  ~ 1000000,
      a0030 == 62 & g2220_prec == 10  ~ 600000,
      a0030 == 62 & g2220_prec == 11  ~ 850000,
      a0030 == 62 & g2220_prec == 12  ~ 1000000
    ),
    outst_mortg_other = ifelse(a0030 == 26, outst_mortg_other_26, outst_mortg_other_else),
    
    LIAB_outst_mortg = outst_mortg_main + outst_mortg_other,
    
    
    
    g1111_prec = case_when(
      a0030 != 26                             ~ g1111_prec,
      own_main_prop == 0                   ~ NA_real_,
      own_main_prop == 1 & g1110_prec > 1   ~ g1110_prec + 1,
      own_main_prop == 1 & g1110_prec == 1  ~ g1110_prec,
      own_main_prop == 1 & g1110_prec < 0   ~ -999
    ),
    
    prop_main = case_when(
      own_main_prop == 0   ~ 0,
      is.na(own_main_prop) ~ NA_real_,
      g1111_prec < 0    ~ NA_real_,
      g1111_prec == 1   ~ 37500,
      g1111_prec == 2   ~ 87500,
      g1111_prec == 3   ~ 125000,
      g1111_prec == 4   ~ 175000,
      g1111_prec == 5   ~ 225000,
      g1111_prec == 6   ~ 275000,
      g1111_prec == 7   ~ 350000,
      g1111_prec == 8   ~ 450000,
      g1111_prec == 9   ~ 600000,
      g1111_prec == 10  ~ 800000,
      g1111_prec == 11  ~ 1000000
    ),
    
    g1331_prec = case_when(
      a0030 != 26                            ~ g1331_prec,
      own_other_prop == 0                   ~ NA_real_,
      own_other_prop == 1 & g1330_prec > 1   ~ g1330_prec + 1,
      own_other_prop == 1 & g1330_prec == 1  ~ g1330_prec,
      own_other_prop == 1 & g1330_prec < 0   ~ -999
    ),
    
    prop_other = case_when(
      own_other_prop == 0   ~ 0,
      is.na(own_other_prop) ~ NA_real_,
      g1331_prec < 0    ~ NA_real_,
      g1331_prec == 1   ~ 37500,
      g1331_prec == 2   ~ 87500,
      g1331_prec == 3   ~ 125000,
      g1331_prec == 4   ~ 175000,
      g1331_prec == 5   ~ 225000,
      g1331_prec == 6   ~ 275000,
      g1331_prec == 7   ~ 350000,
      g1331_prec == 8   ~ 450000,
      g1331_prec == 9   ~ 600000,
      g1331_prec == 10  ~ 800000,
      g1331_prec == 11  ~ 1000000
    ),
    
    ASSET_prop = prop_main + prop_other,
    
    
    
    # g1411 = ifelse(a0030 == 26, g1410, g1411),
    # D_own_busin = ifelse(g1411 == 1, 1, 0),
    # g1420_prec = ifelse(a0030 == 26 & D_own_busin == 1 & g1420_prec > 3, g1420_prec + 2, g1420_prec),
    # g1421_prec = ifelse(a0030 == 26, g1420_prec, g1421_prec),
    # 
    # ASSET_busin = case_when(
    #   D_own_busin == 0             ~ 0,
    #   is.na(D_own_busin)           ~ NA_real_,
    #   g1421_prec < 1   ~ NA_real_,
    #   g1421_prec <= 4  ~ 0,
    #   g1421_prec == 5  ~ 12500,
    #   g1421_prec == 6  ~ 50000,
    #   g1421_prec == 7  ~ 112500,
    #   g1421_prec == 8  ~ 175000,
    #   g1421_prec == 9  ~ 225000,
    #   g1421_prec == 10 ~ 300000,
    #   g1421_prec == 11 ~ 425000,
    #   g1421_prec == 12 ~ 625000,
    #   g1421_prec == 13 ~ 875000,
    #   g1421_prec == 14 ~ 1000000
    # ),
    # LIAB_busin = case_when(
    #   D_own_busin == 0     ~ 0,
    #   is.na(D_own_busin)   ~ NA_real_,
    #   g1421_prec < 1        ~ NA_real_,
    #   g1421_prec >= 4       ~ 0,
    #   g1421_prec == 1  ~ 50000,
    #   g1421_prec == 2  ~ 30000,
    #   g1421_prec == 3  ~ 5000
    # )
  ) %>%
  rename(
    D_ASSET_own_prop := D_own_prop,
    D_LIAB_mortg := D_mortg,
    D_ASSET_own_busin := D_own_busin,
    D_LIAB_fix_rate_mortg := D_fixed_mortg,
    D_LIAB_adj_rate_mortg := D_adj_mortg
  ) %>%
  select(a0010, a0030, contains("ASSET"), contains("LIAB"), contains("own_"), contains("prop_"))
# use g2311 (monthly payments on mortgage) to interpolate outstanding amount
table(yearly_ho$a0030)-table(yearly_ho_udf$a0030)


translate_F1031 <- function(x, type) {

  recode_table <- list(
    "1&2" = c(
      `1` = 50, `2` = 300, `3` = 750,
      `4` = 1500, `5` = 2500, `6` = 4000, `7` = 7500,
      `8` = 12500, `9` = 17500, `10` = 25000,
      `11` = 35000, `12` = 45000, `13` = 60000,
      `14` = 85000, `15` = 125000, `16` = 175000,
      `17` = 200000
    ),
    "3" = c(
      `1` = 50, `2` = 200, `3` = 400,
      `4` = 600, `5` = 850, `6` = 1500,
      `7` = 2500, `8` = 4000,
      `9` = 5000
    ),
    "8" = c(
      `1` = 50, `2` = 200, `3` = 450,
      `4` = 800, `5` = 1250, `6` = 2000,
      `7` = 3750, `8` = 7500, `9` = 12500,
      `10` = 17500, `11` = 25000, `12` = 40000,
      `13` = 60000, `14` = 85000, `15` = 100000
    ),
    "other" = c(
      `1` = 250, `2` = 750, `3` = 1750, `4` = 3750,
      `5` = 7500, `6` = 12500, `7` = 17500,
      `8` = 25000, `9` = 35000, `10` = 45000,
      `11` = 60000, `12` = 85000, `13` = 125000,
      `14` = 175000, `15` = 300000, `16` = 500000
    )
  )
  
  mapping <- recode_table[[type]]
  out <- unname(mapping[as.character(x)])
  as.numeric(out)
}
translate_F4020 <- function(x, type) {

  recode_table <- list(
    "5" = c(
      `1` = 150, `2` = 400, `3` = 750,
      `4` = 1500, `5` = 2500, `6` = 4000, `7` = 7500,
      `8` = 15000, `9` = 20000
    ),
    "other" = c(
      `1` = 250, `2` = 750, `3` = 1750, `4` = 3750,
      `5` = 7500, `6` = 12500, `7` = 17500,
      `8` = 25000, `9` = 30000
    )
  )
  
  mapping <- recode_table[[type]]
  out <- unname(mapping[as.character(x)])
  as.numeric(out)
}

yearly_cf_udf <- yearly_cf %>%
  rename(wave = a0030) %>%
  mutate(
    D_ASSET_CurrentAcc = ifelse(f1010_1 < 0, NA_real_, f1010_1),
    ASSET_CurrentAcc   = ifelse(D_ASSET_CurrentAcc == 1, translate_F1031(f1031_1, "1&2"), 0),

    D_ASSET_SavingsAcc = ifelse(f1010_2 < 0, NA_real_, f1010_2),
    ASSET_SavingsAcc   = ifelse(D_ASSET_SavingsAcc == 1, translate_F1031(f1031_2, "1&2"), 0),

    D_ASSET_HoldCash   = ifelse(f1010_3 < 0, NA_real_, f1010_3),
    ASSET_Cash         = ifelse(D_ASSET_HoldCash == 1, translate_F1031(f1031_3, "3"), 0),

    D_ASSET_IndStocks  = ifelse(f1010_4 < 0, NA_real_, f1010_4),
    ASSET_IndStocks    = ifelse(D_ASSET_IndStocks == 1, translate_F1031(f1031_4, "other"), 0),
    
    D_ASSET_ETFs       = ifelse(f1010_5 < 0, NA_real_, f1010_5),
    ASSET_ETFs         = ifelse(D_ASSET_ETFs == 1, translate_F1031(f1031_5, "other"), 0),

    D_ASSET_NonPublShares   = ifelse(f1010_6 < 0, NA_real_, f1010_6),
    ASSET_NonPublShares     = ifelse(D_ASSET_NonPublShares == 1, translate_F1031(f1031_6, "other"), 0),
    
    D_ASSET_Bonds      = ifelse(f1010_7 < 0, NA_real_, f1010_7),
    ASSET_Bonds        = ifelse(D_ASSET_Bonds == 1, translate_F1031(f1031_7, "other"), 0),
    
    D_ASSET_OccPension = ifelse(f1010_9 < 0, NA_real_, f1010_9),
    ASSET_OccPension   = ifelse(D_ASSET_OccPension == 1, translate_F1031(f1031_9, "other"), 0),
    
    D_ASSET_VolPension = ifelse(f1010_10 < 0, NA_real_, f1010_10),
    ASSET_VolPension   = ifelse(D_ASSET_VolPension == 1, translate_F1031(f1031_10, "other"), 0),
    
    D_ASSET_WholeLifeIns    = ifelse(f1010_11 < 0, NA_real_, f1010_11),
    ASSET_WholeLifeIns      = ifelse(D_ASSET_WholeLifeIns == 1, translate_F1031(f1031_11, "other"), 0),
    
    D_ASSET_other      = ifelse(f1010_12 < 0, NA_real_, f1010_12),
    ASSET_other        = ifelse(D_ASSET_other == 1, translate_F1031(f1031_12, "other"), 0),
    
    
    
    D_LIAB_Overdraft   = ifelse(f4010_1 < 0, NA_real_, f4010_1),
    LIAB_Overdraft     = ifelse(D_LIAB_Overdraft == 1, translate_F4020(f4020_1, "other"), 0),
    
    D_LIAB_Leasing     = ifelse(f4010_2 < 0, NA_real_, f4010_2),
    LIAB_Leasing       = ifelse(D_LIAB_Leasing == 1, translate_F4020(f4020_2, "other"), 0),
    
    D_LIAB_CarLoan     = ifelse(f4010_3 < 0, NA_real_, f4010_3),
    LIAB_CarLoan       = ifelse(D_LIAB_CarLoan == 1, translate_F4020(f4020_3, "other"), 0),
    
    D_LIAB_StudentLoan = ifelse(f4010_4 < 0, NA_real_, f4010_4),
    LIAB_StudentLoan   = ifelse(D_LIAB_StudentLoan == 1, translate_F4020(f4020_4, "other"), 0),
    
    D_LIAB_FriendsFamilyLoan = ifelse(f4010_5 < 0, NA_real_, f4010_5),
    LIAB_FriendsFamilyLoan   = ifelse(D_LIAB_FriendsFamilyLoan == 1, translate_F4020(f4020_5, "5"), 0),
    
    D_LIAB_other       = ifelse(f4010_6 < 0, NA_real_, f4010_6),
    LIAB_other         = ifelse(D_LIAB_other == 1, translate_F4020(f4020_6, "other"), 0)
    
  ) %>%
  select(a0010, wave, contains("ASSET"), contains("LIAB")) %>%
  filter(
    !is.na(ASSET_CurrentAcc),
    !is.na(D_ASSET_CurrentAcc),
    !is.na(ASSET_SavingsAcc),
    !is.na(D_ASSET_SavingsAcc),
    !is.na(ASSET_Cash),
    !is.na(D_ASSET_HoldCash),

    !is.na(ASSET_IndStocks),
    !is.na(D_ASSET_IndStocks),
    !is.na(ASSET_ETFs),
    !is.na(D_ASSET_ETFs),
    !is.na(ASSET_NonPublShares),
    !is.na(D_ASSET_NonPublShares),
    !is.na(ASSET_Bonds),
    !is.na(D_ASSET_Bonds),
    
    !is.na(ASSET_OccPension),
    !is.na(D_ASSET_OccPension),
    !is.na(ASSET_VolPension),
    !is.na(D_ASSET_VolPension),
    !is.na(ASSET_WholeLifeIns),
    !is.na(D_ASSET_WholeLifeIns),
    !is.na(ASSET_other),
    !is.na(D_ASSET_other),

    !is.na(LIAB_Overdraft),
    !is.na(D_LIAB_Overdraft),
    !is.na(LIAB_Leasing),
    !is.na(D_LIAB_Leasing),
    !is.na(LIAB_CarLoan),
    !is.na(D_LIAB_CarLoan),
    !is.na(LIAB_StudentLoan),
    !is.na(D_LIAB_StudentLoan),
    !is.na(LIAB_FriendsFamilyLoan),
    !is.na(D_LIAB_FriendsFamilyLoan),
    !is.na(LIAB_other),
    !is.na(D_LIAB_other)
  )

# merge all samples
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(quarterly_spending_and_saving, by = c("a0010", "wave")) %>%
  left_join(yearly_ho_udf, by = c("a0010", "wave")) %>%
  left_join(yearly_cf_udf, by = c("a0010", "wave"))

# Winsorize quant variables
quan_variables <- c("exp_real_inc_ch_12m", "infl_past_pf", "infl_exp_12m_pf", "infl_exp_3y_pf", "infl_exp_5y_pf", 
                    "exp_nom_inc_ch_12m", "mortg_int_rate_12m", "macro_growth_12m", "macro_unemp_12m", "c6120",
                    "log_real_total_cons", "log_real_non_durable_cons", "log_real_durable_cons",
                    "log_real_debt_repayment", "log_real_saving")

for (quanvar in quan_variables) {
  helper_df <- df %>%
    select(a0010, a0020, wave, wgt_bld, all_of(quanvar)) %>%
    rename(answer = all_of(quanvar)) %>%
    filter(answer != -999)
  
  winsorized_helper_df <- helper_df %>%
    group_by(wave, a0020) %>%
    group_modify(function(group_data, group_keys) {
      cuts <- weighted_percentile(group_data$answer, group_data$wgt_bld)
      lower_bound <- cuts[1]
      upper_bound <- cuts[2]
      
      group_data <- group_data %>%
        mutate(
          answer = ifelse( (answer < lower_bound | answer > upper_bound), NA_real_, answer)
        )
      return(group_data)
    }) %>%
    ungroup() %>%
    select(a0010, wave, answer)
  
  df <- df %>%
    left_join(winsorized_helper_df, by = c("wave", "a0010")) %>%
    select(-all_of(quanvar)) %>%
    rename(!!quanvar := answer)
}


# fill extensive margin where possible (if respondent answered the same in two or more consecutive years)
yearly_ho_samples <- seq(from = 26, to = max(core$wave, na.rm = TRUE), by = 12)
yearly_cf_samples <- seq(from = 35, to = max(core$wave, na.rm = TRUE), by = 12)

df_fill <- df
ho_vars = names(yearly_ho_udf)[3:11]
cf_vars = names(yearly_cf_udf)[3:36]

for (var in ho_vars) {
  new_name <- paste0(var, "_filled")
  
  df_fill <- df_fill %>%
    arrange(a0010, wave) %>%
    group_by(a0010) %>%
    mutate(
      last_val = ifelse(wave %in% yearly_ho_samples, !!sym(var), NA_real_),
      next_val = ifelse(wave %in% yearly_ho_samples, !!sym(var), NA_real_)
    ) %>%
    fill(last_val, .direction = "down") %>%
    fill(next_val, .direction = "up") %>%
    mutate(
      var_filled = case_when(
        wave %in% yearly_ho_samples                               ~ !!sym(var),
        wave %in% (as.vector(outer(yearly_ho_samples, 1:6, "+"))) ~ last_val,
        wave %in% (as.vector(outer(yearly_ho_samples, 1:5, "-"))) ~ next_val,
        TRUE                                                      ~ !!sym(var)
      )
    ) %>%
    ungroup() %>%
    rename(!!new_name := var_filled) %>%
    select(-last_val, -next_val)
  
  diff_table <- table(df_fill[[new_name]], useNA = "ifany") - 
    table(df_fill[[var]], useNA = "ifany")
  
  message("Variable ", var, ":")
  print(diff_table)
}

for (var in cf_vars) {
  new_name <- paste0(var, "_filled")
  
  df_fill <- df_fill %>%
    arrange(a0010, wave) %>%
    group_by(a0010) %>%
    mutate(
      last_val = ifelse(wave %in% yearly_cf_samples, !!sym(var), NA_real_),
      next_val = ifelse(wave %in% yearly_cf_samples, !!sym(var), NA_real_)
    ) %>%
    fill(last_val, .direction = "down") %>%
    fill(next_val, .direction = "up") %>%
    mutate(
      var_filled = case_when(
        wave %in% yearly_cf_samples                               ~ !!sym(var),
        wave %in% (as.vector(outer(yearly_cf_samples, 1:6, "+"))) ~ last_val,
        wave %in% (as.vector(outer(yearly_cf_samples, 1:5, "-"))) ~ next_val,
        TRUE                                                      ~ !!sym(var)
      )
    ) %>%
    ungroup() %>%
    rename(!!new_name := var_filled) %>%
    select(-last_val, -next_val)
  
  diff_table <- table(df_fill[[new_name]], useNA = "ifany") - 
    table(df_fill[[var]], useNA = "ifany")
  
  message("variable ", var, ":")
  print(diff_table)
}

rm(core, df, df_udf, quarterly, yearly_ho, yearly_cf, helper_df, quarterly_spending, winsorized_helper_df, rec_backg)
save.image( file = "CES_data_zwischenergebnis.RData" )
load("CES_data_zwischenergebnis.RData")


ids_ho <- unique(yearly_ho_udf$a0010[yearly_ho_udf$wave != 62]) # because main property value is missing in wave 62 no wealth balance possible
ids_cf <- unique(yearly_cf_udf$a0010)

ids_intersection <- intersect(ids_ho, ids_cf) # ids for which it is at least theoretically possible to construct a wealth account

quarterly_samples <- seq(from = 30, to = 54, by = 3)

df_fill <- df_fill %>%
  filter(
    a0010 %in% ids_intersection,
    wave %in% quarterly_samples
  )

table(table(df_fill$a0010))

min_share = 0.05

df_fill <- df_fill %>%
  mutate(
    total_assets =
      ASSET_prop_filled + ASSET_busin_filled + ASSET_CurrentAcc_filled +
      ASSET_SavingsAcc_filled + ASSET_Cash_filled + ASSET_IndStocks_filled +
      ASSET_ETFs_filled + ASSET_NonPublShares_filled + ASSET_Bonds_filled +
      ASSET_OccPension_filled + ASSET_VolPension_filled + ASSET_WholeLifeIns_filled +
      ASSET_other_filled,
    
    total_liabilities =
      LIAB_outst_mortg_filled + LIAB_busin_filled + LIAB_Overdraft_filled + 
      LIAB_Leasing_filled + LIAB_CarLoan_filled + LIAB_StudentLoan_filled + 
      LIAB_FriendsFamilyLoan_filled + LIAB_other_filled,
    
    net_wealth = (total_assets - total_liabilities)/100000,
    
    net_saver  = ifelse(net_wealth > 0, 1, 0),
    net_borrow = ifelse(net_wealth < 0, 1, 0),
    
    ASSET_share_own_prop         = ifelse(total_assets > 0, ASSET_prop_filled / total_assets, 0),
    D_ASSET_min_share_prop       = ifelse(ASSET_share_own_prop > min_share, 1, 0),
    ASSET_share_busin            = ifelse(total_assets > 0, ASSET_busin_filled / total_assets, 0),
    D_ASSET_min_share_busin      = ifelse(ASSET_share_busin > min_share, 1, 0),
    ASSET_share_CurrentAcc       = ifelse(total_assets > 0, ASSET_CurrentAcc_filled / total_assets, 0),
    D_ASSET_min_share_CurrentAcc = ifelse(ASSET_share_CurrentAcc > min_share, 1, 0),
    ASSET_share_SavingsAcc       = ifelse(total_assets > 0, ASSET_SavingsAcc_filled / total_assets, 0),
    D_ASSET_min_share_SavingsAcc = ifelse(ASSET_share_SavingsAcc > min_share, 1, 0),
    ASSET_share_Cash             = ifelse(total_assets > 0, ASSET_Cash_filled / total_assets, 0),
    D_ASSET_min_share_Cash       = ifelse(ASSET_share_Cash > min_share, 1, 0),
    ASSET_share_IndStocks        = ifelse(total_assets > 0, ASSET_IndStocks_filled / total_assets, 0),
    D_ASSET_min_share_IndStocks  = ifelse(ASSET_share_IndStocks > min_share, 1, 0),
    ASSET_share_ETFs             = ifelse(total_assets > 0, ASSET_ETFs_filled / total_assets, 0),
    D_ASSET_min_share_ETFS       = ifelse(ASSET_share_ETFs > min_share, 1, 0),
    ASSET_share_NonPublShares       = ifelse(total_assets > 0, ASSET_NonPublShares_filled / total_assets, 0),
    D_ASSET_min_share_NonPublShares = ifelse(ASSET_share_NonPublShares > min_share, 1, 0),
    ASSET_share_Bonds            = ifelse(total_assets > 0, ASSET_Bonds_filled / total_assets, 0),
    D_ASSET_min_share_Bonds      = ifelse(ASSET_share_Bonds > min_share, 1, 0),
    ASSET_share_OccPension       = ifelse(total_assets > 0, ASSET_OccPension_filled / total_assets, 0),
    D_ASSET_min_share_OccPension = ifelse(ASSET_share_OccPension > min_share, 1, 0),
    ASSET_share_VolPension       = ifelse(total_assets > 0, ASSET_VolPension_filled / total_assets, 0),
    D_ASSET_min_share_VolPension = ifelse(ASSET_share_VolPension > min_share, 1, 0),
    ASSET_share_WholeLifeIns     = ifelse(total_assets > 0, ASSET_WholeLifeIns_filled / total_assets, 0),
    D_ASSET_min_share_WholeLifeIns  = ifelse(ASSET_share_WholeLifeIns > min_share, 1, 0),
    
    LIAB_share_mortg             = ifelse(total_liabilities > 0, LIAB_outst_mortg_filled / total_liabilities, 0),
    D_LIAB_min_share_mortg       = ifelse(LIAB_share_mortg > min_share, 1, 0),
    LIAB_share_busin             = ifelse(total_liabilities > 0, LIAB_busin_filled / total_liabilities, 0),
    D_LIAB_min_share_busin       = ifelse(LIAB_share_busin > min_share, 1, 0),
    LIAB_share_Overdraft         = ifelse(total_liabilities > 0, LIAB_Overdraft_filled / total_liabilities, 0),
    D_LIAB_min_share_Overdraft   = ifelse(LIAB_share_Overdraft > min_share, 1, 0),
    LIAB_share_Leasing           = ifelse(total_liabilities > 0, LIAB_Leasing_filled / total_liabilities, 0),
    D_LIAB_min_share_Leasing     = ifelse(LIAB_share_Leasing > min_share, 1, 0),
    LIAB_share_CarLoan           = ifelse(total_liabilities > 0, LIAB_CarLoan_filled / total_liabilities, 0),
    D_LIAB_min_share_CarLoan     = ifelse(LIAB_share_CarLoan > min_share, 1, 0),
    LIAB_share_StudentLoan       = ifelse(total_liabilities > 0, LIAB_StudentLoan_filled / total_liabilities, 0),
    D_LIAB_min_share_StudentLoan = ifelse(LIAB_share_StudentLoan > min_share, 1, 0),
    LIAB_share_FriendsFamilyLoan       = ifelse(total_liabilities > 0, LIAB_FriendsFamilyLoan_filled / total_liabilities, 0),
    D_LIAB_min_share_FriendsFamilyLoan = ifelse(LIAB_share_FriendsFamilyLoan > min_share, 1, 0),
    
  )



rm(quan_variables, quanvar, helper_df, cpi_data, datalabels, quarterly_mortgage, df_udf, cf_vars, ho_vars, min_share, winner_threshold,
   quarterly_spending_and_saving, country_labels, quarterly_samples, yearly_cf, rec_backg, winsorized_helper_df, ids_cf, ids_ho, ids_intersection,
   background_data_file, CES_data_filepath, core_data_file, datalabel_file, quarterly_data_file, yearly_ho_data_file,
   interpolated_percentile, unify_brackets, weighted_percentile, yearly_cf_udf, yearly_ho_udf, diff_table, 
   var, new_name, yearly_cf_data_file, yearly_cf_samples, yearly_ho_samples, translate_F1031, translate_F4020
   )


save.image( file = "CES_data_ready_for_analysis.RData" )

load("CES_data_ready_for_analysis.RData")


#### actual estimation ####

LIAB_dummies  = names(df_fill)[startsWith(names(df_fill), "D_LIAB_min_share")]
ASSET_dummies = names(df_fill)[startsWith(names(df_fill), "D_ASSET_min_share")]
all_dummies   = c(LIAB_dummies, ASSET_dummies)
dummies_fmla  = paste(all_dummies, collapse = " + ")

LIAB_shares   = names(df_fill)[startsWith(names(df_fill), "LIAB_share")]
ASSET_shares  = names(df_fill)[startsWith(names(df_fill), "ASSET_share")]
all_shares    = c(LIAB_shares, ASSET_shares)
shares_fmla   = paste(all_shares, collapse = " + ")



run_analysis <- function(data, x_var, margin){
  models <- list()
  for (y_var in ys) {
    if (margin == "extensive") {
      fmla <- as.formula(
        paste(y_var, "~", x_var, "* (", dummies_fmla, ")")
      )
    }
    if (margin == "net_wealth") {
      fmla <- as.formula(
        paste(y_var, "~", x_var, "* net_wealth")
      )
    }
    
    fmla1 <- update(fmla, . ~ . + factor(wave) + factor(a0020) +
                      unemp + work_partt + female + young + old + partner + Nchildren + suf_liq + quintiles + education +
                      quiz_score + round_to_5_score + exp_infl_subj_sd)
    
    fmla2 <- update(fmla1, . ~ . + macro_unemp_12m + macro_growth_12m)
    fmla3 <- update(fmla2, . ~ . + infl_exp_3y_pf + infl_exp_5y_pf)
    fmla4 <- update(fmla3, . ~ . + saving_int_rate_12m)
    
    m1 <- lm(fmla1, data = data, weights = wgt_bld)
    m2 <- lm(fmla2, data = data, weights = wgt_bld)
    m3 <- lm(fmla3, data = data, weights = wgt_bld)
    m4 <- lm(fmla4, data = data, weights = wgt_bld)
    
    models[[paste0(y_var, " (1)")]] <- m1
    models[[paste0(y_var, " (2)")]] <- m2
    models[[paste0(y_var, " (3)")]] <- m3
    models[[paste0(y_var, " (4)")]] <- m4
  }
    
    file_path <- paste0("results/", margin, "_", x_var, ".docx")
    
    modelsummary(
      models,
      vcov = ~a0010,
      stars = TRUE,
      output = file_path
    )
}


run_intensive_analysis <- function(data, y_var, x_var, instrument) {
  n = length(all_shares)
  row_names = all_shares
  
  fmla <- as.formula(
    paste(y_var, "~", x_var, "* (", shares_fmla, ")")
  )
  
  est_results   <- matrix( nrow = n , ncol = 4 )
  sd_results    <- matrix( nrow = n , ncol = 4 )
  tstat_results <- matrix( nrow = n , ncol = 4 )
  Rsq_results   <- matrix( nrow = 1 , ncol = 4 )
  obs_results   <- matrix( nrow = 1 , ncol = 4 )
  
  
  for (spec in 4:7) {
    function_name <- paste0("reg_spec_", spec)
    reg_func      <- get(function_name)
    
    results <- reg_func(data, y_var, x_var, fmla, n)
    
    est_results[,spec]   <- (exp(results[[1]])-1)
    sd_results[,spec]    <- exp(results[[1]])*results[[2]]
    tstat_results[,spec] <- results[[3]]
    Rsq_results[1,spec]  <- results[[4]]
    obs_results[1,spec]  <- results[[5]]
  }
  
  # save summary matrix
  rownames(est_results) <- row_names
  rownames(sd_results)  <- row_names
  rownames(tstat_results)  <- row_names
  col_names <- c("V4", "V5", "V6", "V7")
  colnames(est_results) <- col_names
  colnames(sd_results)  <- col_names
  colnames(tstat_results)  <- col_names
  colnames(Rsq_results) <- col_names
  colnames(obs_results)  <- col_names
  
  est_results   <- est_results[instrument, , drop = FALSE]
  sd_results    <- sd_results[instrument, , drop = FALSE]
  tstat_results <- tstat_results[instrument, , drop = FALSE]
  
  wb <- createWorkbook()
  mat_list <- list(
    "est_results" = est_results,
    "sd_results"  = sd_results,
    "tstat_results"  = tstat_results,
    "Rsq_results" = Rsq_results,
    "obs_results" = obs_results
  )
  for (sheet_name in names(mat_list)) {
    addWorksheet(wb, sheet_name)
    writeData(wb, sheet_name, mat_list[[sheet_name]], rowNames = TRUE, colNames = TRUE)
  }
  filename <- paste0("results/intensive/", instrument, "_", y_var, "_", x_var, ".xlsx")
  saveWorkbook(wb, file = filename, overwrite = TRUE)
}


# extensive and net_wealth
margins <- c("net_wealth")
ys      <- c("log_real_total_cons", "log_real_debt_repayment", "log_real_saving")
xs      <- c("infl_exp_12m_pf", "exp_infl_subj_mean")
for (m in margins) {
  for (x in xs){
    run_analysis(df_fill, x, m)
  }
}

# intensive margin
for (i in seq_along(all_shares)) {
  instrument <- all_shares[i]
  coresponding_dummy <- all_dummies[i]

  helper_df <- df_fill %>%
    filter(!!sym(coresponding_dummy) == 1)

  for (y in ys) {
    for (x in xs) {
      run_intensive_analysis(helper_df, y, x, instrument)
    }
  }
}


# robustness check halter-status
dummy_df <- df_fill[ , all_dummies]

cor_mat <- cor(dummy_df, use = "pairwise.complete.obs")

corrplot(cor_mat, method = "color", type = "upper", 
         tl.col = "black", tl.cex = 0.7)