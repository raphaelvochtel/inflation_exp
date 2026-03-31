
path_result_table = file.path(base_output_path, paste0("results_gender.tex"))

genders = c(1, 2)
split_labels = c("male", "female")

results <- matrix(NA, 15, 6)

rownames(results) <- c(
  "attention_male", "se_attention_male",
  "attention_female", "se_attention_female",
  "p:same_attention",
  "slope_male", "se_slope_male",
  "slope_female", "se_slope_female",
  "p:same_slope",
  "n_male", "n_female",
  "ind_male", "ind_female",
  "SSR"
)

colnames(results) <- c(
  "split_intrcpt", "3y_intrcpt", "ind_FE",
  "split_intrcpt_wrch", "3y_intrcpt_wrch", "ind_FE_wrch"
)



df_split <- df %>%
  mutate(
    male = ifelse(gender_var == 1, 1, 0),
    female = ifelse(gender_var == 2, 1, 0),
    
    lag_exp_infl_male = lag_exp_infl * male,
    lag_exp_infl_female = lag_exp_infl * female,
    
    FE_tm1_male = FE_tm1 * male,
    FE_tm1_female = FE_tm1 * female,
    
    infl_tm1_X_FE_tm1_male = infl_tm1_X_FE_tm1 * male, 
    infl_tm1_X_FE_tm1_female = infl_tm1_X_FE_tm1 * female
  )

df_3y_exp_split <- df_3y_exp %>%
  mutate(
    male = ifelse(gender_var == 1, 1, 0),
    female = ifelse(gender_var == 2, 1, 0),
    
    lag_exp_infl_male = lag_exp_infl * male,
    lag_exp_infl_female = lag_exp_infl * female,
    
    FE_tm1_male = FE_tm1 * male,
    FE_tm1_female = FE_tm1 * female,
    
    exp_infl_3y_pf_male = exp_infl_3y_pf * male,
    exp_infl_3y_pf_female = exp_infl_3y_pf * female,
    
    infl_tm1_X_FE_tm1_male = infl_tm1_X_FE_tm1 * male, 
    infl_tm1_X_FE_tm1_female = infl_tm1_X_FE_tm1 * female
  )

df_ind_FE_split <- df_ind_FE %>%
  mutate(
    male = ifelse(gender_var == 1, 1, 0),
    female = ifelse(gender_var == 2, 1, 0),
    
    lag_exp_infl_dm_male = lag_exp_infl_dm * male,
    lag_exp_infl_dm_female = lag_exp_infl_dm * female,
    
    FE_tm1_dm_male = FE_tm1_dm * male,
    FE_tm1_dm_female = FE_tm1_dm * female,
    
    infl_tm1_X_FE_tm1_dm_male = infl_tm1_X_FE_tm1_dm * male, 
    infl_tm1_X_FE_tm1_dm_female = infl_tm1_X_FE_tm1_dm * female
  )

results[c("n_male", "n_female", "ind_male", "ind_female"), "split_intrcpt"] =  c(sum(df_split$male), sum(df_split$female), 
                                                                                 length(unique(df_split$a0010[df_split$male == 1])), length(unique(df_split$a0010[df_split$female == 1])))
results[c("n_male", "n_female", "ind_male", "ind_female"), "3y_intrcpt"] =     c(sum(df_3y_exp_split$male), sum(df_3y_exp_split$female), 
                                                                                 length(unique(df_3y_exp_split$a0010[df_3y_exp_split$male == 1])), length(unique(df_3y_exp_split$a0010[df_3y_exp_split$female == 1])))
results[c("n_male", "n_female", "ind_male", "ind_female"), "ind_FE"] =         c(sum(df_ind_FE_split$male), sum(df_ind_FE_split$female), 
                                                                                 length(unique(df_ind_FE_split$a0010[df_ind_FE_split$male == 1])), length(unique(df_ind_FE_split$a0010[df_ind_FE_split$female == 1])))

results[, "split_intrcpt_wrch"] = results[, "split_intrcpt"]
results[, "3y_intrcpt_wrch"] = results[, "3y_intrcpt"]
results[, "ind_FE_wrch"] = results[, "ind_FE"]



#### 0t ####

##### standard model (no fixed effects) #####
m <- lm(exp_infl ~ 0 +
          male + lag_exp_infl_male + FE_tm1_male +
          female + lag_exp_infl_female + FE_tm1_female,
        data = df_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

attention_male = beta[3]/beta[2]
se_attention_male = deltamethod(~ x3/x2, beta, V)

attention_female = beta[6]/beta[5]
se_attention_female = deltamethod(~ x6/x5, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ (x3/x2) - (x6/x5), beta, V)

t_stat = H / se_H
p_value = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", "SSR"), "split_intrcpt"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value, SSR)


##### individual long term expectations #####
m <- lm(exp_infl ~ 0 +
          exp_infl_3y_pf_male + lag_exp_infl_male + FE_tm1_male +
          exp_infl_3y_pf_female + lag_exp_infl_female + FE_tm1_female,
        data = df_3y_exp_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

attention_male = beta[3]/beta[2]
se_attention_male = deltamethod(~ x3/x2, beta, V)

attention_female = beta[6]/beta[5]
se_attention_female = deltamethod(~ x6/x5, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ (x3/x2) - (x6/x5), beta, V)

t_stat = H / se_H
p_value = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", "SSR"), "3y_intrcpt"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value, SSR)


##### individual fixed effects #####
m <- lm(exp_infl_dm ~ 0 +
          lag_exp_infl_dm_male + FE_tm1_dm_male + 
          lag_exp_infl_dm_female + FE_tm1_dm_female,
        data = df_ind_FE_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

attention_male = beta[2]/beta[1]
se_attention_male = deltamethod(~ x2/x1, beta, V)

attention_female = beta[4]/beta[3]
se_attention_female = deltamethod(~ x4/x3, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ (x2/x1) - (x4/x3), beta, V)

t_stat = H / se_H
p_value = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", "SSR"), "ind_FE"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value, SSR)



#### 0t wrch ####

mean_infl_tm1 <- mean(cpi_data$infl_tm1[cpi_data$a0020 == "EA19"])

##### standard model (no fixed effects) #####
m <- lm(exp_infl ~ 0 +
          male + lag_exp_infl_male + FE_tm1_male + infl_tm1_X_FE_tm1_male +
          female + lag_exp_infl_female + FE_tm1_female + infl_tm1_X_FE_tm1_female,
        data = df_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

# level
attention_male = beta[3]/beta[2] + beta[4]/beta[2] * mean_infl_tm1
se_attention_male = deltamethod(~ x3/x2 + (x4/x2) * mean_infl_tm1, beta, V)

attention_female = beta[7]/beta[6] + beta[8]/beta[6] * mean_infl_tm1
se_attention_female = deltamethod(~ x7/x6 + (x8/x6) * mean_infl_tm1, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ x3/x2 - x7/x6 + ( (x4/x2) - (x8/x6) ) * mean_infl_tm1, beta, V)

t_stat = H / se_H
p_value_level = 2 * (1 - pnorm(abs(t_stat)))

# slope
slope_male = beta[4]/beta[2]
se_slope_male = deltamethod(~ x4/x2, beta, V)

slope_female = beta[8]/beta[6]
se_slope_female = deltamethod(~ x8/x6, beta, V)

# test same slope
H = slope_male - slope_female
se_H = deltamethod(~ (x4/x2) - (x8/x6), beta, V)

t_stat = H / se_H
p_value_slope = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", 
          "slope_male", "se_slope_male",
          "slope_female", "se_slope_female",
          "p:same_slope",
          "SSR"), "split_intrcpt_wrch"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value_level,
                                       slope_male, slope_female, se_slope_male, se_slope_female, p_value_slope,
                                       SSR)


##### individual long term expectations #####
m <- lm(exp_infl ~ 0 +
          exp_infl_3y_pf_male + lag_exp_infl_male + FE_tm1_male + infl_tm1_X_FE_tm1_male +
          exp_infl_3y_pf_female + lag_exp_infl_female + FE_tm1_female + infl_tm1_X_FE_tm1_female,
        data = df_3y_exp_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

# level
attention_male = beta[3]/beta[2] + beta[4]/beta[2] * mean_infl_tm1
se_attention_male = deltamethod(~ x3/x2 + (x4/x2) * mean_infl_tm1, beta, V)

attention_female = beta[7]/beta[6] + beta[8]/beta[6] * mean_infl_tm1
se_attention_female = deltamethod(~ x7/x6 + (x8/x6) * mean_infl_tm1, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ x3/x2 - x7/x6 + ( (x4/x2) - (x8/x6) ) * mean_infl_tm1, beta, V)

t_stat = H / se_H
p_value_level = 2 * (1 - pnorm(abs(t_stat)))

# slope
slope_male = beta[4]/beta[2]
se_slope_male = deltamethod(~ x4/x2, beta, V)

slope_female = beta[8]/beta[6]
se_slope_female = deltamethod(~ x8/x6, beta, V)

# test same slope
H = slope_male - slope_female
se_H = deltamethod(~ (x4/x2) - (x8/x6), beta, V)

t_stat = H / se_H
p_value_slope = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", 
          "slope_male", "se_slope_male",
          "slope_female", "se_slope_female",
          "p:same_slope",
          "SSR"), "3y_intrcpt_wrch"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value_level,
                                    slope_male, slope_female, se_slope_male, se_slope_female, p_value_slope,
                                    SSR)


##### individual fixed effects #####
m <- lm(exp_infl_dm ~ 0 +
          lag_exp_infl_dm_male + FE_tm1_dm_male + infl_tm1_X_FE_tm1_dm_male +
          lag_exp_infl_dm_female + FE_tm1_dm_female + infl_tm1_X_FE_tm1_dm_female,
        data = df_ind_FE_split)

SSR = sum(resid(m)^2)

beta = m$coefficients
V = vcovCL(m, cluster = ~ a0010)

# level
attention_male = beta[2]/beta[1] + beta[3]/beta[1] * mean_infl_tm1
se_attention_male = deltamethod(~ x2/x1 + (x3/x1) * mean_infl_tm1, beta, V)

attention_female = beta[5]/beta[4] + beta[6]/beta[4] * mean_infl_tm1
se_attention_female = deltamethod(~ x5/x4 + (x6/x4) * mean_infl_tm1, beta, V)

# test same attention
H = attention_male - attention_female
se_H = deltamethod(~ x2/x1 - x5/x4 + ( (x3/x1) - (x6/x4) ) * mean_infl_tm1, beta, V)

t_stat = H / se_H
p_value = 2 * (1 - pnorm(abs(t_stat)))

# slope
slope_male = beta[3]/beta[1]
se_slope_male = deltamethod(~ x3/x1, beta, V)

slope_female = beta[6]/beta[4]
se_slope_female = deltamethod(~ x6/x4, beta, V)

# test same slope
H = slope_male - slope_female
se_H = deltamethod(~ (x3/x1) - (x6/x4), beta, V)

t_stat = H / se_H
p_value_slope = 2 * (1 - pnorm(abs(t_stat)))

results[c("attention_male", "se_attention_male",
          "attention_female", "se_attention_female",
          "p:same_attention", 
          "slope_male", "se_slope_male",
          "slope_female", "se_slope_female",
          "p:same_slope",
          "SSR"), "ind_FE_wrch"] = c(attention_male, se_attention_male, attention_female, se_attention_female, p_value_level,
                                slope_male, slope_female, se_slope_male, se_slope_female, p_value_slope,
                                SSR)


# make_tex_table(results, gender, file = path_result_table)
