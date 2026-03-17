
output_path = file.path(base_output_path, paste0("countries"))
path_1t = file.path(output_path, paste0("pi_bar_hats_1t_ind_anch.csv"))
path_2t = file.path(output_path, paste0("pi_bar_hats_2t_ind_anch.csv"))
path_feasible = file.path(output_path, paste0("feasible_t_ind_anch.csv"))
path_F = file.path(output_path, paste0("bootstrap_F_ind_anch.csv"))
path_result_table = file.path(output_path, paste0("estimation_results_ind_anch.xlsx"))

countries = slct_sample

##########################################
#### find feasible thresholds (combs) ####
##########################################

feasible_t = matrix(0, length(countries), 4)
rownames(feasible_t) = countries
colnames(feasible_t) = c("lowest_index", "next_lowest_index", "next_highest_index", "highest_index")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$exp_infl_3y_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  # 1t
  lowest_index <- NA
  highest_index <- NA
  
  for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p <- mean(df_country$lag_infl_qoq < pi_bar_0, na.rm = TRUE)
    
    if (p >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in length(pi_bars):1) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p <- mean(df_country$lag_infl_qoq >= pi_bar_0, na.rm = TRUE)
    
    if (p >= minimum_share_in_reg) {
      highest_index <- i
      break
    }
  }
  
  # 2t
  next_lowest_index <- NA
  next_highest_index <- NA
  
  for (i in lowest_index:highest_index) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    pi_bar_lower_bound = pi_bars[lowest_index]
    pi_bar_lower_bound = ((1+pi_bar_lower_bound/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p <- mean(df_country$lag_infl_qoq >= pi_bar_lower_bound & df_country$lag_infl_qoq < pi_bar_0, na.rm = TRUE)
    
    if (p >= minimum_share_in_reg) {
      next_lowest_index <- i
      break
    }
  }
  
  for (i in highest_index:lowest_index) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    pi_bar_upper_bound = pi_bars[highest_index]
    pi_bar_upper_bound = ((1+pi_bar_upper_bound/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p <- mean(df_country$lag_infl_qoq >= pi_bar_0 & df_country$lag_infl_qoq < pi_bar_upper_bound, na.rm = TRUE)
    
    if (p >= minimum_share_in_reg) {
      next_highest_index <- i
      break
    }
  }
  
  feasible_t[country, "lowest_index"] = lowest_index
  feasible_t[country, "next_lowest_index"] = next_lowest_index
  feasible_t[country, "next_highest_index"] = next_highest_index
  feasible_t[country, "highest_index"] = highest_index
}

write.csv(feasible_t, file = path_feasible, row.names = TRUE )


###########################
#### threshold testing ####
###########################

#### test for the 1 optimal attention threshold ####
pi_bar_hats_1t = matrix(0, length(countries), 6)
rownames(pi_bar_hats_1t) = countries
colnames(pi_bar_hats_1t) = c("pi_bar_hat_lower_1t", "pi_bar_hat_1t", "pi_bar_hat_upper_1t", 
                             "pi_bar_hat_lower_1t_wrch", "pi_bar_hat_1t_wrch", "pi_bar_hat_upper_1t_wrch")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$exp_infl_3y_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  # apply grid search
  results <- find_1t_ind_anchor(df_country, bootstrap = FALSE)
  SSRs_1t <- results[[1]]
  SSRs_1t_wrch <- results[[2]]
  
  
  # 1t
  SSR_min = min(SSRs_1t)
  
  mins = which(SSRs_1t == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t"] = pi_bar_hat
  
  LR = dim(df_country)[1]*(SSRs_1t - SSR_min)/SSR_min
  CI = pi_bars[LR <= crit_LR_95]
  
  pi_bar_hats_1t[country, "pi_bar_hat_lower_1t"] = min(CI)
  pi_bar_hats_1t[country, "pi_bar_hat_upper_1t"] = max(CI)
  
  
  # 1t_wrch
  SSR_min = min(SSRs_1t_wrch)
  
  mins = which(SSRs_1t_wrch == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t_wrch"] = pi_bar_hat
  
  LR = dim(df_country)[1]*(SSRs_1t_wrch - SSR_min)/SSR_min
  CI = pi_bars[LR <= crit_LR_95]
  
  pi_bar_hats_1t[country, "pi_bar_hat_lower_1t_wrch"] = min(CI)
  pi_bar_hats_1t[country, "pi_bar_hat_upper_1t_wrch"] = max(CI)
}

pi_bar_hats_1t
write.csv(pi_bar_hats_1t, file = path_1t, row.names = TRUE )



#### test for the 2 optimal attention thresholds ####
pi_bar_hats_2t = matrix(0, length(countries), 12)
rownames(pi_bar_hats_2t) = countries
colnames(pi_bar_hats_2t) = c("pi_bar1_hat_lower_2t", "pi_bar1_hat_2t", "pi_bar1_hat_upper_2t",
                             "pi_bar2_hat_lower_2t", "pi_bar2_hat_2t", "pi_bar2_hat_upper_2t",
                             "pi_bar1_hat_lower_2t_wrch", "pi_bar1_hat_2t_wrch", "pi_bar1_hat_upper_2t_wrch",
                             "pi_bar2_hat_lower_2t_wrch", "pi_bar2_hat_2t_wrch", "pi_bar2_hat_upper_2t_wrch")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$exp_infl_3y_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  # apply grid search
  results <- find_2t_ind_anchor(df_country)
  SSRs_2t <- results[[1]]
  SSRs_2t_wrch <- results[[2]]
  
  
  # 2t
  SSR_min = min(SSRs_2t)
  
  mins = which(SSRs_2t == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t"] = pi_bar2_hat
  
  LR = dim(df_country)[1]*(SSRs_2t - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_lower_2t"] = min(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_lower_2t"] = min(CI2)
  
  pi_bar_hats_2t[country, "pi_bar1_hat_upper_2t"] = max(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_upper_2t"] = max(CI2)
  
  
  # 2t_wrch
  SSR_min = min(SSRs_2t_wrch)
  
  mins = which(SSRs_2t_wrch == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t_wrch"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t_wrch"] = pi_bar2_hat
  
  LR = dim(df_country)[1]*(SSRs_2t_wrch - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_lower_2t_wrch"] = min(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_lower_2t_wrch"] = min(CI2)
  
  pi_bar_hats_2t[country, "pi_bar1_hat_upper_2t_wrch"] = max(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_upper_2t_wrch"] = max(CI2)
  
}

pi_bar_hats_2t
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )



############################################
#### Hansen bootstrapped threshold test ####
############################################

F_s = matrix(0, length(countries), B)
rownames(F_s) = countries

# 0t vs 1t 
# create B datasets for which we know that is a linear model without thresholds
# estimate for each the optimal threshold and the test-statistic F = SSR_0t - SSR_1t / sigma_hat^2
# thereby we have distribution of F under null of 0t

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$exp_infl_3y_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  # 0t baseline
  df_country_extension <- df_country %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  m0 = lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  res0 = resid(m0)
  beta0 = coef(m0)
  
  ids = unique(df_country_extension$a0010)
  n_ids = length(ids)
  T_obs = nrow(df_country_extension)
  
  for (b in 1:B) {
    ### wild cluster bootstrap
    # draw individuals WITH replacement
    boot_ids = sample(ids, size = n_ids, replace = TRUE)
    
    #
    # we create a panel that follows by construction a linear model (no threshold)
    # but has the same serial correlated/ heteroskedastic error structure
    # to see how big F gets just by chance
    df_country_bootst = bind_rows(
      lapply(boot_ids, function(id){
        
        df_i = df_country_extension[df_country_extension$a0010 == id, ]
        
        res_i = res0[df_country_extension$a0010 == id]
        
        v_i = sample(c(-1,1), size = 1)
        
        df_i$res_star = v_i * res_i
        
        df_i
      })
    )
    
    rownames(df_country_bootst) = NULL
    
    df_country_bootst <- df_country_bootst %>%
      mutate(
        y_hat0 = beta0["reg1"] * reg1 +
          beta0["reg1_lag_exp_infl_1q_pf"] * reg1_lag_exp_infl_1q_pf +
          beta0["reg1_FE_past_q_pf"] * reg1_FE_past_q_pf,
        
        exp_infl_1q_pf = y_hat0 + res_star
      )
    
    # compute SSR0 for bootstrapped sample
    m0_star = lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf, 
                 data = df_country_bootst, weights = wgt)
    
    SSR0_star = sum(df_country_bootst$wgt/sum(df_country_bootst$wgt) * resid(m0_star)^2)
    
    # apply grid search to bootstrapped sample and get minimized SSR1
    results = find_1t_ind_anchor(df_country_bootst, TRUE)
    
    SSR1_star = min(results[[1]])
    
    F_s[country, b] = (dim(df_country_bootst)[1]-6)*(SSR0_star - SSR1_star)/SSR1_star
    
    print(paste("bootstrap", b, " for country", country, " completed"))
  }
  
}

F_s
write.csv(F_s, file = path_F, row.names = TRUE)



############################################
#### model testing for given thresholds ####
############################################

# given the "optimal thresholds", investigate which models perform best
# (constant attention, smooth change, thresholds w/wo within regime change)

pi_bar_hats_1t = read.csv(path_1t)
pi_bar_hats_2t = read.csv(path_2t)[,2:13]
pi_bar_hats = data.frame(cbind(pi_bar_hats_1t, pi_bar_hats_2t)[, 2:19])
rownames(pi_bar_hats) = countries
pi_bar_hats

reg1_vars = c("reg1_lag_exp_infl_1q_pf", "reg1_FE_past_q_pf")
reg2_vars = c("reg2_lag_exp_infl_1q_pf", "reg2_FE_past_q_pf")
reg3_vars = c("reg3_lag_exp_infl_1q_pf", "reg3_FE_past_q_pf")

interaction_vars = c("lag_infl_qoq_X_lag_exp_infl_1q_pf", "lag_infl_qoq_X_FE_past_q_pf")

results <- list()

for (country in countries) {
  # setup result table
  results[[country]] <- matrix(NA, 26, 6)
  
  rownames(results[[country]]) <- c(
    "pi_bar_1", "pi_bar_1_CI_95", 
    "pi_bar_2", "pi_bar_2_CI_95",
    "beta_3", "SE_beta_3", 
    "beta_4", "SE_beta_4",
    "gamma_1", "SE_gamma_1",
    "gamma_2", "SE_gamma_2",
    "gamma_3", "SE_gamma_3",
    "p:gamma_1=gamma_2", "p:gamma_1=gamma_2=gamma_3",
    "n_obs","n1_share","n2_share","n3_share",
    "individuals", "avg_coverage_in_mil",
    "BIC", "SSR",
    "best_model",
    "p:t=0"
  )
  
  colnames(results[[country]]) <- c(
    "0t", "0t_wrch", "1t", "1t_wrch", "2t", "2t_wrch"
  )
  
  # define the datasets
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$exp_infl_3y_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  n_total <- nrow(df_country)
  individuals <- length(unique(df_country$a0010))
  avg_coverage <- sum(df_country$wgt)/max(df_country$a0030) /1000000
  
  results[[country]]["n_obs", ] <- n_total
  results[[country]]["individuals", ] <- individuals
  results[[country]]["avg_coverage_in_mil", ] <- avg_coverage
  
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  
  
  
  ##########################
  ### 0 threshold models ###
  ##########################
  
  df_country_extension <- df_country %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  results[[country]]["n1_share", c("0t","0t_wrch")] <- 1
  
  #### 0t model ####
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR0 = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "0t"] = individuals * log(SSR0) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "0t"] = SSR0
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_1", "0t"] = gamma_1
  results[[country]]["SE_gamma_1", "0t"] = se_gamma_1
  
  
  
  #### 0t_wrch model #### adapt gamma
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "0t_wrch"] = individuals * log(SSR) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "0t_wrch"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl = mean(cpi_country$infl_qoq, na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[4]*m_infl)/(beta_sub[1]+beta_sub[3]*m_infl)
  se_gamma_1 = deltamethod(~ (x2+x4*m_infl)/(x1+x3*m_infl), beta_sub, V_sub)
  
  results[[country]]["gamma_1", "0t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "0t_wrch"] = se_gamma_1
  
  # beta 3&4
  results[[country]]["beta_3", "0t_wrch"] = beta_sub[3]
  results[[country]]["SE_beta_3", "0t_wrch"] = sqrt(V_sub[3,3])
  
  results[[country]]["beta_4", "0t_wrch"] = beta_sub[4]
  results[[country]]["SE_beta_4", "0t_wrch"] = sqrt(V_sub[4,4])
  
  
  
  
  #########################
  ### 1 threshold model ###
  #########################
  
  #### 1t model ####
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t"]
  results[[country]]["pi_bar_1", "1t"] = pi_bar_hat
  pi_bar_hat = ((1+pi_bar_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  CI_lower = pi_bar_hats[country, "pi_bar_hat_lower_1t"]
  CI_upper = pi_bar_hats[country, "pi_bar_hat_upper_1t"]
  results[[country]]["pi_bar_1_CI_95", "1t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  
  df_country_extension <- df_country %>% 
    mutate(
      reg2 = ifelse(lag_infl_qoq >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(lag_infl_qoq < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  results[[country]]["n1_share", "1t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "1t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR1 = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "1t"] = individuals * log(SSR1) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "1t"] = SSR1
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_1", "1t"] = gamma_1
  results[[country]]["SE_gamma_1", "1t"] = se_gamma_1
  
  # gamma 2
  vars = reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_2", "1t"] = gamma_2
  results[[country]]["SE_gamma_2", "1t"] = se_gamma_2
  
  # H_0: gamma 1 = gamma 2
  vars = c(reg1_vars, reg2_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = gamma_2 - gamma_1
  se_H = deltamethod(~ x4/x3 - x2/x1, beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[country]]["p:gamma_1=gamma_2", "1t"] = p_value
  
  # H_0: t=0
  F_obs = (dim(df_country)[1]-6)*(SSR0 - SSR1)/SSR1
  
  p_value = mean(F_obs <= F_s[country, ])
  
  results[[country]]["p:t=0", "1t"] = F_obs
  
  
  
  #### 1t_wrch model ####
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t_wrch"]
  results[[country]]["pi_bar_1", "1t_wrch"] = pi_bar_hat
  pi_bar_hat = ((1+pi_bar_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  CI_lower = pi_bar_hats[country, "pi_bar_hat_lower_1t_wrch"]
  CI_upper = pi_bar_hats[country, "pi_bar_hat_upper_1t_wrch"]
  results[[country]]["pi_bar_1_CI_95", "1t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>% 
    mutate(
      reg2 = ifelse(lag_infl_qoq >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(lag_infl_qoq < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  results[[country]]["n1_share", "1t_wrch"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "1t_wrch"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "1t_wrch"] = individuals * log(SSR) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "1t_wrch"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_1t_wrch = mean(cpi_country$infl_qoq[cpi_country$infl_qoq < pi_bar_hat], na.rm = TRUE)
  m_infl2_1t_wrch = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar_hat], na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[4]*m_infl1_1t_wrch)/(beta_sub[1]+beta_sub[3]*m_infl1_1t_wrch)
  se_gamma_1 = deltamethod(~ (x2+x4*m_infl1_1t_wrch)/(x1+x3*m_infl1_1t_wrch), beta_sub, V_sub)
  
  results[[country]]["gamma_1", "1t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "1t_wrch"] = se_gamma_1
  
  # gamma 2
  vars = c(reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2= (beta_sub[2]+beta_sub[4]*m_infl2_1t_wrch)/(beta_sub[1]+beta_sub[3]*m_infl2_1t_wrch)
  se_gamma_2 = deltamethod(~ (x2+x4*m_infl2_1t_wrch)/(x1+x3*m_infl2_1t_wrch), beta_sub, V_sub)
  
  results[[country]]["gamma_2", "1t_wrch"] = gamma_2
  results[[country]]["SE_gamma_2", "1t_wrch"] = se_gamma_2
  
  # beta 3&4
  results[[country]]["beta_3", "1t_wrch"] = beta_sub[3]
  results[[country]]["SE_beta_3", "1t_wrch"] = sqrt(V_sub[3,3])
  
  results[[country]]["beta_4", "1t_wrch"] = beta_sub[4]
  results[[country]]["SE_beta_4", "1t_wrch"] = sqrt(V_sub[4,4])
  
  # H_0: gamma 1 = gamma 2
  vars = c(reg1_vars, reg2_vars, interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = gamma_2 - gamma_1
  se_H = deltamethod(~ (x4+x6*m_infl2_1t_wrch)/(x3+x5*m_infl2_1t_wrch) - (x2+x6*m_infl1_1t_wrch)/(x1+x5*m_infl1_1t_wrch), beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[country]]["p:gamma_1=gamma_2", "1t_wrch"] = p_value
  
  
  
  
  ##########################
  ### 2 thresholds model ###
  ##########################
  
  #### 2t ####
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t"]
  results[[country]]["pi_bar_1", "2t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t"] = pi_bar2_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  CI_lower = pi_bar_hats[country, "pi_bar1_hat_lower_2t"]
  CI_upper = pi_bar_hats[country, "pi_bar1_hat_upper_2t"]
  results[[country]]["pi_bar_1_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = pi_bar_hats[country, "pi_bar2_hat_lower_2t"]
  CI_upper = pi_bar_hats[country, "pi_bar2_hat_upper_2t"]
  results[[country]]["pi_bar_2_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(lag_infl_qoq >= pi_bar2_hat, 1, 0),
      reg2 = ifelse(lag_infl_qoq >= pi_bar1_hat & lag_infl_qoq < pi_bar2_hat, 1, 0), 
      reg1 = ifelse(lag_infl_qoq < pi_bar1_hat, 1, 0), 
      
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  results[[country]]["n1_share", "2t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "2t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "2t"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  
  
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "2t"] = individuals * log(SSR) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "2t"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_1", "2t"] = gamma_1
  results[[country]]["SE_gamma_1", "2t"] = se_gamma_1
  
  # gamma 2
  vars = reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_2", "2t"] = gamma_2
  results[[country]]["SE_gamma_2", "2t"] = se_gamma_2
  
  # gamma 3
  vars = reg3_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_3 = beta_sub[2]/beta_sub[1]
  se_gamma_3 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_3", "2t"] = gamma_3
  results[[country]]["SE_gamma_3", "2t"] = se_gamma_3
  
  # H_0: gamma 1 = gamma 2 = gamma 3
  vars = c(reg1_vars, reg2_vars, reg3_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = c(gamma_2 - gamma_1, gamma_3 - gamma_2)
  V_H <- deltamethod(
    list(
      ~ x4/x3 - x2/x1,
      ~ x6/x5 - x4/x3
    ),
    beta_sub,
    V_sub,
    ses = FALSE
  )
  W = t(H) %*% solve(V_H) %*% H
  p_value = 1 - pchisq(W, df = 2)
  
  results[[country]]["p:gamma_1=gamma_2=gamma_3", "2t"] = p_value
  
  
  
  #### 2t_wrch model ####
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t_wrch"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t_wrch"]
  results[[country]]["pi_bar_1", "2t_wrch"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t_wrch"] = pi_bar2_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  CI_lower = pi_bar_hats[country, "pi_bar1_hat_lower_2t_wrch"]
  CI_upper = pi_bar_hats[country, "pi_bar1_hat_upper_2t_wrch"]
  results[[country]]["pi_bar_1_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = pi_bar_hats[country, "pi_bar2_hat_lower_2t_wrch"]
  CI_upper = pi_bar_hats[country, "pi_bar2_hat_upper_2t_wrch"]
  results[[country]]["pi_bar_2_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(lag_infl_qoq >= pi_bar2_hat, 1, 0),
      reg2 = ifelse(lag_infl_qoq >= pi_bar1_hat & lag_infl_qoq < pi_bar2_hat, 1, 0), 
      reg1 = ifelse(lag_infl_qoq < pi_bar1_hat, 1, 0), 
      
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  results[[country]]["n1_share", "2t_wrch"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "2t_wrch"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "2t_wrch"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  
  m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
            reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt/sum(df_country_extension$wgt) * resid(m)^2)
  
  results[[country]]["BIC", "2t_wrch"] = individuals * log(SSR) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "2t_wrch"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_2t_wrch = mean(cpi_country$infl_qoq[cpi_country$infl_qoq < pi_bar1_hat], na.rm = TRUE)
  m_infl2_2t_wrch = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar1_hat & cpi_country$infl_qoq < pi_bar2_hat], na.rm = TRUE)
  m_infl3_2t_wrch = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat], na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[4]*m_infl1_2t_wrch)/(beta_sub[1]+beta_sub[3]*m_infl1_2t_wrch)
  se_gamma_1 = deltamethod(~ (x2+x4*m_infl1_2t_wrch)/(x1+x3*m_infl1_2t_wrch), beta_sub, V_sub)
  
  results[[country]]["gamma_1", "2t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "2t_wrch"] = se_gamma_1
  
  # gamma 2
  vars = c(reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = (beta_sub[2]+beta_sub[4]*m_infl2_2t_wrch)/(beta_sub[1]+beta_sub[3]*m_infl2_2t_wrch)
  se_gamma_2 = deltamethod(~ (x2+x4*m_infl2_2t_wrch)/(x1+x3*m_infl2_2t_wrch), beta_sub, V_sub)
  
  results[[country]]["gamma_2", "2t_wrch"] = gamma_2
  results[[country]]["SE_gamma_2", "2t_wrch"] = se_gamma_2
  
  # gamma 3
  vars = c(reg3_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_3 = (beta_sub[2]+beta_sub[4]*m_infl3_2t_wrch)/(beta_sub[1]+beta_sub[3]*m_infl3_2t_wrch)
  se_gamma_3 = deltamethod(~ (x2+x4*m_infl3_2t_wrch)/(x1+x3*m_infl3_2t_wrch), beta_sub, V_sub)
  
  results[[country]]["gamma_3", "2t_wrch"] = gamma_3
  results[[country]]["SE_gamma_3", "2t_wrch"] = se_gamma_3
  
  # beta 3&4
  results[[country]]["beta_3", "2t_wrch"] = beta_sub[3]
  results[[country]]["SE_beta_3", "2t_wrch"] = sqrt(V_sub[3,3])
  
  results[[country]]["beta_4", "2t_wrch"] = beta_sub[4]
  results[[country]]["SE_beta_4", "2t_wrch"] = sqrt(V_sub[4,4])
  
  # H_0: gamma 1 = gamma 2 = gamma 3
  vars = c(reg1_vars, reg2_vars, reg3_vars, interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = c(gamma_2 - gamma_1, gamma_3 - gamma_2)
  V_H <- deltamethod(
    list(
      ~ (x4+x8*m_infl2_2t_wrch)/(x3+x7*m_infl2_2t_wrch) - (x2+x8*m_infl1_2t_wrch)/(x1+x7*m_infl1_2t_wrch),
      ~ (x6+x8*m_infl3_2t_wrch)/(x5+x7*m_infl3_2t_wrch) - (x4+x8*m_infl2_2t_wrch)/(x3+x7*m_infl2_2t_wrch)
    ),
    beta_sub,
    V_sub,
    ses = FALSE
  )
  W = t(H) %*% solve(V_H) %*% H
  p_value = 1 - pchisq(W, df = 2)
  
  results[[country]]["p:gamma_1=gamma_2=gamma_3", "2t_wrch"] = p_value
  
  
  # determine best model based on BIC
  best_model <- which(results[["DE"]]["BIC",] == min(results[["DE"]]["BIC",]))
  results[[country]]["best_model", best_model] = "X"
  
  
  # round values (not so straight forward because the threshold intervals are non-numeric)
  mat = results[[country]]
  
  is_num =
    apply(mat, c(1,2), function(x) !is.na(suppressWarnings(as.numeric(x))))
  
  mat[is_num] = round(as.numeric(mat[is_num]), 3)
  
  results[[country]] = mat
}

write.xlsx(results,
           rowNames = TRUE,
           file = path_result_table,
           overwrite = TRUE)


