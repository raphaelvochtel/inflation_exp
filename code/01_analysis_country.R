source(paste0(my_dir,'/code/00_setup.R') )

output_path = file.path(base_output_path, paste0("countries"))
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))

countries = slct_sample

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
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  lowest_index <- NA
  highest_index <- NA

  for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p1 <- mean(df_country$lag_infl_qoq < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in 1:length(pi_bars)) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[length(pi_bars) + 1 - i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p2 <- mean(df_country$lag_infl_qoq >= pi_bar_0, na.rm = TRUE)
    
    if (p2 >= minimum_share_in_reg) {
      highest_index <- length(pi_bars) + 1 - i
      break
    }
  }
  
  
  SSRs_1t = rep(Inf, length(pi_bars))
  SSRs_1t_wrch = rep(Inf, length(pi_bars))
  
  for (i in 1:length(pi_bars)) {
    if (i < lowest_index | i > highest_index) next
    
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    df_country_extension <- df_country %>% 
      mutate( 
        reg2 = ifelse(lag_infl_qoq >= pi_bar_0, 1, 0), 
        reg1 = ifelse(lag_infl_qoq < pi_bar_0, 1, 0), 
        
        reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
        reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
        
        reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
        reg1_FE_past_q_pf = FE_past_q_pf * reg1
      )
    
    # 1t
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
            data = df_country_extension, weights = wgt)
    
    SSRs_1t[i] = sum(resid(m)^2)
    
    # 1t_wrch
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
              lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
            data = df_country_extension, weights = wgt)
    
    SSRs_1t_wrch[i] = sum(resid(m)^2)
    
    
    print(paste(pi_bars[i], " completed"))
  }
  
  # 1t
  SSR_min = min(SSRs_1t)
  
  mins = which(SSRs_1t == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]

  pi_bar_hats_1t[country, "pi_bar_hat_1t"] = pi_bar_hat
  
  sigma_hat_sq = SSR_min/dim(df_country)[1]
  LR = (SSRs_1t - SSR_min)/sigma_hat_sq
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
  
  sigma_hat_sq = SSR_min/dim(df_country)[1]
  LR = (SSRs_1t_wrch - SSR_min)/sigma_hat_sq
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
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  lowest_index <- NA
  highest_index <- NA
  
  for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p1 <- mean(df_country$lag_infl_qoq < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in 1:length(pi_bars)) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[length(pi_bars) + 1 - i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p2 <- mean(df_country$lag_infl_qoq >= pi_bar_0, na.rm = TRUE)
    
    if (p2 >= minimum_share_in_reg) {
      highest_index <- length(pi_bars) + 1 - i
      break
    }
  }
  
  
  SSRs_2t = matrix(Inf, length(pi_bars), length(pi_bars))
  SSRs_2t_wrch = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for(i in 1:(length(pi_bars)-1)){
    if (i < lowest_index | i > highest_index) next
    
    for(j in (i+1):length(pi_bars)){
      if (j < lowest_index | j > highest_index) next
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]
      pi_bar1_0 = ((1+pi_bar1_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      pi_bar2_0 = ((1+pi_bar2_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      
      
      df_country_extension <- df_country %>% 
        mutate(
          reg3 = ifelse(lag_infl_qoq >= pi_bar2_0, 1, 0),
          reg2 = ifelse(lag_infl_qoq >= pi_bar1_0 & lag_infl_qoq < pi_bar2_0, 1, 0), 
          reg1 = ifelse(lag_infl_qoq < pi_bar1_0, 1, 0), 
          
          reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
          reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
          reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
          
          reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
          reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
          reg1_FE_past_q_pf = FE_past_q_pf * reg1
        )
      
      p2 <- mean(df_country_extension$reg2, na.rm = TRUE)

      if (p2 < minimum_share_in_reg) next
      
      # 2t
      m <- lm(exp_infl_1q_pf ~ 0 + 
                reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
              data = df_country_extension, weights = wgt)
      
      SSR = sum(resid(m)^2)
      
      SSRs_2t[i,j] = SSR
      
      # 2t_wrch
      m <- lm(exp_infl_1q_pf ~ 0 + 
                reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
                reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
                lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
              data = df_country_extension, weights = wgt)
      
      SSR = sum(resid(m)^2)
      
      SSRs_2t_wrch[i,j] = SSR
      
      print(paste(pi_bars[i], pi_bars[j], " completed"))
    }
  }
  
  # 2t
  SSR_min = min(SSRs_2t)
  
  mins = which(SSRs_2t == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t"] = pi_bar2_hat
  
  sigma_hat_sq = SSR_min/dim(df_country)[1]
  LR = (SSRs_2t - SSR_min)/sigma_hat_sq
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
  
  sigma_hat_sq = SSR_min/dim(df_country)[1]
  LR = (SSRs_2t_wrch - SSR_min)/sigma_hat_sq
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
  results[[country]] <- matrix(NA, 23, 6)
  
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
    "individuals", "BIC", "SSR"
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
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  n_total <- nrow(df_country)
  individuals <- length(unique(df_country$a0010))
  
  results[[country]]["n_obs", ] <- n_total
  results[[country]]["individuals", ] <- individuals
  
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
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "0t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "0t"] = sum(resid(m)^2)
  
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
  m <- lm(exp_infl_1q_pf ~ 0 + reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "0t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "0t_wrch"] = sum(resid(m)^2)
  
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

  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)

  results[[country]]["BIC", "1t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t"] = sum(resid(m)^2)
  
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
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "1t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t_wrch"] = sum(resid(m)^2)
  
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
  
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "2t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t"] = sum(resid(m)^2)
  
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
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "2t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t_wrch"] = sum(resid(m)^2)
  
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
  
  
  
  mat = results[[country]]
  
  is_num =
    apply(mat, c(1,2), function(x) !is.na(suppressWarnings(as.numeric(x))))
  
  mat[is_num] = round(as.numeric(mat[is_num]), 3)
  
  results[[country]] = mat
}

write.xlsx(results,
           rowNames = TRUE,
           file = file.path(output_path,"estimation_results.xlsx"),
           overwrite = TRUE)

