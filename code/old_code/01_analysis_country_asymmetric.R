
output_path = file.path(base_output_path, paste0("countries/asymmetric"))
graphics_path = file.path(output_path, paste0("graphics"))
path_t = file.path(output_path, paste0("pi_bar_hats.csv"))
path_feasible = file.path(output_path, paste0("feasible_t.csv"))
path_F = file.path(output_path, paste0("bootstrap_F.csv"))
path_F_wrch = file.path(output_path, paste0("bootstrap_F_wrch.csv"))
path_result_table = file.path(output_path, paste0("results_table.xlsx"))

countries = slct_sample

##########################################
#### find feasible thresholds (combs) ####
##########################################

feasible_t = matrix(0, length(countries), 4)
rownames(feasible_t) = countries
colnames(feasible_t) = c("lowest_index1", "highest_index1",
                         "lowest_index2", "highest_index2")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  cpi_country_q <- cpi_data_q %>%
    filter(
      a0020 == country
    )
  
  cpi_country_y <- cpi_data_y %>%
    filter(
      a0020 == country
    )
  
  cutoff = cpi_country_y$a0030[cpi_country_y$infl_tm1 == max(cpi_country_y$infl_tm1)]
  
  for (r in 1:2) {
    if (r == 1) {
      range = 1:cutoff
    } else {
      range = (cutoff+1):max(df_country$a0030)
    }
    
    df_country_extension <- df_country %>% filter(a0030 %in% range)
    cpi_country_extension <- cpi_country_q %>% filter(a0030 %in% range)

    # 1t
    lowest_index <- NA
    highest_index <- NA
    
    for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
      pi_bar_0 = pi_bars[i]
      pi_bar_0 = bring_to_qoq(pi_bar_0)
      
      p1 <- mean(df_country_extension$infl_tm1 < pi_bar_0, na.rm = TRUE)
      p2 <- mean(cpi_country_extension$infl_tm1 < pi_bar_0, na.rm = TRUE)
      
      if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
        lowest_index <- i
        break
      }
    }
    
    for (i in length(pi_bars):1) { # check which is the highest possible threshold
      pi_bar_0 = pi_bars[i]
      pi_bar_0 = bring_to_qoq(pi_bar_0)
      
      p1 <- mean(df_country_extension$infl_tm1 >= pi_bar_0, na.rm = TRUE)
      p2 <- mean(cpi_country_extension$infl_tm1 >= pi_bar_0, na.rm = TRUE)
      
      if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
        highest_index <- i
        break
      }
    }
    
    feasible_t[country, paste0("lowest_index", r)] = lowest_index
    feasible_t[country, paste0("highest_index", r)] = highest_index
  }

}

write.csv(feasible_t, file = path_feasible, row.names = TRUE )


###########################
#### threshold testing ####
###########################


#### test for the 2 optimal attention thresholds ####
pi_bar_hats = matrix(0, length(countries), 12)
rownames(pi_bar_hats) = countries
colnames(pi_bar_hats) = c("pi_bar_up_hat_lower", "pi_bar_up_hat", "pi_bar_up_hat_upper",
                          "pi_bar_down_hat_lower", "pi_bar_down_hat", "pi_bar_down_hat_upper",
                          "pi_bar_up_hat_lower_wrch", "pi_bar_up_hat_wrch", "pi_bar_up_hat_upper_wrch",
                          "pi_bar_down_hat_lower_wrch", "pi_bar_down_hat_wrch", "pi_bar_down_hat_upper_wrch")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  cpi_country_y <- cpi_data_y %>%
    filter(
      a0020 == country
    )
  
  slct_cutoff = cpi_country_y$a0030[cpi_country_y$infl_tm1 == max(cpi_country_y$infl_tm1)]
  
  # apply grid search
  results <- find_ts(df_country, mode = "both", cutoff = slct_cutoff)
  SSRs <- results[[1]]
  SSRs_wrch <- results[[2]]
  
  
  # 1t
  SSR_min = min(SSRs)
  
  mins = which(SSRs == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_up_hat = pi_bars[mins[median_min,1]]
  pi_bar_down_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats[country, "pi_bar_up_hat"] = pi_bar_up_hat
  pi_bar_hats[country, "pi_bar_down_hat"] = pi_bar_down_hat
  
  LR = dim(df_country)[1]*(SSRs - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats[country, "pi_bar_up_hat_lower"] = min(CI1)
  pi_bar_hats[country, "pi_bar_down_hat_lower"] = min(CI2)
  
  pi_bar_hats[country, "pi_bar_up_hat_upper"] = max(CI1)
  pi_bar_hats[country, "pi_bar_down_hat_upper"] = max(CI2)
  
  
  # 1t_wrch
  SSR_min = min(SSRs_wrch)

  mins = which(SSRs_wrch == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)

  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]

  pi_bar_hats[country, "pi_bar_up_hat_wrch"] = pi_bar_up_hat
  pi_bar_hats[country, "pi_bar_down_hat_wrch"] = pi_bar_down_hat

  LR = dim(df_country)[1]*(SSRs_wrch - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]

  pi_bar_hats[country, "pi_bar_up_hat_lower_wrch"] = min(CI1)
  pi_bar_hats[country, "pi_bar_down_hat_lower_wrch"] = min(CI2)

  pi_bar_hats[country, "pi_bar_up_hat_upper_wrch"] = max(CI1)
  pi_bar_hats[country, "pi_bar_down_hat_upper_wrch"] = max(CI2)

}

pi_bar_hats
write.csv(pi_bar_hats, file = path_t, row.names = TRUE )



############################################
#### model testing for given thresholds ####
############################################

# given the "optimal thresholds", investigate which models perform best
# (constant attention, smooth change, thresholds w/wo within regime change)

pi_bar_hats = read.csv(path_t)[,2:13]
rownames(pi_bar_hats) = countries
pi_bar_hats

up_reg1_vars = c("up_reg1_lag_exp_infl_dm", "up_reg1_FE_tm1_dm")
up_reg2_vars = c("up_reg2_lag_exp_infl_dm", "up_reg2_FE_tm1_dm")
down_reg1_vars = c("down_reg1_lag_exp_infl_dm", "down_reg1_FE_tm1_dm")
down_reg2_vars = c("down_reg2_lag_exp_infl_dm", "down_reg2_FE_tm1_dm")
interaction_vars = c("infl_tm1_X_FE_tm1_dm")


results <- list()

for (country in countries) {
  # setup result table
  results[[country]] <- matrix(NA, 27, 4)
  
  rownames(results[[country]]) <- c(
    "pi_bar_up", "pi_bar_up_CI_95", 
    "pi_bar_down", "pi_bar_down_CI_95",
    # "p:pi_bar_up=pi_bar_down",
    "gamma_up_1", "SE_gamma_up_1",
    "gamma_up_2", "SE_gamma_up_2",
    "gamma_down_1", "SE_gamma_down_1",
    "gamma_down_2", "SE_gamma_down_2",
    "p:gamma_up_1=gamma_up_2", "p:gamma_down_1=gamma_down_2",
    "individuals",
    "n_obs","n_up_1_share","n_up_2_share","n_down_1_share", "n_down_2_share",
    "T_obs", "T_up_1_share", "T_up_2_share", "T_down_1_share", "T_down_2_share",
    "BIC", "SSR"
  )
  
  colnames(results[[country]]) <- c(
    "0t", "0t_wrch", "1t", "1t_wrch"
  )
  
  # define the datasets
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  n_total <- nrow(df_country)
  individuals <- length(unique(df_country$a0010))
  T_total <- length(unique(df_country$a0030))
  
  results[[country]]["individuals", ] <- individuals
  results[[country]]["n_obs", ] <- n_total
  results[[country]]["T_obs", ] <- T_total
  
  
  
  cpi_country_q <- cpi_data_q %>%
    filter(
      a0020 == country
    )
  
  cpi_country_y <- cpi_data_y %>%
    filter(
      a0020 == country
    )
  
  cutoff = cpi_country_y$a0030[cpi_country_y$infl_tm1 == max(cpi_country_y$infl_tm1)]
  
  range1 = 1:cutoff
  range2 = (cutoff+1):max(df_country$a0030)
  
  
  ##########################
  ### 0 threshold models ###
  ##########################
  
  df_country_extension <- df_country %>%
    mutate(
      up = ifelse(a0030 %in% range1, 1, 0),
      down = ifelse(a0030 %in% range2, 1, 0),
      
      up_reg1 =  up, 

      up_reg1_lag_exp_infl_dm = lag_exp_infl_dm * up_reg1, 

      up_reg1_FE_tm1_dm = FE_tm1_dm * up_reg1,

      
      down_reg1 = down, 

      down_reg1_lag_exp_infl_dm = lag_exp_infl_dm * down_reg1, 

      down_reg1_FE_tm1_dm = FE_tm1_dm * down_reg1,
    )
  
  results[[country]]["n_up_1_share", "1t"] <- mean(df_country_extension$up_reg1, na.rm = TRUE)
  results[[country]]["n_down_1_share", "1t"] <- mean(df_country_extension$down_reg1, na.rm = TRUE)

  results[[country]]["T_up_1_share", "1t"] <- mean(cpi_country_q$a0030 %in% range1, na.rm = TRUE)
  results[[country]]["T_down_1_share", "1t"] <- mean(cpi_country_q$a0030 %in% range2, na.rm = TRUE)

  
  #### 0t model ####
  m = lm(exp_infl_dm ~ 0 +
           up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm +
           down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm, 
         data = df_country_extension, weights = wgt)
  
  SSR0 = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "0t"] = n_total * log(SSR0/n_total) +  length(m$coefficients)*log(n_total)
  results[[country]]["SSR", "0t"] = SSR0
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma up 1
  vars = up_reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_1", "0t"] = gamma_1
  results[[country]]["SE_gamma_up_1", "0t"] = se_gamma_1
  
  # gamma up 1
  vars = down_reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_1", "0t"] = gamma_1
  results[[country]]["SE_gamma_down_1", "0t"] = se_gamma_1
  
  
  #### 0t_wrch model ####
  m <- lm(exp_infl_dm ~ 0 +
            up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm +
            down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm +
            infl_tm1_X_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  SSR0_wrch = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "0t_wrch"] = n_total * log(SSR0_wrch/n_total) +  length(m$coefficients)*log(n_total)
  results[[country]]["SSR", "0t_wrch"] = SSR0_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl_up = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range1], na.rm = TRUE)
  m_infl_down = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range2], na.rm = TRUE)
  
  # gamma up 1
  vars = c(up_reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl_up)/(beta_sub[1])
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl_up)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_1", "0t_wrch"] = gamma_1
  results[[country]]["SE_gamma_up_1", "0t_wrch"] = se_gamma_1
  
  
  # gamma down 1
  vars = c(down_reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl_down)/(beta_sub[1])
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl_down)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_1", "0t_wrch"] = gamma_1
  results[[country]]["SE_gamma_down_1", "0t_wrch"] = se_gamma_1
  
  
  
  #########################
  ### 1 threshold model ###
  #########################
  
  #### 1t model ####
  pi_bar_up_hat = pi_bar_hats[country, "pi_bar_up_hat"]
  pi_bar_down_hat = pi_bar_hats[country, "pi_bar_down_hat"]
  results[[country]]["pi_bar_up", "1t"] = pi_bar_up_hat
  results[[country]]["pi_bar_down", "1t"] = pi_bar_down_hat
  pi_bar_up_hat = bring_to_qoq(pi_bar_up_hat)
  pi_bar_down_hat = bring_to_qoq(pi_bar_down_hat)
  
  CI_lower = round(pi_bar_hats[country, "pi_bar_up_hat_lower"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_up_hat_upper"],1)
  results[[country]]["pi_bar_up_CI_95", "1t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[country, "pi_bar_down_hat_lower"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_down_hat_upper"],1)
  results[[country]]["pi_bar_down_CI_95", "1t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  
  df_country_extension <- df_country %>%
    mutate(
      up = ifelse(a0030 %in% range1, 1, 0),
      down = ifelse(a0030 %in% range2, 1, 0),
      
      up_reg1 = ifelse(infl_tm1 < pi_bar_up_hat, 1, 0) * up, 
      up_reg2 = ifelse(infl_tm1 >= pi_bar_up_hat, 1, 0) * up, 
      
      up_reg1_lag_exp_infl_dm = lag_exp_infl_dm * up_reg1, 
      up_reg2_lag_exp_infl_dm = lag_exp_infl_dm * up_reg2, 
      
      up_reg1_FE_tm1_dm = FE_tm1_dm * up_reg1,
      up_reg2_FE_tm1_dm = FE_tm1_dm * up_reg2, 
      
      
      down_reg1 = ifelse(infl_tm1 < pi_bar_down_hat, 1, 0) * down, 
      down_reg2 = ifelse(infl_tm1 >= pi_bar_down_hat, 1, 0) * down, 
      
      down_reg1_lag_exp_infl_dm = lag_exp_infl_dm * down_reg1, 
      down_reg2_lag_exp_infl_dm = lag_exp_infl_dm * down_reg2, 
      
      down_reg1_FE_tm1_dm = FE_tm1_dm * down_reg1,
      down_reg2_FE_tm1_dm = FE_tm1_dm * down_reg2,
    )
  
  results[[country]]["n_up_1_share", "1t"] <- mean(df_country_extension$up_reg1, na.rm = TRUE)
  results[[country]]["n_up_2_share", "1t"] <- mean(df_country_extension$up_reg2, na.rm = TRUE)
  results[[country]]["n_down_1_share", "1t"] <- mean(df_country_extension$down_reg1, na.rm = TRUE)
  results[[country]]["n_down_2_share", "1t"] <- mean(df_country_extension$down_reg2, na.rm = TRUE)
  
  results[[country]]["T_up_1_share", "1t"] <- mean(cpi_country_q$infl_tm1 < pi_bar_up_hat & cpi_country_q$a0030 %in% range1, na.rm = TRUE)
  results[[country]]["T_up_2_share", "1t"] <- mean(cpi_country_q$infl_tm1 >= pi_bar_up_hat & cpi_country_q$a0030 %in% range1, na.rm = TRUE)
  results[[country]]["T_down_1_share", "1t"] <- mean(cpi_country_q$infl_tm1 < pi_bar_down_hat & cpi_country_q$a0030 %in% range2, na.rm = TRUE)
  results[[country]]["T_down_2_share", "1t"] <- mean(cpi_country_q$infl_tm1 >= pi_bar_down_hat & cpi_country_q$a0030 %in% range2, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm + 
            up_reg2_lag_exp_infl_dm + up_reg2_FE_tm1_dm + 
            down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm + 
            down_reg2_lag_exp_infl_dm + down_reg2_FE_tm1_dm,
          data = df_country_extension, weights = wgt)
  
  SSR1 = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "1t"] = n_total * log(SSR1/n_total) +  length(m$coefficients)*log(n_total)
  results[[country]]["SSR", "1t"] = SSR1
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma up 1
  vars = up_reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_1", "1t"] = gamma_1
  results[[country]]["SE_gamma_up_1", "1t"] = se_gamma_1
  
  # gamma up 2
  vars = up_reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_2", "1t"] = gamma_2
  results[[country]]["SE_gamma_up_2", "1t"] = se_gamma_2
  
  # gamma down 1
  vars = down_reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_1", "1t"] = gamma_1
  results[[country]]["SE_gamma_down_1", "1t"] = se_gamma_1
  
  # gamma down 2
  vars = down_reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_2", "1t"] = gamma_2
  results[[country]]["SE_gamma_down_2", "1t"] = se_gamma_2
  
  
  
  #### 1t_wrch model ####
  pi_bar_up_hat = pi_bar_hats[country, "pi_bar_up_hat_wrch"]
  pi_bar_down_hat = pi_bar_hats[country, "pi_bar_down_hat_wrch"]
  results[[country]]["pi_bar_up", "1t_wrch"] = pi_bar_up_hat
  results[[country]]["pi_bar_down", "1t_wrch"] = pi_bar_down_hat
  pi_bar_up_hat = bring_to_qoq(pi_bar_up_hat)
  pi_bar_down_hat = bring_to_qoq(pi_bar_down_hat)
  
  CI_lower = round(pi_bar_hats[country, "pi_bar_up_hat_lower_wrch"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_up_hat_upper_wrch"],1)
  results[[country]]["pi_bar_up_CI_95", "1t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[country, "pi_bar_down_hat_lower_wrch"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_down_hat_upper_wrch"],1)
  results[[country]]["pi_bar_down_CI_95", "1t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  
  df_country_extension <- df_country %>%
    mutate(
      up = ifelse(a0030 %in% range1, 1, 0),
      down = ifelse(a0030 %in% range2, 1, 0),
      
      up_reg1 = ifelse(infl_tm1 < pi_bar_up_hat, 1, 0) * up, 
      up_reg2 = ifelse(infl_tm1 >= pi_bar_up_hat, 1, 0) * up, 
      
      up_reg1_lag_exp_infl_dm = lag_exp_infl_dm * up_reg1, 
      up_reg2_lag_exp_infl_dm = lag_exp_infl_dm * up_reg2, 
      
      up_reg1_FE_tm1_dm = FE_tm1_dm * up_reg1,
      up_reg2_FE_tm1_dm = FE_tm1_dm * up_reg2, 
      
      
      down_reg1 = ifelse(infl_tm1 < pi_bar_down_hat, 1, 0) * down, 
      down_reg2 = ifelse(infl_tm1 >= pi_bar_down_hat, 1, 0) * down, 
      
      down_reg1_lag_exp_infl_dm = lag_exp_infl_dm * down_reg1, 
      down_reg2_lag_exp_infl_dm = lag_exp_infl_dm * down_reg2, 
      
      down_reg1_FE_tm1_dm = FE_tm1_dm * down_reg1,
      down_reg2_FE_tm1_dm = FE_tm1_dm * down_reg2,
    )
  
  results[[country]]["n_up_1_share", "1t_wrch"] <- mean(df_country_extension$up_reg1, na.rm = TRUE)
  results[[country]]["n_up_2_share", "1t_wrch"] <- mean(df_country_extension$up_reg2, na.rm = TRUE)
  results[[country]]["n_down_1_share", "1t_wrch"] <- mean(df_country_extension$down_reg1, na.rm = TRUE)
  results[[country]]["n_down_2_share", "1t_wrch"] <- mean(df_country_extension$down_reg2, na.rm = TRUE)
  
  results[[country]]["T_up_1_share", "1t_wrch"] <- mean(cpi_country_q$infl_tm1 < pi_bar_up_hat & cpi_country_q$a0030 %in% range1, na.rm = TRUE)
  results[[country]]["T_up_2_share", "1t_wrch"] <- mean(cpi_country_q$infl_tm1 >= pi_bar_up_hat & cpi_country_q$a0030 %in% range1, na.rm = TRUE)
  results[[country]]["T_down_1_share", "1t_wrch"] <- mean(cpi_country_q$infl_tm1 < pi_bar_down_hat & cpi_country_q$a0030 %in% range2, na.rm = TRUE)
  results[[country]]["T_down_2_share", "1t_wrch"] <- mean(cpi_country_q$infl_tm1 >= pi_bar_down_hat & cpi_country_q$a0030 %in% range2, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm + 
            up_reg2_lag_exp_infl_dm + up_reg2_FE_tm1_dm + 
            down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm + 
            down_reg2_lag_exp_infl_dm + down_reg2_FE_tm1_dm +
            infl_tm1_X_FE_tm1_dm,
          data = df_country_extension, weights = wgt)
  
  SSR1_wrch = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "1t_wrch"] = n_total * log(SSR1_wrch/n_total) +  length(m$coefficients)*log(n_total)
  results[[country]]["SSR", "1t_wrch"] = SSR1_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl_up_1 = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range1 & cpi_country_q$infl_tm1 < pi_bar_up_hat], na.rm = TRUE)
  m_infl_down_1 = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range2 & cpi_country_q$infl_tm1 < pi_bar_down_hat], na.rm = TRUE)
  m_infl_up_2 = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range1 & cpi_country_q$infl_tm1 >= pi_bar_up_hat], na.rm = TRUE)
  m_infl_down_2 = mean(cpi_country_q$infl_tm1[cpi_country_q$a0030 %in% range2 & cpi_country_q$infl_tm1 >= pi_bar_down_hat], na.rm = TRUE)
  
  # gamma up 1
  vars = c(up_reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl_up_1)/(beta_sub[1])
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl_up_1)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_1", "1t_wrch"] = gamma_1
  results[[country]]["SE_gamma_up_1", "1t_wrch"] = se_gamma_1
  
  # gamma up 2
  vars = c(up_reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = (beta_sub[2]+beta_sub[3]*m_infl_up_2)/(beta_sub[1])
  se_gamma_2 = deltamethod(~ (x2+x3*m_infl_up_2)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_up_2", "1t_wrch"] = gamma_2
  results[[country]]["SE_gamma_up_2", "1t_wrch"] = se_gamma_2
  
  
  # gamma down 1
  vars = c(down_reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl_down_1)/(beta_sub[1])
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl_down_1)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_1", "1t_wrch"] = gamma_1
  results[[country]]["SE_gamma_down_1", "1t_wrch"] = se_gamma_1
  
  # gamma down 2
  vars = c(down_reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = (beta_sub[2]+beta_sub[3]*m_infl_down_2)/(beta_sub[1])
  se_gamma_2 = deltamethod(~ (x2+x3*m_infl_down_2)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_down_2", "1t_wrch"] = gamma_2
  results[[country]]["SE_gamma_down_2", "1t_wrch"] = se_gamma_2
  
  
  
  
  # round values (not so straight forward because the threshold intervals are non-numeric)
  mat = results[[country]]
  
  is_num =
    apply(mat, c(1,2), function(x) !is.na(suppressWarnings(as.numeric(x))))
  
  mat[is_num] = round(as.numeric(mat[is_num]), 4)
  
  results[[country]] = mat
}

write.xlsx(results,
           rowNames = TRUE,
           file = path_result_table,
           overwrite = TRUE)
