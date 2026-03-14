# socioeconomic dimensions
# gender
# age_g
# hh_inc_quint
# educ
# (emp_status)

source(paste0(my_dir,'/code/00_setup_data.R') )

output_path = file.path(base_output_path, paste0("genders"))

genders = c(1, 2)
gender_labels = c("male", "female")

###########################
#### threshold testing ####
###########################

# assuming attention changes only across thresholds what are those thresholds

minimum_share_in_reg = 0.15
pi_bars = seq(from = 0, to = 15, by = 0.1) # range of thresholds to test


#### test for 1 attention thresholds ####
pi_bar_hats_1t = matrix(0, length(genders), 1)
rownames(pi_bar_hats_1t) = gender_labels
colnames(pi_bar_hats_1t) = c("pi_bar_hat_1t")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      # exp_infl_1q_pf = exp_infl_1y_pf/4,
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  SSRs = rep(Inf, length(pi_bars))
  
  for (i in 1:length(pi_bars)) { # length(pi_bars) many iterations (for 0-15, 0.25 -> 61)
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    df_gender_extension <- df_gender %>% 
      mutate( 
        reg2 = ifelse(lag_infl_qoq >= pi_bar_0, 1, 0), 
        reg1 = ifelse(lag_infl_qoq < pi_bar_0, 1, 0), 
        
        reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
        reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
        
        reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
        reg1_FE_past_q_pf = FE_past_q_pf * reg1
      )
    
    non_NA <- complete.cases(
      df_gender_extension$exp_infl_1q_pf,
      df_gender_extension$lag_exp_infl_1q_pf,
      df_gender_extension$FE_past_q_pf
    )
    
    df_gender_extension <- df_gender_extension[non_NA,]
    
    n_total <- nrow(df_gender_extension)
    
    p1 <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
    p2 <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
    
    if (p1 < minimum_share_in_reg |
        p2 < minimum_share_in_reg) next
    
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
            data = df_gender_extension, weights = wgt)
    
    SSR = sum(resid(m)^2)
    
    SSRs[i] = SSR
    
    print(paste(pi_bars[i], " completed"))
  }
  
  SSR_min = min(SSRs)
  pi_bar_hat = pi_bars[which.min(SSRs)]
  
  pi_bar_hats_1t[gender, "pi_bar_hat_1t"] = pi_bar_hat
}

pi_bar_hats_1t
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
write.csv(pi_bar_hats_1t, file = path_1t, row.names = TRUE )



#### test for 2 attention thresholds ####
pi_bar_hats_2t = matrix(0, length(genders), 2)
rownames(pi_bar_hats_2t) = gender_labels
colnames(pi_bar_hats_2t) = c("pi_bar1_hat_2t", "pi_bar2_hat_2t")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      # exp_infl_1q_pf = exp_infl_1y_pf/4,       
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  SSRs = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for(i in 1:(length(pi_bars)-1)){ # length(pi_bars) over 2 many iterations (for 0-15, 0.25 -> 1830 iterations)
    for(j in (i+1):length(pi_bars)){
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]
      pi_bar1_0 = ((1+pi_bar1_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      pi_bar2_0 = ((1+pi_bar2_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      
      
      df_gender_extension <- df_gender %>% 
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
      
      non_NA <- complete.cases(
        df_gender_extension$exp_infl_1q_pf,
        df_gender_extension$lag_exp_infl_1q_pf,
        df_gender_extension$FE_past_q_pf
      )
      
      df_gender_extension <- df_gender_extension[non_NA,]
      
      n_total <- nrow(df_gender_extension)
      
      p1 <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
      p2 <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
      p3 <- sum(df_gender_extension$reg3, na.rm = TRUE) / n_total
      
      if (p1 < minimum_share_in_reg |
          p2 < minimum_share_in_reg |
          p3 < minimum_share_in_reg) next
      
      m <- lm(exp_infl_1q_pf ~ 0 + 
                reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
              data = df_gender_extension, weights = wgt)
      
      SSR = sum(resid(m)^2)
      
      SSRs[i,j] = SSR
      
      print(paste(pi_bars[i], pi_bars[j], " completed"))
    }
  }
  
  SSR_min = min(SSRs)
  pi_bar1_hat = pi_bars[which(SSRs == min(SSRs), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars[which(SSRs == min(SSRs), arr.ind = TRUE)[1,2]]
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[gender, "pi_bar2_hat_2t"] = pi_bar2_hat
  
}

pi_bar_hats_2t
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )



#### test for 3 attention thresholds ####
pi_bars_reduced = seq(from = 0, to = 15, by = 0.5) # range of thresholds to test
pi_bar_hats_3t = matrix(0, length(genders), 3)
rownames(pi_bar_hats_3t) = gender_labels
colnames(pi_bar_hats_3t) = c("pi_bar1_hat_t3", "pi_bar2_hat_t3", "pi_bar3_hat_t3")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      # exp_infl_1q_pf = exp_infl_1y_pf/4,
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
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
        pi_bar1_0 = ((1+pi_bar1_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
        pi_bar2_0 = ((1+pi_bar2_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
        pi_bar3_0 = ((1+pi_bar3_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
        
        df_gender_extension <- df_gender %>%
          mutate(
            reg4 = ifelse(lag_infl_qoq >= pi_bar3_0, 1, 0),
            reg3 = ifelse(lag_infl_qoq >= pi_bar2_0 & lag_infl_qoq < pi_bar3_0, 1, 0),
            reg2 = ifelse(lag_infl_qoq >= pi_bar1_0 & lag_infl_qoq < pi_bar2_0, 1, 0),
            reg1 = ifelse(lag_infl_qoq < pi_bar1_0, 1, 0),
            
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
          df_gender_extension$exp_infl_1q_pf,
          df_gender_extension$lag_exp_infl_1q_pf,
          df_gender_extension$FE_past_q_pf
        )
        
        df_gender_extension <- df_gender_extension[non_NA,]
        
        n_total <- nrow(df_gender_extension)
        
        p1 <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
        p2 <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
        p3 <- sum(df_gender_extension$reg3, na.rm = TRUE) / n_total
        p4 <- sum(df_gender_extension$reg4, na.rm = TRUE) / n_total
        
        if (p1 < minimum_share_in_reg |
            p2 < minimum_share_in_reg |
            p3 < minimum_share_in_reg |
            p4 < minimum_share_in_reg) next
        
        m <- lm(exp_infl_1q_pf ~ 0 +
                  reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf +
                  reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
                  reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
                  reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
                data = df_gender_extension, weights = wgt)
        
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
  
  pi_bar_hats_3t[gender, "pi_bar1_hat_3t"] = pi_bar1_hat
  pi_bar_hats_3t[gender, "pi_bar2_hat_3t"] = pi_bar2_hat
  pi_bar_hats_3t[gender, "pi_bar3_hat_3t"] = pi_bar3_hat
  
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
pi_bar_hats_3t = read.csv(path_3t)[,2:4]
pi_bar_hats = data.frame(cbind(pi_bar_hats_1t, pi_bar_hats_2t, pi_bar_hats_3t)[, 2:7])
rownames(pi_bar_hats) = gender_labels
pi_bar_hats

results <- list()

for (gender in genders) {
  results[[gender]] <- matrix(NA, 18, 8)
  
  rownames(results[[gender]]) <- c(
    "pi_bar_1","pi_bar_2","pi_bar_3",
    "beta_3", "beta_4",
    "gamma_1","gamma_2","gamma_3","gamma_4",
    "n_obs","n1_share","n2_share","n3_share","n4_share",
    "individuals","BIC", "BIC_indiv", "SSR"
  )
  
  colnames(results[[gender]]) <- c(
    "0t", "0t_smch", "1t", "1t_wrch", "2t", "2t_wrch", "3t", "3t_wrch"
  )
  
  df_gender <- df %>%
    filter(
      gender_var == gender
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      # exp_infl_1q_pf = exp_infl_1y_pf/4,
      exp_infl_1q_pf = ((1+exp_infl_1y_pf/100)^(1/4)-1) * 100,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf,
      
      lag_infl_qoq_X_FE_past_q_pf = lag_infl_qoq * FE_past_q_pf,
      
      lag_infl_qoq_X_lag_exp_infl_1q_pf = lag_infl_qoq * lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  ### 0 threshold models ###
  df_gender_extension <- df_gender
  
  non_NA <- complete.cases(
    df_gender_extension$exp_infl_1q_pf,
    df_gender_extension$lag_exp_infl_1q_pf,
    df_gender_extension$FE_past_q_pf
  )
  
  df_gender_extension <- df_gender_extension[non_NA,]
  
  n_total <- nrow(df_gender_extension)
  individuals <- length(unique(df_gender_extension$a0010))
  
  results[[gender]]["n_obs", c("0t","0t_smch")] <- n_total
  results[[gender]]["n1_share", c("0t","0t_smch")] <- 1
  results[[gender]]["individuals", c("0t","0t_smch")] <- individuals
  
  # 0t model
  m <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf, 
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "0t"] = BIC(m)
  results[[gender]]["BIC_indiv", "0t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "0t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[gender]]["gamma_1", "0t"] = beta["FE_past_q_pf"]/beta["lag_exp_infl_1q_pf"]
  
  # 0t_smch model
  m <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf + lag_infl_qoq_X_FE_past_q_pf, 
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "0t_smch"] = BIC(m)
  results[[gender]]["BIC_indiv", "0t_smch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "0t_smch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl = 
  
  results[[gender]]["gamma_1", "0t_smch"] = (beta["FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl)/beta["lag_exp_infl_1q_pf"]
  
  results[[gender]]["beta_3", "0t_smch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  
  
  
  ### 1 threshold model ###
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t"]
  results[[gender]]["pi_bar_1", c("1t", "1t_wrch")] = pi_bar_hat
  pi_bar_hat = ((1+pi_bar_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  df_gender_extension <- df_gender %>% 
    mutate( 
      reg2 = ifelse(lag_infl_qoq >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(lag_infl_qoq < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  non_NA <- complete.cases(
    df_gender_extension$exp_infl_1q_pf,
    df_gender_extension$lag_exp_infl_1q_pf,
    df_gender_extension$FE_past_q_pf
  )
  
  df_gender_extension <- df_gender_extension[non_NA,]
  
  n_total <- nrow(df_gender_extension)
  individuals <- length(unique(df_gender_extension$a0010))
  
  results[[gender]]["n_obs", c("1t", "1t_wrch")] <- n_total
  results[[gender]]["n1_share", c("1t", "1t_wrch")] <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
  results[[gender]]["n2_share", c("1t", "1t_wrch")] <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
  results[[gender]]["individuals", c("1t", "1t_wrch")] <- individuals
  
  # 1t model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "1t"] = BIC(m)
  results[[gender]]["BIC_indiv", "1t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "1t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[gender]]["gamma_1", "1t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_2", "1t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  
  # 1t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "1t_wrch"] = BIC(m)
  results[[gender]]["BIC_indiv", "1t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "1t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar_hat/4], na.rm = TRUE)
  m_infl2_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar_hat/4], na.rm = TRUE)
  
  results[[gender]]["gamma_1", "1t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_1t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_1t)
  results[[gender]]["gamma_2", "1t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_1t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_1t)
  
  results[[gender]]["beta_3", "1t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[gender]]["beta_4", "1t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]
  
  
  
  ### 2 thresholds model ###
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t"]
  results[[gender]]["pi_bar_1", c("2t", "2t_wrch")] = pi_bar1_hat
  results[[gender]]["pi_bar_2", c("2t", "2t_wrch")] = pi_bar2_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  df_gender_extension <- df_gender %>% 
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
  
  non_NA <- complete.cases(
    df_gender_extension$exp_infl_1q_pf,
    df_gender_extension$lag_exp_infl_1q_pf,
    df_gender_extension$FE_past_q_pf
  )
  
  df_gender_extension <- df_gender_extension[non_NA,]
  
  n_total <- nrow(df_gender_extension)
  individuals <- length(unique(df_gender_extension$a0010))
  
  results[[gender]]["n_obs", c("2t", "2t_wrch")] <- n_total
  results[[gender]]["n1_share", c("2t", "2t_wrch")] <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
  results[[gender]]["n2_share", c("2t", "2t_wrch")] <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
  results[[gender]]["n3_share", c("2t", "2t_wrch")] <- sum(df_gender_extension$reg3, na.rm = TRUE) / n_total
  results[[gender]]["individuals", c("2t", "2t_wrch")] <- individuals
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "2t"] = BIC(m)
  results[[gender]]["BIC_indiv", "2t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "2t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[gender]]["gamma_1", "2t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_2", "2t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_3", "2t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  
  # 2t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "2t_wrch"] = BIC(m)
  results[[gender]]["BIC_indiv", "2t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "2t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar1_hat/4], na.rm = TRUE)
  m_infl2_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar1_hat/4 & cpi_country$infl_qoq < pi_bar2_hat/4], na.rm = TRUE)
  m_infl3_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat/4], na.rm = TRUE)
  
  results[[gender]]["gamma_1", "2t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_2t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_2t)
  results[[gender]]["gamma_2", "2t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_2t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_2t)
  results[[gender]]["gamma_3", "2t_wrch"] = 
    (beta["reg3_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl3_2t)/
    (beta["reg3_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl3_2t)
  
  results[[gender]]["beta_3", "2t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[gender]]["beta_4", "2t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]
  
  
  
  ## 3 thresholds model ###
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_3t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_3t"]
  pi_bar3_hat = pi_bar_hats[country, "pi_bar3_hat_3t"]
  results[[gender]]["pi_bar_1", c("3t", "3t_wrch")] = pi_bar1_hat
  results[[gender]]["pi_bar_2", c("3t", "3t_wrch")] = pi_bar2_hat
  results[[gender]]["pi_bar_3", c("3t", "3t_wrch")] = pi_bar3_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar3_hat = ((1+pi_bar3_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  df_gender_extension <- df_gender %>%
    mutate(
      reg4 = ifelse(lag_infl_qoq >= pi_bar3_hat, 1, 0),
      reg3 = ifelse(lag_infl_qoq >= pi_bar2_hat & lag_infl_qoq < pi_bar3_hat, 1, 0),
      reg2 = ifelse(lag_infl_qoq >= pi_bar1_hat & lag_infl_qoq < pi_bar2_hat, 1, 0),
      reg1 = ifelse(lag_infl_qoq < pi_bar1_hat, 1, 0),
      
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
    df_gender_extension$exp_infl_1q_pf,
    df_gender_extension$lag_exp_infl_1q_pf,
    df_gender_extension$FE_past_q_pf
  )
  
  df_gender_extension <- df_gender_extension[non_NA,]
  
  n_total <- nrow(df_gender_extension)
  individuals <- length(unique(df_gender_extension$a0010))
  
  results[[gender]]["n_obs", c("3t", "3t_wrch")] <- n_total
  results[[gender]]["n1_share", c("3t", "3t_wrch")] <- sum(df_gender_extension$reg1, na.rm = TRUE) / n_total
  results[[gender]]["n2_share", c("3t", "3t_wrch")] <- sum(df_gender_extension$reg2, na.rm = TRUE) / n_total
  results[[gender]]["n3_share", c("3t", "3t_wrch")] <- sum(df_gender_extension$reg3, na.rm = TRUE) / n_total
  results[[gender]]["n4_share", c("3t", "3t_wrch")] <- sum(df_gender_extension$reg3, na.rm = TRUE) / n_total
  results[[gender]]["individuals", c("3t", "3t_wrch")] <- individuals
  
  m <- lm(exp_infl_1q_pf ~ 0 +
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf +
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "3t"] = BIC(m)
  results[[gender]]["BIC_indiv", "3t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "3t"] = sum(resid(m)^2)
  
  beta = coefficients(m)
  
  results[[gender]]["gamma_1", "3t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_2", "3t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_3", "3t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  results[[gender]]["gamma_4", "3t"] = beta["reg4_FE_past_q_pf"]/beta["reg4_lag_exp_infl_1q_pf"]
  
  # 3t_wrch model
  m <- lm(exp_infl_1q_pf ~ 0 +
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf +
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf +
            lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf,
          data = df_gender_extension, weights = wgt)
  
  results[[gender]]["BIC", "3t_wrch"] = BIC(m)
  results[[gender]]["BIC_indiv", "3t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[gender]]["SSR", "3t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq <= pi_bar1_hat/4], na.rm = TRUE)
  m_infl2_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq > pi_bar1_hat/4 & cpi_country$infl_qoq < pi_bar2_hat/4], na.rm = TRUE)
  m_infl3_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat/4 & cpi_country$infl_qoq < pi_bar3_hat/4], na.rm = TRUE)
  m_infl4_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar3_hat/4], na.rm = TRUE)
  
  results[[gender]]["gamma_1", "3t_wrch"] =
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_3t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_3t)
  results[[gender]]["gamma_2", "3t_wrch"] =
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_3t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_3t)
  results[[gender]]["gamma_3", "3t_wrch"] =
    (beta["reg3_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl3_3t)/
    (beta["reg3_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl3_3t)
  results[[gender]]["gamma_4", "3t_wrch"] =
    (beta["reg4_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl4_3t)/
    (beta["reg4_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl4_3t)
  
  results[[gender]]["beta_3", "3t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[gender]]["beta_4", "3t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]
  
  
  
  results[[gender]] = round(results[[gender]], 3)
}

write.xlsx(results,
           rowNames = TRUE,
           file = file.path(output_path,"estimation_results.xlsx"),
           overwrite = TRUE)



