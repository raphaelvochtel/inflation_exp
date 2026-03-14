source(paste0(my_dir,'/code/00_setup_data.R') )

output_path = file.path(base_output_path, paste0("countries"))

countries = full_and_plenty_samp

###########################
#### threshold testing ####
###########################

# assuming attention changes only across thresholds what are those thresholds
minimum_share_in_reg = 0.15
pi_bars = seq(from = 0, to = 15, by = 0.1) # range of thresholds to test
pi_bars_reduced = seq(from = 0, to = 15, by = 0.25) # range of thresholds to test when testing for 3 tresholds


#### test for the 1 optimal attention threshold ####
pi_bar_hats_1t = matrix(0, length(countries), 2)
rownames(pi_bar_hats_1t) = countries
colnames(pi_bar_hats_1t) = c("pi_bar_hat_1t", "pi_bar_hat_1t_wrch")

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
    
    SSR = sum(resid(m)^2)
    
    SSRs_1t[i] = SSR
    
    # 1t_wrch
    m <- lm(exp_infl_1q_pf ~ 0 + 
              reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
              lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
            data = df_country_extension, weights = wgt)
    
    SSR = sum(resid(m)^2)
    
    SSRs_1t_wrch[i] = SSR
    
    
    print(paste(pi_bars[i], " completed"))
  }
  
  
  SSR_min = min(SSRs_1t)
  pi_bar_hat = pi_bars[which.min(SSRs_1t)]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t"] = pi_bar_hat
  
  
  SSR_min_wrch = min(SSRs_1t_wrch)
  pi_bar_hat_wrch = pi_bars[which.min(SSRs_1t_wrch)]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t_wrch"] = pi_bar_hat_wrch
}

pi_bar_hats_1t
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
write.csv(pi_bar_hats_1t, file = path_1t, row.names = TRUE )



#### test for the 2 optimal attention thresholds ####
# 2t
pi_bar_hats_2t = matrix(0, length(countries), 4)
rownames(pi_bar_hats_2t) = countries
colnames(pi_bar_hats_2t) = c("pi_bar1_hat_2t", "pi_bar2_hat_2t", "pi_bar1_hat_2t_wrch", "pi_bar2_hat_2t_wrch")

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
  
  SSR_min = min(SSRs_2t)
  pi_bar1_hat = pi_bars[which(SSRs_2t == min(SSRs_2t), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars[which(SSRs_2t == min(SSRs_2t), arr.ind = TRUE)[1,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t"] = pi_bar2_hat
  
  
  SSR_min = min(SSRs_2t_wrch)
  pi_bar1_hat = pi_bars[which(SSRs_2t_wrch == min(SSRs_2t_wrch), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars[which(SSRs_2t_wrch == min(SSRs_2t_wrch), arr.ind = TRUE)[1,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t_wrch"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t_wrch"] = pi_bar2_hat
  
}

pi_bar_hats_2t
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )



#### test for the 3 optimal attention thresholds ####
pi_bar_hats_3t = matrix(0, length(countries), 6)
rownames(pi_bar_hats_3t) = countries
colnames(pi_bar_hats_3t) = c("pi_bar1_hat_3t", "pi_bar2_hat_3t", "pi_bar3_hat_3t", "pi_bar1_hat_3t_wrch", "pi_bar2_hat_3t_wrch", "pi_bar3_hat_3t_wrch")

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
  
  for (i in 1:length(pi_bars_reduced)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars_reduced[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p1 <- mean(df_country$lag_infl_qoq < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in 1:length(pi_bars_reduced)) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars_reduced[length(pi_bars_reduced) + 1 - i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    p2 <- mean(df_country$lag_infl_qoq >= pi_bar_0, na.rm = TRUE)
    
    if (p2 >= minimum_share_in_reg) {
      highest_index <- length(pi_bars_reduced) + 1 - i
      break
    }
  }

  
  SSRs_3t =array(Inf, dim = c(length(pi_bars_reduced), length(pi_bars_reduced), length(pi_bars_reduced)))
  SSRs_3t_wrch =array(Inf, dim = c(length(pi_bars_reduced), length(pi_bars_reduced), length(pi_bars_reduced)))

  for(i in 1:(length(pi_bars_reduced)-2)){
    if (i < lowest_index | i > highest_index) next
    
    for(j in (i+1):length(pi_bars_reduced-1)){
      if (j < lowest_index | j > highest_index) next
      
      for(k in (j+1):length(pi_bars_reduced)){
        if (k < lowest_index | k > highest_index) next
        
        pi_bar1_0 = pi_bars_reduced[i]
        pi_bar2_0 = pi_bars_reduced[j]
        pi_bar3_0 = pi_bars_reduced[k]
        pi_bar1_0 = ((1+pi_bar1_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
        pi_bar2_0 = ((1+pi_bar2_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
        pi_bar3_0 = ((1+pi_bar3_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation

        df_country_extension <- df_country %>%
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

        p2 <- mean(df_country_extension$reg2, na.rm = TRUE)
        p3 <- mean(df_country_extension$reg3, na.rm = TRUE)
        
        if (p2 < minimum_share_in_reg |
            p3 < minimum_share_in_reg) next
        
        # 3t
        m <- lm(exp_infl_1q_pf ~ 0 + 
                  reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                  reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                  reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
                  reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
                data = df_country_extension, weights = wgt)
        
        SSR = sum(resid(m)^2)
        
        SSRs_3t[i,j,k] = SSR
        
        # 3t_wrch
        m <- lm(exp_infl_1q_pf ~ 0 + 
                  reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                  reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
                  reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
                  reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf +
                  lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
                data = df_country_extension, weights = wgt)
        
        SSR = sum(resid(m)^2)
        
        SSRs_3t_wrch[i,j,k] = SSR
        
        
        print(paste(pi_bars_reduced[i], pi_bars_reduced[j], pi_bars_reduced[k], " completed"))
      }
    }
  }

  SSR_min = min(SSRs_3t)
  pi_bar1_hat = pi_bars_reduced[which(SSRs_3t == min(SSRs_3t), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars_reduced[which(SSRs_3t == min(SSRs_3t), arr.ind = TRUE)[1,2]]
  pi_bar3_hat = pi_bars_reduced[which(SSRs_3t == min(SSRs_3t), arr.ind = TRUE)[1,3]]

  pi_bar_hats_3t[country, "pi_bar1_hat_3t"] = pi_bar1_hat
  pi_bar_hats_3t[country, "pi_bar2_hat_3t"] = pi_bar2_hat
  pi_bar_hats_3t[country, "pi_bar3_hat_3t"] = pi_bar3_hat
  
  
  SSR_min = min(SSRs_3t_wrch)
  pi_bar1_hat = pi_bars_reduced[which(SSRs_3t_wrch == min(SSRs_3t_wrch), arr.ind = TRUE)[1,1]]
  pi_bar2_hat = pi_bars_reduced[which(SSRs_3t_wrch == min(SSRs_3t_wrch), arr.ind = TRUE)[1,2]]
  pi_bar3_hat = pi_bars_reduced[which(SSRs_3t_wrch == min(SSRs_3t_wrch), arr.ind = TRUE)[1,3]]
  
  pi_bar_hats_3t[country, "pi_bar1_hat_3t_wrch"] = pi_bar1_hat
  pi_bar_hats_3t[country, "pi_bar2_hat_3t_wrch"] = pi_bar2_hat
  pi_bar_hats_3t[country, "pi_bar3_hat_3t_wrch"] = pi_bar3_hat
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
pi_bar_hats_2t = read.csv(path_2t)[,2:5]
pi_bar_hats_3t = read.csv(path_3t)[,2:7]
pi_bar_hats = data.frame(cbind(pi_bar_hats_1t, pi_bar_hats_2t, pi_bar_hats_3t)[, 2:13])
rownames(pi_bar_hats) = countries
pi_bar_hats

results <- list()

for (country in countries) {
  # setup result table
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
  
  n_total <- nrow(df_country_extension)
  individuals <- length(unique(df_country_extension$a0010))
  
  results[[country]]["n_obs", ] <- n_total
  results[[country]]["individuals", ] <- individuals
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  
  
  ### 0 threshold models ###
  df_country_extension <- df_country
  
  results[[country]]["n1_share", c("0t","0t_smch")] <- 1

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
  
  # 1t model
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t"]
  results[[country]]["pi_bar_1", "1t"] = pi_bar_hat
  pi_bar_hat = ((1+pi_bar_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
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

  results[[country]]["BIC", "1t"] = BIC(m)
  results[[country]]["BIC_indiv", "1t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "1t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "1t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  
  # 1t_wrch model
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t_wrch"]
  results[[country]]["pi_bar_1", "1t_wrch"] = pi_bar_hat
  pi_bar_hat = ((1+pi_bar_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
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
  
  results[[country]]["BIC", "1t_wrch"] = BIC(m)
  results[[country]]["BIC_indiv", "1t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "1t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq < pi_bar_hat], na.rm = TRUE)
  m_infl2_1t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar_hat], na.rm = TRUE)
  
  results[[country]]["gamma_1", "1t_wrch"] = 
    (beta["reg1_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl1_1t)/
    (beta["reg1_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl1_1t)
  results[[country]]["gamma_2", "1t_wrch"] = 
    (beta["reg2_FE_past_q_pf"]+beta["lag_infl_qoq_X_FE_past_q_pf"]*m_infl2_1t)/
    (beta["reg2_lag_exp_infl_1q_pf"]+beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]*m_infl2_1t)
  
  results[[country]]["beta_3", "1t_wrch"] = beta["lag_infl_qoq_X_FE_past_q_pf"]
  results[[country]]["beta_4", "1t_wrch"] = beta["lag_infl_qoq_X_lag_exp_infl_1q_pf"]

  
  
  ### 2 thresholds model ###
  
  # 2t
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t"]
  results[[country]]["pi_bar_1", "2t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t"] = pi_bar2_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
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
  
  results[[country]]["BIC", "2t"] = BIC(m)
  results[[country]]["BIC_indiv", "2t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "2t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "2t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_3", "2t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  
  
  # 2t_wrch model
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t_wrch"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t_wrch"]
  results[[country]]["pi_bar_1", "2t_wrch"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t_wrch"] = pi_bar2_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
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
  
  results[[country]]["BIC", "2t_wrch"] = BIC(m)
  results[[country]]["BIC_indiv", "2t_wrch"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "2t_wrch"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  m_infl1_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq < pi_bar1_hat], na.rm = TRUE)
  m_infl2_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar1_hat & cpi_country$infl_qoq < pi_bar2_hat], na.rm = TRUE)
  m_infl3_2t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat], na.rm = TRUE)
  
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
  
  # 3t
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_3t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_3t"]
  pi_bar3_hat = pi_bar_hats[country, "pi_bar3_hat_3t"]
  results[[country]]["pi_bar_1", "3t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "3t"] = pi_bar2_hat
  results[[country]]["pi_bar_3", "3t"] = pi_bar3_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar3_hat = ((1+pi_bar3_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  df_country_extension <- df_country %>% 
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
  
  results[[country]]["n1_share", "3t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "3t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "3t"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  results[[country]]["n4_share", "3t"] <- mean(df_country_extension$reg4, na.rm = TRUE)
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
            reg4 + reg4_lag_exp_infl_1q_pf + reg4_FE_past_q_pf,
          data = df_country_extension, weights = wgt)
  
  results[[country]]["BIC", "3t"] = BIC(m)
  results[[country]]["BIC_indiv", "3t"] = individuals * log(sum(resid(m)^2) / individuals) + length(m$coefficients) * log(individuals)
  results[[country]]["SSR", "3t"] = sum(resid(m)^2)
  
  beta = m$coefficients
  
  results[[country]]["gamma_1", "3t"] = beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_2", "3t"] = beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_3", "3t"] = beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"]
  results[[country]]["gamma_4", "3t"] = beta["reg4_FE_past_q_pf"]/beta["reg4_lag_exp_infl_1q_pf"]
  
  
  # 2t_wrch model
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_3t_wrch"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_3t_wrch"]
  pi_bar3_hat = pi_bar_hats[country, "pi_bar3_hat_3t_wrch"]
  results[[country]]["pi_bar_1", "3t_wrch"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "3t_wrch"] = pi_bar2_hat
  results[[country]]["pi_bar_3", "3t_wrch"] = pi_bar3_hat
  pi_bar1_hat = ((1+pi_bar1_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar2_hat = ((1+pi_bar2_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  pi_bar3_hat = ((1+pi_bar3_hat/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
  
  df_country_extension <- df_country %>% 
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
  
  results[[country]]["n1_share", "3t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "3t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "3t"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  results[[country]]["n4_share", "3t"] <- mean(df_country_extension$reg4, na.rm = TRUE)
  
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
  
  m_infl1_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq < pi_bar1_hat], na.rm = TRUE)
  m_infl2_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar1_hat & cpi_country$infl_qoq < pi_bar2_hat], na.rm = TRUE)
  m_infl3_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar2_hat & cpi_country$infl_qoq < pi_bar3_hat], na.rm = TRUE)
  m_infl4_3t = mean(cpi_country$infl_qoq[cpi_country$infl_qoq >= pi_bar3_hat], na.rm = TRUE)
  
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

