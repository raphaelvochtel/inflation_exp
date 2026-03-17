find_1t_ind_anchor <- function(current_data, bootstrap) {
  
  SSRs_1t = rep(Inf, length(pi_bars))
  SSRs_1t_wrch = rep(Inf, length(pi_bars))
  
  for (i in feasible_t[country, "lowest_index"]:feasible_t[country, "highest_index"]) {
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = ((1+pi_bar_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
    
    current_data_extension <- current_data %>% 
      mutate( 
        reg2 = ifelse(lag_infl_qoq >= pi_bar_0, 1, 0), 
        reg1 = ifelse(lag_infl_qoq < pi_bar_0, 1, 0), 
        
        reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
        reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
        
        reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
        reg1_FE_past_q_pf = FE_past_q_pf * reg1
      )
    
    # 1t
    m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
              reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
              reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
            data = current_data_extension, weights = wgt)
    
    SSRs_1t[i] = sum(current_data_extension$wgt/sum(current_data_extension$wgt) * resid(m)^2)
    
    if (bootstrap == FALSE) {
      # 1t_wrch
      m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
                reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
                lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
              data = current_data_extension, weights = wgt)
      
      SSRs_1t_wrch[i] = sum(current_data_extension$wgt/sum(current_data_extension$wgt) * resid(m)^2)
    }
    
    if (bootstrap == FALSE) {
      print(paste(pi_bars[i], " completed"))
    }
  }
  
  return(list(SSRs_1t, SSRs_1t_wrch))
}


find_2t_ind_anchor <- function(current_data) {
  
  SSRs_2t = matrix(Inf, length(pi_bars), length(pi_bars))
  SSRs_2t_wrch = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for (i in feasible_t[country, "lowest_index"]:feasible_t[country, "next_highest_index"]) {
    for (j in feasible_t[country, "next_lowest_index"]:feasible_t[country, "highest_index"]) {
      
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]
      pi_bar1_0 = ((1+pi_bar1_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      pi_bar2_0 = ((1+pi_bar2_0/100)^(1/4)-1) * 100 # bring down to q-o-q inflation
      
      
      current_data_extension <- current_data %>% 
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
      
      # 2t
      m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
                reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
                reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
              data = current_data_extension, weights = wgt)
      
      SSRs_2t[i,j] = sum(current_data_extension$wgt/sum(current_data_extension$wgt) * resid(m)^2)
      
      # 2t_wrch
      m <- lm(exp_infl_1q_pf ~ 0 + exp_infl_3y_pf +
                reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
                reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf +
                reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf +
                lag_infl_qoq_X_FE_past_q_pf + lag_infl_qoq_X_lag_exp_infl_1q_pf, 
              data = current_data_extension, weights = wgt)
      
      SSRs_2t_wrch[i,j] = sum(current_data_extension$wgt/sum(current_data_extension$wgt) * resid(m)^2)
      
      print(paste(pi_bars[i], pi_bars[j], " completed"))
    }
  }
  
  return(list(SSRs_2t, SSRs_2t_wrch))
}