find_1t_ind_anch <- function(current_data, mode, bootstrap) {
  
  SSRs_1t = rep(Inf, length(pi_bars))
  SSRs_1t_wrch = rep(Inf, length(pi_bars))
  
  for (i in feasible_t[country, "lowest_index"]:feasible_t[country, "highest_index"]) {
    pi_bar_0 = pi_bars[i]
    if (freq == "Q") {pi_bar_0 = bring_to_qoq(pi_bar_0)}
    
    current_data_extension <- current_data %>% 
      mutate( 
        reg2 = ifelse(infl_tm1 >= pi_bar_0, 1, 0), 
        reg1 = ifelse(infl_tm1 < pi_bar_0, 1, 0), 
        
        reg2_lag_exp_infl = lag_exp_infl * reg2, 
        reg1_lag_exp_infl = lag_exp_infl * reg1, 
        
        reg2_FE_tm1 = FE_tm1 * reg2, 
        reg1_FE_tm1 = FE_tm1 * reg1
      )
    
    # 1t
    if (mode == "1t" | mode == "both") {
      m <- lm(exp_infl ~ 0 + infl_LRlt +
                reg1 + reg1_lag_exp_infl + reg1_FE_tm1 + 
                reg2 + reg2_lag_exp_infl + reg2_FE_tm1, 
              data = current_data_extension, weights = wgt)
      
      SSRs_1t[i] = sum(current_data_extension$wgt * resid(m)^2)
    }
    
    # 1t_wrch
    if (mode == "1t_wrch" | mode == "both") {
      m <- lm(exp_infl ~ 0 + infl_LRlt +
                reg1 + reg1_lag_exp_infl + reg1_FE_tm1 + 
                reg2 + reg2_lag_exp_infl + reg2_FE_tm1 +
                infl_tm1_X_lag_exp_infl + infl_tm1_X_FE_tm1, 
              data = current_data_extension, weights = wgt)
      
      SSRs_1t_wrch[i] = sum(current_data_extension$wgt * resid(m)^2)
    }
    
    if (bootstrap == FALSE) {
      print(paste(pi_bars[i], " completed, country ", country))
    }
  }
  
  return(list(SSRs_1t, SSRs_1t_wrch))
}


find_2t_ind_anch <- function(current_data, mode) {
  
  SSRs_2t = matrix(Inf, length(pi_bars), length(pi_bars))
  SSRs_2t_wrch = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for (i in feasible_t[country, "lowest_index"]:feasible_t[country, "next_highest_index"]) {
    for (j in (i+1):feasible_t[country, "highest_index"]) {
      if (j < feasible_t[country, "next_lowest_index"] ) {next}
      
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]
      if (freq == "Q") {pi_bar1_0 = bring_to_qoq(pi_bar1_0)}
      if (freq == "Q") {pi_bar2_0 = bring_to_qoq(pi_bar2_0)}
      
      
      current_data_extension <- current_data %>% 
        mutate(
          reg3 = ifelse(infl_tm1 >= pi_bar2_0, 1, 0),
          reg2 = ifelse(infl_tm1 >= pi_bar1_0 & infl_tm1 < pi_bar2_0, 1, 0), 
          reg1 = ifelse(infl_tm1 < pi_bar1_0, 1, 0), 
          
          reg3_lag_exp_infl = lag_exp_infl * reg3, 
          reg2_lag_exp_infl = lag_exp_infl * reg2, 
          reg1_lag_exp_infl = lag_exp_infl * reg1, 
          
          reg3_FE_tm1 = FE_tm1 * reg3,
          reg2_FE_tm1 = FE_tm1 * reg2, 
          reg1_FE_tm1 = FE_tm1 * reg1
        )
      
      p2 <- mean(current_data_extension$reg2, na.rm = TRUE)
      
      if (p2 < minimum_share_in_reg) next
      
      # 2t
      if (mode == "2t" | mode == "both") {
        m <- lm(exp_infl ~ 0 + infl_LRlt +
                  reg1 + reg1_lag_exp_infl + reg1_FE_tm1 + 
                  reg2 + reg2_lag_exp_infl + reg2_FE_tm1 + 
                  reg3 + reg3_lag_exp_infl + reg3_FE_tm1, 
                data = current_data_extension, weights = wgt)
        
        SSRs_2t[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      # 2t_wrch
      if (mode == "2t_wrch" | mode == "both") {
        m <- lm(exp_infl ~ 0 + infl_LRlt +
                  reg1 + reg1_lag_exp_infl + reg1_FE_tm1 + 
                  reg2 + reg2_lag_exp_infl + reg2_FE_tm1 + 
                  reg3 + reg3_lag_exp_infl + reg3_FE_tm1 +
                  infl_tm1_X_lag_exp_infl + infl_tm1_X_FE_tm1, 
                data = current_data_extension, weights = wgt)
        
        SSRs_2t_wrch[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      print(paste(pi_bars[i], pi_bars[j], " completed, country ", country))
    }
  }
  
  return(list(SSRs_2t, SSRs_2t_wrch))
}