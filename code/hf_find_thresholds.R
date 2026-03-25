find_1t <- function(current_data, split, mode, bootstrap, country_FE) {
  
  SSRs_1t = rep(Inf, length(pi_bars))
  SSRs_1t_wrch = rep(Inf, length(pi_bars))
  
  for (i in feasible_t[split, "lowest_index"]:feasible_t[split, "highest_index"]) {
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = bring_to_qoq(pi_bar_0)

    current_data_extension <- current_data %>% 
      mutate( 
        reg2 = ifelse(infl_tm1 >= pi_bar_0, 1, 0), 
        reg1 = ifelse(infl_tm1 < pi_bar_0, 1, 0), 
        
        reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
        reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
        
        reg2_FE_tm1_dm = FE_tm1_dm * reg2,
        reg1_FE_tm1_dm = FE_tm1_dm * reg1
      )
    
    # 1t
    if (mode == "1t" | mode == "both") {
      if (country_FE == FALSE) {
        m <- lm(exp_infl_dm ~ 0 +
                  reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                  reg2_lag_exp_infl_dm + reg2_FE_tm1_dm, 
                data = current_data_extension, weights = wgt)
      } else {
        m <- lm(exp_infl_dm ~ 0 +
                  reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                  reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
                  factor(a0020), 
                data = current_data_extension, weights = wgt)
      }
      
      SSRs_1t[i] = sum(current_data_extension$wgt * resid(m)^2)
    }
    
    # 1t_wrch
    if (mode == "1t_wrch" | mode == "both") {
      if (country_FE == FALSE) {
        m <- lm(exp_infl_dm ~ 0 +
                  reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                  reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
                  infl_tm1_X_FE_tm1_dm, 
                data = current_data_extension, weights = wgt)
      } else {
        m <- lm(exp_infl_dm ~ 0 +
                  reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                  reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
                  infl_tm1_X_FE_tm1_dm + factor(a0020), 
                data = current_data_extension, weights = wgt)
      }
      
      SSRs_1t_wrch[i] = sum(current_data_extension$wgt * resid(m)^2)
    }
    
    if (bootstrap == FALSE) {
      print(paste(pi_bars[i], " completed, ", split))
    }
  }
  
  return(list(SSRs_1t, SSRs_1t_wrch))
}


find_2t <- function(current_data, split, mode, bootstrap, country_FE) {
  
  SSRs_2t = matrix(Inf, length(pi_bars), length(pi_bars))
  SSRs_2t_wrch = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for (i in feasible_t[split, "lowest_index"]:feasible_t[split, "next_highest_index"]) {
    for (j in (i+1):feasible_t[split, "highest_index"]) {
      if (j < feasible_t[split, "next_lowest_index"] ) {next}
      
      pi_bar1_0 = pi_bars[i]
      pi_bar2_0 = pi_bars[j]

      pi_bar1_0 = bring_to_qoq(pi_bar1_0)
      pi_bar2_0 = bring_to_qoq(pi_bar2_0)
      
      current_data_extension <- current_data %>% 
        mutate(
          reg3 = ifelse(infl_tm1 >= pi_bar2_0, 1, 0),
          reg2 = ifelse(infl_tm1 >= pi_bar1_0 & infl_tm1 < pi_bar2_0, 1, 0), 
          reg1 = ifelse(infl_tm1 < pi_bar1_0, 1, 0), 
          
          reg3_lag_exp_infl_dm = lag_exp_infl_dm * reg3, 
          reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
          reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
          
          reg3_FE_tm1_dm = FE_tm1_dm * reg3,
          reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
          reg1_FE_tm1_dm = FE_tm1_dm * reg1
        )
      
      p2 <- mean(current_data_extension$reg2, na.rm = TRUE)
      
      if (p2 < minimum_share_in_reg) {next}
      
      # 2t
      if (mode == "2t" | mode == "both") {
        if (country_FE == FALSE) {
          m <- lm(exp_infl_dm ~ 0 +
                    reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                    reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
                    reg3_lag_exp_infl_dm + reg3_FE_tm1_dm, 
                  data = current_data_extension, weights = wgt)
        } else {
          m <- lm(exp_infl_dm ~ 0 +
                    reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                    reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
                    reg3_lag_exp_infl_dm + reg3_FE_tm1_dm +
                    factor(a0020), 
                  data = current_data_extension, weights = wgt)
        }
        
        SSRs_2t[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      # 2t_wrch
      if (mode == "2t_wrch" | mode == "both") {
        if (country_FE == FALSE) {
          m <- lm(exp_infl_dm ~ 0 +
                    reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                    reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
                    reg3_lag_exp_infl_dm + reg3_FE_tm1_dm +
                    infl_tm1_X_FE_tm1_dm, 
                  data = current_data_extension, weights = wgt)
        } else {
          m <- lm(exp_infl_dm ~ 0 +
                    reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
                    reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
                    reg3_lag_exp_infl_dm + reg3_FE_tm1_dm +
                    infl_tm1_X_FE_tm1_dm + factor(a0020), 
                  data = current_data_extension, weights = wgt)
        }
        
        SSRs_2t_wrch[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      print(paste(pi_bars[i], pi_bars[j], " completed ", split))
    }
  }
  
  return(list(SSRs_2t, SSRs_2t_wrch))
}