find_ts <- function(current_data, mode, cutoff) {
  
  SSRs = matrix(Inf, length(pi_bars), length(pi_bars))
  SSRs_wrch = matrix(Inf, length(pi_bars), length(pi_bars))
  
  for (i in feasible_t[country, "lowest_index1"]:feasible_t[country, "highest_index1"]) {
    for (j in feasible_t[country, "lowest_index2"]:feasible_t[country, "highest_index2"]) {

      pi_bar_up_0 = pi_bars[i]
      pi_bar_down_0 = pi_bars[j]
      
      pi_bar_up_0 = bring_to_qoq(pi_bar_up_0)
      pi_bar_down_0 = bring_to_qoq(pi_bar_down_0)
      
      current_data_extension <- current_data %>%
        mutate(
          up = ifelse(a0030 <= cutoff, 1, 0),
          down = ifelse(a0030 > cutoff, 1, 0),
          
          up_reg1 = ifelse(infl_tm1 < pi_bar_up_0, 1, 0) * up, 
          up_reg2 = ifelse(infl_tm1 >= pi_bar_up_0, 1, 0) * up, 
          
          up_reg1_lag_exp_infl_dm = lag_exp_infl_dm * up_reg1, 
          up_reg2_lag_exp_infl_dm = lag_exp_infl_dm * up_reg2, 
          
          up_reg1_FE_tm1_dm = FE_tm1_dm * up_reg1,
          up_reg2_FE_tm1_dm = FE_tm1_dm * up_reg2, 
          
          
          down_reg1 = ifelse(infl_tm1 < pi_bar_down_0, 1, 0) * down, 
          down_reg2 = ifelse(infl_tm1 >= pi_bar_down_0, 1, 0) * down, 
          
          down_reg1_lag_exp_infl_dm = lag_exp_infl_dm * down_reg1, 
          down_reg2_lag_exp_infl_dm = lag_exp_infl_dm * down_reg2, 
          
          down_reg1_FE_tm1_dm = FE_tm1_dm * down_reg1,
          down_reg2_FE_tm1_dm = FE_tm1_dm * down_reg2,
        )
      
      # 1t
      if (mode == "1t" | mode == "both") {
        m <- lm(exp_infl_dm ~ 0 +
                  up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm + 
                  up_reg2_lag_exp_infl_dm + up_reg2_FE_tm1_dm + 
                  down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm + 
                  down_reg2_lag_exp_infl_dm + down_reg2_FE_tm1_dm,
                data = current_data_extension, weights = wgt)
        
        SSRs[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      # 1t_wrch
      if (mode == "1t_wrch" | mode == "both") {
        m <- lm(exp_infl_dm ~ 0 +
                  up_reg1_lag_exp_infl_dm + up_reg1_FE_tm1_dm + 
                  up_reg2_lag_exp_infl_dm + up_reg2_FE_tm1_dm + 
                  down_reg1_lag_exp_infl_dm + down_reg1_FE_tm1_dm + 
                  down_reg2_lag_exp_infl_dm + down_reg2_FE_tm1_dm +
                  infl_tm1_X_FE_tm1_dm,
                data = current_data_extension, weights = wgt)
        
        SSRs_wrch[i,j] = sum(current_data_extension$wgt * resid(m)^2)
      }
      
      print(paste(pi_bars[i], pi_bars[j], " completed, country ", country))
    }
  }
  
  return(list(SSRs, SSRs_wrch))
}