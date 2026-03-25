
output_path = file.path(base_output_path, paste0("genders"))
graphics_path = file.path(output_path, paste0("graphics"))
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))
path_feasible = file.path(output_path, paste0("feasible_t.csv"))
path_F = file.path(output_path, paste0("bootstrap_F.csv"))
path_F_wrch = file.path(output_path, paste0("bootstrap_F_wrch.csv"))
path_result_table = file.path(output_path, paste0("results_table.xlsx"))

genders = c(1, 2)
gender_labels = c("male", "female")

##########################################
#### find feasible thresholds (combs) ####
##########################################

feasible_t = matrix(0, length(genders), 4)
rownames(feasible_t) = genders
colnames(feasible_t) = c("lowest_index", "next_lowest_index", "next_highest_index", "highest_index")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    )
  
  # 1t
  lowest_index <- NA
  highest_index <- NA
  
  for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = bring_to_qoq(pi_bar_0)
    
    p1 <- mean(df_gender$infl_tm1 < pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_EA4$infl_tm1 < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in length(pi_bars):1) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = bring_to_qoq(pi_bar_0)
    
    p1 <- mean(df_gender$infl_tm1 >= pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_EA4$infl_tm1 >= pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
      highest_index <- i
      break
    }
  }
  
  # 2t
  next_lowest_index <- NA
  next_highest_index <- NA
  
  for (i in lowest_index:highest_index) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_lower_bound = pi_bars[lowest_index]
    
    pi_bar_0 = bring_to_qoq(pi_bar_0)
    pi_bar_lower_bound = bring_to_qoq(pi_bar_lower_bound)
    
    p1 <- mean(df_gender$infl_tm1 >= pi_bar_lower_bound & df_gender$infl_tm1 < pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_EA4$infl_tm1 >= pi_bar_lower_bound & cpi_EA4$infl_tm1 < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
      next_lowest_index <- i
      break
    }
  }
  
  for (i in highest_index:lowest_index) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_upper_bound = pi_bars[highest_index]
    
    pi_bar_0 = bring_to_qoq(pi_bar_0)
    pi_bar_upper_bound = bring_to_qoq(pi_bar_upper_bound)
    
    p1 <- mean(df_gender$infl_tm1 >= pi_bar_0 & df_gender$infl_tm1 < pi_bar_upper_bound, na.rm = TRUE)
    p2 <- mean(cpi_EA4$infl_tm1 >= pi_bar_0 & cpi_EA4$infl_tm1 < pi_bar_upper_bound, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
      next_highest_index <- i
      break
    }
  }
  
  feasible_t[gender, "lowest_index"] = lowest_index
  feasible_t[gender, "next_lowest_index"] = next_lowest_index
  feasible_t[gender, "next_highest_index"] = next_highest_index
  feasible_t[gender, "highest_index"] = highest_index
}

rownames(feasible_t) = gender_labels
write.csv(feasible_t, file = path_feasible, row.names = TRUE )


###########################
#### threshold testing ####
###########################

#### test for the 1 optimal attention threshold ####
pi_bar_hats_1t = matrix(0, length(genders), 6)
rownames(pi_bar_hats_1t) = genders
colnames(pi_bar_hats_1t) = c("pi_bar_hat_lower_1t", "pi_bar_hat_1t", "pi_bar_hat_upper_1t", 
                             "pi_bar_hat_lower_1t_wrch", "pi_bar_hat_1t_wrch", "pi_bar_hat_upper_1t_wrch")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    )
  
  # for graphs
  lowest_index = feasible_t[gender, "lowest_index"]
  highest_index = feasible_t[gender, "highest_index"]
  range = lowest_index:highest_index
  
  # apply grid search
  results <- find_1t(df_gender, split = gender, mode = "both", bootstrap = FALSE, country_FE = TRUE)
  SSRs_1t <- results[[1]]
  SSRs_1t_wrch <- results[[2]]
  
  # 1t
  SSR_min = min(SSRs_1t)
  
  mins = which(SSRs_1t == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]
  
  pi_bar_hats_1t[gender, "pi_bar_hat_1t"] = round(pi_bar_hat, 1)
  
  LR = dim(df_gender)[1]*(SSRs_1t - SSR_min)/SSR_min
  CI = round(pi_bars[LR <= crit_LR_95], 1)
  
  pi_bar_hats_1t[gender, "pi_bar_hat_lower_1t"] = min(CI)
  pi_bar_hats_1t[gender, "pi_bar_hat_upper_1t"] = max(CI)
  
  
  p <- ggplot(data.frame(pi_bars[range], LR[range]), aes(x=pi_bars[range], y=LR[range])) +
    geom_line() +
    geom_vline(xintercept=pi_bar_hat, color="red") +
    geom_vline(xintercept=c(min(CI),max(CI)), color="blue", linetype="dashed") +
    geom_hline(yintercept=crit_LR_95, color="darkgrey", linetype="dotdash") +
    labs(
      title = paste("LR_1t ", gender_labels[gender]),
      x = "annualized qoq inflation",
      y = "LR"
    ) +
    theme_minimal()
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_1t_", gender_labels[gender], ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
  
  
  # 1t_wrch
  SSR_min = min(SSRs_1t_wrch)
  
  mins = which(SSRs_1t_wrch == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]
  
  pi_bar_hats_1t[gender, "pi_bar_hat_1t_wrch"] = round(pi_bar_hat, 1)
  
  LR = dim(df_gender)[1]*(SSRs_1t_wrch - SSR_min)/SSR_min
  CI = round(pi_bars[LR <= crit_LR_95], 1)
  
  pi_bar_hats_1t[gender, "pi_bar_hat_lower_1t_wrch"] = min(CI)
  pi_bar_hats_1t[gender, "pi_bar_hat_upper_1t_wrch"] = max(CI)
  
  
  p <- ggplot(data.frame(pi_bars[range], LR[range]), aes(x=pi_bars[range], y=LR[range])) +
    geom_line() +
    geom_vline(xintercept=pi_bar_hat, color="red") +
    geom_vline(xintercept=c(min(CI),max(CI)), color="blue", linetype="dashed") +
    geom_hline(yintercept=crit_LR_95, color="darkgrey", linetype="dotdash") +
    labs(
      title = paste("LR_1t_wrch ", gender_labels[gender]),
      x = "annualized qoq inflation",
      y = "LR"
    ) +
    theme_minimal()
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_1t_wrch_", gender_labels[gender], ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
}

rownames(pi_bar_hats_1t) = gender_labels
pi_bar_hats_1t
write.csv(pi_bar_hats_1t, file = path_1t, row.names = TRUE )



#### test for the 2 optimal attention thresholds ####
pi_bar_hats_2t = matrix(0, length(genders), 12)
rownames(pi_bar_hats_2t) = genders
colnames(pi_bar_hats_2t) = c("pi_bar1_hat_lower_2t", "pi_bar1_hat_2t", "pi_bar1_hat_upper_2t",
                             "pi_bar2_hat_lower_2t", "pi_bar2_hat_2t", "pi_bar2_hat_upper_2t",
                             "pi_bar1_hat_lower_2t_wrch", "pi_bar1_hat_2t_wrch", "pi_bar1_hat_upper_2t_wrch",
                             "pi_bar2_hat_lower_2t_wrch", "pi_bar2_hat_2t_wrch", "pi_bar2_hat_upper_2t_wrch")

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    )
  
  # for graphs
  lowest_index = feasible_t[gender, "lowest_index"]
  next_lowest_index = feasible_t[gender, "next_lowest_index"]
  next_highest_index = feasible_t[gender, "next_highest_index"]
  highest_index = feasible_t[gender, "highest_index"]
  
  range1 = lowest_index:next_highest_index
  range2 = next_lowest_index:highest_index
  
  # apply grid search
  results <- find_2t(df_gender, split = gender, mode = "both", bootstrap = FALSE, country_FE = TRUE)
  SSRs_2t <- results[[1]]
  SSRs_2t_wrch <- results[[2]]
  
  
  # 2t
  SSR_min = min(SSRs_2t)
  
  mins = which(SSRs_2t == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_2t"] = pi_bar1_hat
  pi_bar_hats_2t[gender, "pi_bar2_hat_2t"] = pi_bar2_hat
  
  LR = dim(df_gender)[1]*(SSRs_2t - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_lower_2t"] = min(CI1)
  pi_bar_hats_2t[gender, "pi_bar2_hat_lower_2t"] = min(CI2)
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_upper_2t"] = max(CI1)
  pi_bar_hats_2t[gender, "pi_bar2_hat_upper_2t"] = max(CI2)
  
  LR_plot = LR
  LR_plot[!is.finite(LR_plot)] = NA
  LR_plot_sub = LR_plot[range1, range2]
  
  df_heat = expand.grid(
    pi_bar1 = pi_bars[range1],
    pi_bar2 = pi_bars[range2]
  )
  df_heat$LR = as.vector(LR_plot_sub)
  
  p <- ggplot(df_heat, aes(x = pi_bar1, y = pi_bar2, fill = LR)) +
    geom_tile() +
    geom_point(aes(x = pi_bar1_hat, y = pi_bar2_hat),
               color = "red", size = 3) +
    scale_fill_viridis_c(na.value = "white") +
    theme_minimal() +
    labs(
      title = paste("LR_2t ", gender_labels[gender]),
      x = expression(bar(pi)[1]),
      y = expression(bar(pi)[2]),
      fill = "LR"
    )
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_2t_", gender_labels[gender], ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
  
  
  # 2t_wrch
  SSR_min = min(SSRs_2t_wrch)
  
  mins = which(SSRs_2t_wrch == SSR_min, arr.ind = TRUE)
  nr_of_mins = dim(mins)[1]
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar1_hat = pi_bars[mins[median_min,1]]
  pi_bar2_hat = pi_bars[mins[median_min,2]]
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_2t_wrch"] = pi_bar1_hat
  pi_bar_hats_2t[gender, "pi_bar2_hat_2t_wrch"] = pi_bar2_hat
  
  LR = dim(df_gender)[1]*(SSRs_2t_wrch - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_lower_2t_wrch"] = min(CI1)
  pi_bar_hats_2t[gender, "pi_bar2_hat_lower_2t_wrch"] = min(CI2)
  
  pi_bar_hats_2t[gender, "pi_bar1_hat_upper_2t_wrch"] = max(CI1)
  pi_bar_hats_2t[gender, "pi_bar2_hat_upper_2t_wrch"] = max(CI2)
  
  
  LR_plot = LR
  LR_plot[!is.finite(LR_plot)] = NA
  LR_plot_sub = LR_plot[range1, range2]
  
  df_heat = expand.grid(
    pi_bar1 = pi_bars[range1],
    pi_bar2 = pi_bars[range2]
  )
  df_heat$LR = as.vector(LR_plot_sub)
  
  p <- ggplot(df_heat, aes(x = pi_bar1, y = pi_bar2, fill = LR)) +
    geom_tile() +
    geom_point(aes(x = pi_bar1_hat, y = pi_bar2_hat),
               color = "red", size = 3) +
    scale_fill_viridis_c(na.value = "white") +
    theme_minimal() +
    labs(
      title = paste("LR_2t_wrch ", gender_labels[gender]),
      x = expression(bar(pi)[1]),
      y = expression(bar(pi)[2]),
      fill = "LR"
    )
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_2t_wrch_", gender_labels[gender], ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
}

rownames(pi_bar_hats_2t) = gender_labels
pi_bar_hats_2t
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )

rm(df_heat)

############################################
#### Hansen bootstrapped threshold test ####
############################################

# in yhat muss country factor eingebaut werden

F_s = matrix(0, length(genders), B)
rownames(F_s) = genders

F_wrch_s = matrix(0, length(genders), B)
rownames(F_wrch_s) = genders

for (gender in genders) {
  df_gender <- df %>%
    filter(
      gender_var == gender
    )
  
  
  # 0t baseline
  df_gender_extension <- df_gender %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  
  m0 = lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
            factor(a0020),
          data = df_gender_extension, weights = wgt)
  
  res0 = resid(m0)
  beta0 = coef(m0)
  
  
  m0_wrch = lm(exp_infl_dm ~ 0 + 
                 reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
                 factor(a0020) + infl_tm1_X_FE_tm1_dm,
               data = df_gender_extension, weights = wgt)
  
  res0_wrch = resid(m0_wrch)
  beta0_wrch = coef(m0_wrch)
  
  
  ids = unique(df_gender_extension$a0010)
  n_ids = length(ids)
  T_obs = nrow(df_gender_extension)
  
  split_index = split(seq_len(nrow(df_gender_extension)), df_gender_extension$a0010)
  
  
  for (b in 1:B) {
    ### wild cluster bootstrap ###
    # we create a panel that follows by construction a linear model (no threshold)
    # but has the same serial correlated/ heteroskedastic error structure
    # to see how big F gets just by chance
    
    # create bootstrapped panel by drawing individuals and taking all available observations for them (cluster)
    boot_ids = sample(ids, size = n_ids, replace = TRUE)
    boot_rows = unlist(split_index[as.character(boot_ids)], use.names = FALSE)
    df_gender_bootst = df_gender_extension[boot_rows, ]
    
    # take errors of the models without thresholds and "mix them up"
    # mixing up means that individuals errors are all multiplied either by 1 or -1
    # this keep heteroskedasticity and serial correlation
    # (if we sample from c(1,1) we get p-values of 50%)
    v_draw = sample(c(-1,1), size = n_ids, replace = TRUE)
    v_vec = rep(v_draw, times = lengths(split_index[as.character(boot_ids)]))
    df_gender_bootst$res_star = v_vec * res0[boot_rows]
    df_gender_bootst$res_wrch_star = v_vec * res0_wrch[boot_rows]
    
    rownames(df_gender_bootst) = NULL
    
    nr_of_waves <- length(unique(df_gender_extension$a0030))
    
    df_gender_bootst <- df_gender_bootst %>%
      mutate(
        y_hat0 = 0 +
          beta0["reg1_lag_exp_infl_dm"] * reg1_lag_exp_infl_dm +
          beta0["reg1_FE_tm1_dm"] * reg1_FE_tm1_dm,
        
        exp_infl_dm = y_hat0 + res_star
      ) %>%
      group_by(a0030, a0020) %>%
      mutate(
        wgt = wgt / (sum(wgt) * nr_of_waves)
      ) %>%
      ungroup()
    
    df_gender_bootst_wrch <- df_gender_bootst %>%
      mutate(
        y_hat0 = 0 +
          beta0_wrch["reg1_lag_exp_infl_dm"] * reg1_lag_exp_infl_dm +
          beta0_wrch["reg1_FE_tm1_dm"] * reg1_FE_tm1_dm +
          beta0_wrch["infl_tm1_X_FE_tm1_dm"] * infl_tm1_X_FE_tm1_dm,
        
        exp_infl_dm = y_hat0 + res_wrch_star
      ) %>%
      group_by(a0030, a0020) %>%
      mutate(
        wgt = wgt / (sum(wgt) * nr_of_waves)
      ) %>%
      ungroup()
    
    # compute SSR0 for bootstrapped sample
    m0_star = lm(exp_infl_dm ~ 0 +
                   reg1_lag_exp_infl_dm + reg1_FE_tm1_dm,
                 data = df_gender_bootst, weights = wgt)
    
    SSR0_star = sum(df_gender_bootst$wgt * resid(m0_star)^2)
    
    m0_wrch_star = lm(exp_infl_dm ~ 0 +
                        reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
                        infl_tm1_X_FE_tm1_dm, 
                      data = df_gender_bootst_wrch, weights = wgt)
    
    SSR0_wrch_star = sum(df_gender_bootst_wrch$wgt * resid(m0_wrch_star)^2)
    
    # apply grid search to bootstrapped sample and get minimized SSR1
    results = find_1t(df_gender_bootst, mode = "1t", bootstrap = TRUE)
    SSR1_star = min(results[[1]])
    F_s[gender, b] = dim(df_gender_bootst)[1]*(SSR0_star - SSR1_star)/SSR1_star
    
    
    results = find_1t(df_gender_bootst_wrch, mode = "1t_wrch", bootstrap = TRUE)
    SSR1_wrch_star = min(results[[2]])
    F_wrch_s[gender, b] = dim(df_gender_bootst_wrch)[1]*(SSR0_wrch_star - SSR1_wrch_star)/SSR1_wrch_star
    
    
    
    print(paste("bootstrap", b, " for gender", gender, " completed"))
  }
  
}

rownames(F_s) = gender_labels
F_s
write.csv(F_s, file = path_F, row.names = TRUE)

rownames(F_wrch_s) = gender_labels
F_wrch_s
write.csv(F_wrch_s, file = path_F_wrch, row.names = TRUE)


############################################
#### model testing for given thresholds ####
############################################

# given the "optimal thresholds", investigate which models perform best
# (constant attention, smooth change, thresholds w/wo within regime change)

pi_bar_hats_1t = read.csv(path_1t)
pi_bar_hats_2t = read.csv(path_2t)[,2:13]
pi_bar_hats = data.frame(cbind(pi_bar_hats_1t, pi_bar_hats_2t)[, 2:19])
rownames(pi_bar_hats) = genders
pi_bar_hats

# F_s = read.csv(path_F)[,2:(B+1)]
# rownames(F_s) = genders
# F_s
# 
# F_wrch_s = read.csv(path_F_wrch)[,2:(B+1)]
# rownames(F_wrch_s) = genders
# F_wrch_s

reg1_vars = c("reg1_lag_exp_infl_dm", "reg1_FE_tm1_dm")
reg2_vars = c("reg2_lag_exp_infl_dm", "reg2_FE_tm1_dm")
reg3_vars = c("reg3_lag_exp_infl_dm", "reg3_FE_tm1_dm")
interaction_vars = c("infl_tm1_X_FE_tm1_dm")


results <- list()

for (gender in genders) {
  # setup result table
  results[[gender]] <- matrix(NA, 31, 6)
  
  rownames(results[[gender]]) <- c(
    "pi_bar_1", "pi_bar_1_CI_95", 
    "pi_bar_2", "pi_bar_2_CI_95",
    "slope_1", "SE_slope_1", 
    "slope_2", "SE_slope_2",
    "slope_3", "SE_slope_3",
    "gamma_1", "SE_gamma_1",
    "gamma_2", "SE_gamma_2",
    "gamma_3", "SE_gamma_3",
    "p:gamma_1=gamma_2", "p:gamma_1=gamma_2=gamma_3",
    "individuals",
    "n_obs","n1_share","n2_share","n3_share",
    "T_obs", "T1_share", "T2_share", "T3_share",
    "BIC", "SSR",
    "best_model",
    "p:t=0"
  )
  
  colnames(results[[gender]]) <- c(
    "0t", "0t_wrch", "1t", "1t_wrch", "2t", "2t_wrch"
  )
  
  # define the datasets
  df_gender <- df %>%
    filter(
      gender_var == gender
    )
  
  n_total <- nrow(df_gender)
  individuals <- length(unique(df_gender$a0010))
  T_total <- length(unique(df_gender$a0030))
  
  results[[gender]]["n_obs", ] <- n_total
  results[[gender]]["individuals", ] <- individuals
  results[[gender]]["T_obs", ] <- T_total
  
  # for plots
  # min_infl = min(cpi_EA4$infl_tm1, na.rm = TRUE)
  # max_infl = max(cpi_EA4$infl_tm1, na.rm = TRUE)
  
  
  ##########################
  ### 0 threshold models ###
  ##########################
  
  df_gender_extension <- df_gender %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[gender]]["n1_share", c("0t","0t_wrch")] <- 1
  results[[gender]]["T1_share", c("0t","0t_wrch")] <- 1
  
  #### 0t model ####
  m = lm(exp_infl_dm ~ 0 +
           reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
           factor(a0020), 
         data = df_gender_extension, weights = wgt)
  
  SSR0 = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "0t"] = n_total * log(SSR0/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "0t"] = SSR0
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_1", "0t"] = gamma_1
  results[[gender]]["SE_gamma_1", "0t"] = se_gamma_1
  
  
  
  #### 0t_wrch model ####
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
            factor(a0020) + infl_tm1_X_FE_tm1_dm, 
          data = df_gender_extension, weights = wgt)
  
  SSR0_wrch = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "0t_wrch"] = n_total * log(SSR0_wrch/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "0t_wrch"] = SSR0_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl = mean(cpi_EA4$infl_tm1, na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl)/(beta_sub[1])
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl)/x1, beta_sub, V_sub)
  
  # curve(
  #   (beta_sub[2] + beta_sub[4]*x) / (beta_sub[1] + beta_sub[3]*x),
  #   from = min_infl,
  #   to   = max_infl,
  #   xlab = "infl",
  #   ylab = "gamma_1"
  # )
  
  results[[gender]]["gamma_1", "0t_wrch"] = gamma_1
  results[[gender]]["SE_gamma_1", "0t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_1", "0t_wrch"] = slope
  results[[gender]]["SE_slope_1", "0t_wrch"] = se_slope
  
  
  
  #########################
  ### 1 threshold model ###
  #########################
  
  #### 1t model ####
  pi_bar_hat = pi_bar_hats[gender, "pi_bar_hat_1t"]
  results[[gender]]["pi_bar_1", "1t"] = pi_bar_hat
  pi_bar_hat = bring_to_qoq(pi_bar_hat)
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar_hat_lower_1t"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar_hat_upper_1t"],1)
  results[[gender]]["pi_bar_1_CI_95", "1t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  
  df_gender_extension <- df_gender %>% 
    mutate(
      reg2 = ifelse(infl_tm1 >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[gender]]["n1_share", "1t"] <- mean(df_gender_extension$reg1, na.rm = TRUE)
  results[[gender]]["n2_share", "1t"] <- mean(df_gender_extension$reg2, na.rm = TRUE)
  results[[gender]]["T1_share", "1t"] <- mean(cpi_EA4$infl_tm1 < pi_bar_hat, na.rm = TRUE)
  results[[gender]]["T2_share", "1t"] <- mean(cpi_EA4$infl_tm1 >= pi_bar_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
            factor(a0020), 
          data = df_gender_extension, weights = wgt)
  
  SSR1 = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "1t"] = n_total * log(SSR1/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "1t"] = SSR1
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_1", "1t"] = gamma_1
  results[[gender]]["SE_gamma_1", "1t"] = se_gamma_1
  
  # gamma 2
  vars = reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_2", "1t"] = gamma_2
  results[[gender]]["SE_gamma_2", "1t"] = se_gamma_2
  
  # H_0: gamma 1 = gamma 2
  vars = c(reg1_vars, reg2_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = gamma_2 - gamma_1
  se_H = deltamethod(~ (x4/x3) - (x2/x1), beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[gender]]["p:gamma_1=gamma_2", "1t"] = p_value
  
  # H_0: t=0
  F_obs = dim(df_gender_extension)[1]*(SSR0 - SSR1)/SSR1
  
  # p_value = mean(F_obs <= F_s[gender, ])
  
  results[[gender]]["p:t=0", "1t"] = F_obs
  
  
  
  #### 1t_wrch model ####
  pi_bar_hat = pi_bar_hats[gender, "pi_bar_hat_1t_wrch"]
  results[[gender]]["pi_bar_1", "1t_wrch"] = pi_bar_hat
  pi_bar_hat = bring_to_qoq(pi_bar_hat)
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar_hat_lower_1t_wrch"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar_hat_upper_1t_wrch"],1)
  results[[gender]]["pi_bar_1_CI_95", "1t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_gender_extension <- df_gender %>%
    mutate(
      reg2 = ifelse(infl_tm1 >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[gender]]["n1_share", "1t_wrch"] <- mean(df_gender_extension$reg1, na.rm = TRUE)
  results[[gender]]["n2_share", "1t_wrch"] <- mean(df_gender_extension$reg2, na.rm = TRUE)
  results[[gender]]["T1_share", "1t_wrch"] <- mean(cpi_EA4$infl_tm1 < pi_bar_hat, na.rm = TRUE)
  results[[gender]]["T2_share", "1t_wrch"] <- mean(cpi_EA4$infl_tm1 >= pi_bar_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
            factor(a0020) + infl_tm1_X_FE_tm1_dm, 
          data = df_gender_extension, weights = wgt)
  
  SSR1_wrch = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "1t_wrch"] = n_total * log(SSR1_wrch/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "1t_wrch"] = SSR1_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_1t_wrch = mean(cpi_EA4$infl_t[cpi_EA4$infl_tm1 < pi_bar_hat], na.rm = TRUE)
  m_infl2_1t_wrch = mean(cpi_EA4$infl_t[cpi_EA4$infl_tm1 >= pi_bar_hat], na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl1_1t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl1_1t_wrch)/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_1", "1t_wrch"] = gamma_1
  results[[gender]]["SE_gamma_1", "1t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_1", "1t_wrch"] = slope
  results[[gender]]["SE_slope_1", "1t_wrch"] = se_slope
  
  # gamma 2
  vars = c(reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl2_1t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl2_1t_wrch)/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_2", "1t_wrch"] = gamma_2
  results[[gender]]["SE_gamma_2", "1t_wrch"] = se_gamma_2
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_2", "1t_wrch"] = slope
  results[[gender]]["SE_slope_2", "1t_wrch"] = se_slope
  
  # H_0: gamma 1 = gamma 2
  vars = c(reg1_vars, reg2_vars, interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = gamma_2 - gamma_1
  se_H = deltamethod(~ ((x4+x5*m_infl2_1t_wrch)/x3) - ((x2+x5*m_infl1_1t_wrch)/x1), beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[gender]]["p:gamma_1=gamma_2", "1t_wrch"] = p_value
  
  # curve(
  #   ifelse(
  #     x >= pi_bar_hat,
  #     (beta_sub[4] + beta_sub[6]*x) / (beta_sub[3] + beta_sub[5]*x),
  #     (beta_sub[2] + beta_sub[6]*x) / (beta_sub[1] + beta_sub[5]*x)
  #   ),
  #   from = min_infl,
  #   to   = max_infl,
  #   # ylim = c(-1, 1),
  #   xlab = "infl",
  #   ylab = "gamma_1"
  # )
  
  # H_0: t=0
  F_wrch_obs = dim(df_gender_extension)[1]*(SSR0_wrch - SSR1_wrch)/SSR1_wrch
  
  # p_value = mean(F_wrch_obs <= F_wrch_s[gender, ])
  
  results[[gender]]["p:t=0", "1t_wrch"] = F_wrch_obs
  
  
  
  
  ##########################
  ### 2 thresholds model ###
  ##########################
  
  #### 2t ####
  pi_bar1_hat = pi_bar_hats[gender, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[gender, "pi_bar2_hat_2t"]
  results[[gender]]["pi_bar_1", "2t"] = pi_bar1_hat
  results[[gender]]["pi_bar_2", "2t"] = pi_bar2_hat
  pi_bar1_hat = bring_to_qoq(pi_bar1_hat)
  pi_bar2_hat = bring_to_qoq(pi_bar2_hat)
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar1_hat_lower_2t"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar1_hat_upper_2t"],1)
  results[[gender]]["pi_bar_1_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar2_hat_lower_2t"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar2_hat_upper_2t"],1)
  results[[gender]]["pi_bar_2_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_gender_extension <- df_gender %>% 
    mutate(
      reg3 = ifelse(infl_tm1 >= pi_bar2_hat, 1, 0),
      reg2 = ifelse(infl_tm1 >= pi_bar1_hat & infl_tm1 < pi_bar2_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar1_hat, 1, 0), 
      
      reg3_lag_exp_infl_dm = lag_exp_infl_dm * reg3,
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg3_FE_tm1_dm = FE_tm1_dm * reg3, 
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[gender]]["n1_share", "2t"] <- mean(df_gender_extension$reg1, na.rm = TRUE)
  results[[gender]]["n2_share", "2t"] <- mean(df_gender_extension$reg2, na.rm = TRUE)
  results[[gender]]["n3_share", "2t"] <- mean(df_gender_extension$reg3, na.rm = TRUE)
  results[[gender]]["T1_share", "2t"] <- mean(cpi_EA4$infl_tm1 < pi_bar1_hat, na.rm = TRUE)
  results[[gender]]["T2_share", "2t"] <- mean(cpi_EA4$infl_tm1 >= pi_bar1_hat & cpi_EA4$infl_tm1 < pi_bar2_hat, na.rm = TRUE)
  results[[gender]]["T3_share", "2t"] <- mean(cpi_EA4$infl_tm1 >= pi_bar2_hat, na.rm = TRUE)
  
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
            reg3_lag_exp_infl_dm + reg3_FE_tm1_dm +
            factor(a0020), 
          data = df_gender_extension, weights = wgt)
  
  SSR = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "2t"] = n_total * log(SSR/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "2t"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  # gamma 1
  vars = reg1_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = beta_sub[2]/beta_sub[1]
  se_gamma_1 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_1", "2t"] = gamma_1
  results[[gender]]["SE_gamma_1", "2t"] = se_gamma_1
  
  # gamma 2
  vars = reg2_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = beta_sub[2]/beta_sub[1]
  se_gamma_2 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_2", "2t"] = gamma_2
  results[[gender]]["SE_gamma_2", "2t"] = se_gamma_2
  
  # gamma 3
  vars = reg3_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_3 = beta_sub[2]/beta_sub[1]
  se_gamma_3 = deltamethod(~ x2/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_3", "2t"] = gamma_3
  results[[gender]]["SE_gamma_3", "2t"] = se_gamma_3
  
  # H_0: gamma 1 = gamma 2 = gamma 3
  vars = c(reg1_vars, reg2_vars, reg3_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = c(gamma_2 - gamma_1, gamma_3 - gamma_2)
  V_H <- deltamethod(
    list(
      ~ (x4/x3) - (x2/x1),
      ~ (x6/x5) - (x4/x3)
    ),
    beta_sub,
    V_sub,
    ses = FALSE
  )
  W = t(H) %*% solve(V_H) %*% H
  p_value = 1 - pchisq(W, df = 2)
  
  results[[gender]]["p:gamma_1=gamma_2=gamma_3", "2t"] = p_value
  
  
  
  #### 2t_wrch model ####
  pi_bar1_hat = pi_bar_hats[gender, "pi_bar1_hat_2t_wrch"]
  pi_bar2_hat = pi_bar_hats[gender, "pi_bar2_hat_2t_wrch"]
  results[[gender]]["pi_bar_1", "2t_wrch"] = pi_bar1_hat
  results[[gender]]["pi_bar_2", "2t_wrch"] = pi_bar2_hat
  pi_bar1_hat = bring_to_qoq(pi_bar1_hat)
  pi_bar2_hat = bring_to_qoq(pi_bar2_hat)
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar1_hat_lower_2t_wrch"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar1_hat_upper_2t_wrch"],1)
  results[[gender]]["pi_bar_1_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[gender, "pi_bar2_hat_lower_2t_wrch"],1)
  CI_upper = round(pi_bar_hats[gender, "pi_bar2_hat_upper_2t_wrch"],1)
  results[[gender]]["pi_bar_2_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_gender_extension <- df_gender %>% 
    mutate(
      reg3 = ifelse(infl_tm1 >= pi_bar2_hat, 1, 0),
      reg2 = ifelse(infl_tm1 >= pi_bar1_hat & infl_tm1 < pi_bar2_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar1_hat, 1, 0), 
      
      reg3_lag_exp_infl_dm = lag_exp_infl_dm * reg3,
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg3_FE_tm1_dm = FE_tm1_dm * reg3, 
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[gender]]["n1_share", "2t_wrch"] <- mean(df_gender_extension$reg1, na.rm = TRUE)
  results[[gender]]["n2_share", "2t_wrch"] <- mean(df_gender_extension$reg2, na.rm = TRUE)
  results[[gender]]["n3_share", "2t_wrch"] <- mean(df_gender_extension$reg3, na.rm = TRUE)
  results[[gender]]["T1_share", "2t_wrch"] <- mean(cpi_EA4$infl_tm1 < pi_bar1_hat, na.rm = TRUE)
  results[[gender]]["T2_share", "2t_wrch"] <- mean(cpi_EA4$infl_tm1 >= pi_bar1_hat & cpi_EA4$infl_tm1 < pi_bar2_hat, na.rm = TRUE)
  results[[gender]]["T3_share", "2t_wrch"] <- mean(cpi_EA4$infl_tm1 >= pi_bar2_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm +
            reg3_lag_exp_infl_dm + reg3_FE_tm1_dm +
            factor(a0020) + infl_tm1_X_FE_tm1_dm, 
          data = df_gender_extension, weights = wgt)
  
  SSR = sum(df_gender_extension$wgt * resid(m)^2)
  
  results[[gender]]["BIC", "2t_wrch"] = n_total * log(SSR/n_total) +  length(m$coefficients)*log(n_total)
  results[[gender]]["SSR", "2t_wrch"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_2t_wrch = mean(cpi_EA4$infl_t[cpi_EA4$infl_tm1 < pi_bar1_hat], na.rm = TRUE)
  m_infl2_2t_wrch = mean(cpi_EA4$infl_t[cpi_EA4$infl_tm1 >= pi_bar1_hat & cpi_EA4$infl_t < pi_bar2_hat], na.rm = TRUE)
  m_infl3_2t_wrch = mean(cpi_EA4$infl_t[cpi_EA4$infl_tm1 >= pi_bar2_hat], na.rm = TRUE)
  
  # gamma 1
  vars = c(reg1_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl1_2t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl1_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_1", "2t_wrch"] = gamma_1
  results[[gender]]["SE_gamma_1", "2t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_1", "2t_wrch"] = slope
  results[[gender]]["SE_slope_1", "2t_wrch"] = se_slope
  
  # gamma 2
  vars = c(reg2_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = (beta_sub[2]+beta_sub[3]*m_infl2_2t_wrch)/beta_sub[1]
  se_gamma_2 = deltamethod(~ (x2+x3*m_infl2_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_2", "2t_wrch"] = gamma_2
  results[[gender]]["SE_gamma_2", "2t_wrch"] = se_gamma_2
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_2", "2t_wrch"] = slope
  results[[gender]]["SE_slope_2", "2t_wrch"] = se_slope
  
  # gamma 3
  vars = c(reg3_vars,interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_3 = (beta_sub[2]+beta_sub[3]*m_infl3_2t_wrch)/beta_sub[1]
  se_gamma_3 = deltamethod(~ (x2+x3*m_infl3_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[gender]]["gamma_3", "2t_wrch"] = gamma_3
  results[[gender]]["SE_gamma_3", "2t_wrch"] = se_gamma_3
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[gender]]["slope_3", "2t_wrch"] = slope
  results[[gender]]["SE_slope_3", "2t_wrch"] = se_slope
  
  # H_0: gamma 1 = gamma 2 = gamma 3
  vars = c(reg1_vars, reg2_vars, reg3_vars, interaction_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = c(gamma_2 - gamma_1, gamma_3 - gamma_2)
  V_H <- deltamethod(
    list(
      ~ ((x4+x7*m_infl2_2t_wrch)/x3) - ((x2+x7*m_infl1_2t_wrch)/x1),
      ~ ((x6+x7*m_infl3_2t_wrch)/x5) - ((x4+x7*m_infl2_2t_wrch)/x3)
    ),
    beta_sub,
    V_sub,
    ses = FALSE
  )
  W = t(H) %*% solve(V_H) %*% H
  p_value = 1 - pchisq(W, df = 2)
  
  results[[gender]]["p:gamma_1=gamma_2=gamma_3", "2t_wrch"] = p_value
  
  # curve(
  #   ifelse(
  #     x < pi_bar1_hat,
  #     (beta_sub[2] + beta_sub[8]*x) / (beta_sub[1] + beta_sub[7]*x),
  #     ifelse(
  #       x < pi_bar2_hat,
  #       (beta_sub[4] + beta_sub[8]*x) / (beta_sub[3] + beta_sub[7]*x),
  #       (beta_sub[6] + beta_sub[8]*x) / (beta_sub[5] + beta_sub[7]*x)
  #     )
  #   ),
  #   from = min_infl,
  #   to   = max_infl,
  #   # ylim = c(-1, 1),
  #   xlab = "infl",
  #   ylab = "gamma"
  # )
  
  
  
  
  # determine best model based on BIC
  best_model <- which(results[[gender]]["BIC",] == min(as.numeric(results[[gender]]["BIC",])))
  results[[gender]]["best_model", best_model] = "X"
  
  
  # round values (not so straight forward because the threshold intervals are non-numeric)
  mat = results[[gender]]
  
  is_num =
    apply(mat, c(1,2), function(x) !is.na(suppressWarnings(as.numeric(x))))
  
  mat[is_num] = round(as.numeric(mat[is_num]), 4)
  
  results[[gender]] = mat
}

names(results) <- gender_labels

write.xlsx(results,
           rowNames = TRUE,
           file = path_result_table,
           overwrite = TRUE)


