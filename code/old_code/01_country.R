
output_path = file.path(base_output_path, paste0("countries"))
graphics_path = file.path(output_path, paste0("graphics"))
path_1t = file.path(output_path, paste0("pi_bar_hats_1t.csv"))
path_2t = file.path(output_path, paste0("pi_bar_hats_2t.csv"))
path_feasible = file.path(output_path, paste0("feasible_t.csv"))
path_F = file.path(output_path, paste0("bootstrap_F.csv"))
path_F_wrch = file.path(output_path, paste0("bootstrap_F_wrch.csv"))
path_result_table = file.path(output_path, paste0("results_table.xlsx"))

# scale wave in each country-wave s.t. sum = 1 over all waves (so each wave has the same weight)
df <- df_origin %>%
  group_by(a0030, a0020) %>%
  mutate(
    wgt = wgt / (sum(wgt) * nr_of_waves)
  ) %>%
  ungroup()

obs_per_wave_using <- df_origin %>%
  group_by(a0030, a0020) %>%
  summarise(n_obs = n(), .groups = "drop") %>%
  arrange(a0020, a0030) %>%
  mutate(
    date = as.Date("2020-01-01") + months(as.numeric(a0030) - 1),
  )

p <- obs_per_wave_using %>%
  ggplot(aes(x = date, y = n_obs, color = a0020)) +
  geom_line(size = 0.7, lty="dotdash") +
  labs(
    x = NULL,
    y = "number of observations",
    color = "Country"
  ) +
  scale_x_date(
    date_breaks = "12 months",
    date_labels = "%Y-%m"
  ) +
  theme_minimal()

ggsave(
  filename = file.path(graphics_path, paste0("nr_of_observations_ts.png")),
  plot = p,
  width = 8,
  height = 5,
  dpi = 300
)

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
    )
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  # 1t
  lowest_index <- NA
  highest_index <- NA
  
  for (i in 1:length(pi_bars)) { # check which is the lowest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = bring_to_qoq(pi_bar_0)

    p1 <- mean(df_country$infl_tm1 < pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_country$infl_tm1 < pi_bar_0, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
      lowest_index <- i
      break
    }
  }
  
  for (i in length(pi_bars):1) { # check which is the highest possible threshold
    pi_bar_0 = pi_bars[i]
    pi_bar_0 = bring_to_qoq(pi_bar_0)

    p1 <- mean(df_country$infl_tm1 >= pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_country$infl_tm1 >= pi_bar_0, na.rm = TRUE)
    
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

    p1 <- mean(df_country$infl_tm1 >= pi_bar_lower_bound & df_country$infl_tm1 < pi_bar_0, na.rm = TRUE)
    p2 <- mean(cpi_country$infl_tm1 >= pi_bar_lower_bound & cpi_country$infl_tm1 < pi_bar_0, na.rm = TRUE)
    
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
    
    p1 <- mean(df_country$infl_tm1 >= pi_bar_0 & df_country$infl_tm1 < pi_bar_upper_bound, na.rm = TRUE)
    p2 <- mean(cpi_country$infl_tm1 >= pi_bar_0 & cpi_country$infl_tm1 < pi_bar_upper_bound, na.rm = TRUE)
    
    if (p1 >= minimum_share_in_reg & p2 >= minimum_share_in_reg) {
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
    )
  
  # for graphs
  lowest_index = feasible_t[country, "lowest_index"]
  highest_index = feasible_t[country, "highest_index"]
  range = lowest_index:highest_index
  
  # apply grid search
  results <- find_1t(df_country, split = country, mode = "both", bootstrap = FALSE)
  SSRs_1t <- results[[1]]
  SSRs_1t_wrch <- results[[2]]
  
  # 1t
  SSR_min = min(SSRs_1t)
  
  mins = which(SSRs_1t == SSR_min, arr.ind = TRUE)
  nr_of_mins = length(mins)
  median_min = ceiling(nr_of_mins/2)
  
  pi_bar_hat = pi_bars[mins[median_min]]
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t"] = round(pi_bar_hat, 1)
  
  LR = dim(df_country)[1]*(SSRs_1t - SSR_min)/SSR_min
  CI = round(pi_bars[LR <= crit_LR_95], 1)
  
  pi_bar_hats_1t[country, "pi_bar_hat_lower_1t"] = min(CI)
  pi_bar_hats_1t[country, "pi_bar_hat_upper_1t"] = max(CI)
  
  
  p <- ggplot(data.frame(pi_bars[range], LR[range]), aes(x=pi_bars[range], y=LR[range])) +
    geom_line() +
    geom_vline(xintercept=pi_bar_hat, color="red") +
    geom_vline(xintercept=c(min(CI),max(CI)), color="blue", linetype="dashed") +
    geom_hline(yintercept=crit_LR_95, color="darkgrey", linetype="dotdash") +
    labs(
      title = paste("LR_1t ", country),
      x = "annualized qoq inflation",
      y = "LR"
    ) +
    theme_minimal()
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_1t_", country, ".png")),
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
  
  pi_bar_hats_1t[country, "pi_bar_hat_1t_wrch"] = round(pi_bar_hat, 1)
  
  LR = dim(df_country)[1]*(SSRs_1t_wrch - SSR_min)/SSR_min
  CI = round(pi_bars[LR <= crit_LR_95], 1)
  
  pi_bar_hats_1t[country, "pi_bar_hat_lower_1t_wrch"] = min(CI)
  pi_bar_hats_1t[country, "pi_bar_hat_upper_1t_wrch"] = max(CI)
  
  
  p <- ggplot(data.frame(pi_bars[range], LR[range]), aes(x=pi_bars[range], y=LR[range])) +
    geom_line() +
    geom_vline(xintercept=pi_bar_hat, color="red") +
    geom_vline(xintercept=c(min(CI),max(CI)), color="blue", linetype="dashed") +
    geom_hline(yintercept=crit_LR_95, color="darkgrey", linetype="dotdash") +
    labs(
      title = paste("LR_1t_wrch ", country),
      x = "annualized qoq inflation",
      y = "LR"
    ) +
    theme_minimal()
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_1t_wrch_", country, ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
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
    )
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  # for graphs
  lowest_index = feasible_t[country, "lowest_index"]
  next_lowest_index = feasible_t[country, "next_lowest_index"]
  next_highest_index = feasible_t[country, "next_highest_index"]
  highest_index = feasible_t[country, "highest_index"]
  
  range1 = lowest_index:next_highest_index
  range2 = next_lowest_index:highest_index
  
  # apply grid search
  results <- find_2t(df_country, split = country, mode = "both", bootstrap = FALSE)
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
      title = paste("LR_2t ", country),
      x = expression(bar(pi)[1]),
      y = expression(bar(pi)[2]),
      fill = "LR"
    )
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_2t_", country, ".png")),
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
  
  pi_bar_hats_2t[country, "pi_bar1_hat_2t_wrch"] = pi_bar1_hat
  pi_bar_hats_2t[country, "pi_bar2_hat_2t_wrch"] = pi_bar2_hat
  
  LR = dim(df_country)[1]*(SSRs_2t_wrch - SSR_min)/SSR_min
  CI1 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,1]]
  CI2 = pi_bars[which(LR <= crit_LR_95, arr.ind = TRUE)[,2]]
  
  pi_bar_hats_2t[country, "pi_bar1_hat_lower_2t_wrch"] = min(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_lower_2t_wrch"] = min(CI2)
  
  pi_bar_hats_2t[country, "pi_bar1_hat_upper_2t_wrch"] = max(CI1)
  pi_bar_hats_2t[country, "pi_bar2_hat_upper_2t_wrch"] = max(CI2)
  
  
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
      title = paste("LR_2t_wrch ", country),
      x = expression(bar(pi)[1]),
      y = expression(bar(pi)[2]),
      fill = "LR"
    )
  
  ggsave(filename = file.path(graphics_path, paste0("LRs_2t_wrch_", country, ".png")),
         plot = p,
         width = 8,
         height = 5,
         dpi = 300
  )
  
}

pi_bar_hats_2t
write.csv(pi_bar_hats_2t, file = path_2t, row.names = TRUE )

rm(df_heat)

############################################
#### Hansen bootstrapped threshold test ####
############################################

F_s = matrix(0, length(countries), B)
rownames(F_s) = countries

F_wrch_s = matrix(0, length(countries), B)
rownames(F_wrch_s) = countries

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    )
    
  
  # 0t baseline
  df_country_extension <- df_country %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  

  m0 = lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm,
          data = df_country_extension, weights = wgt)

  res0 = resid(m0)
  beta0 = coef(m0)
  
  
  m0_wrch = lm(exp_infl_dm ~ 0 + 
                 reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
                 infl_tm1_X_FE_tm1_dm,
               data = df_country_extension, weights = wgt)
  
  res0_wrch = resid(m0_wrch)
  beta0_wrch = coef(m0_wrch)
  
  
  ids = unique(df_country_extension$a0010)
  n_ids = length(ids)
  T_obs = nrow(df_country_extension)
  
  split_index = split(seq_len(nrow(df_country_extension)), df_country_extension$a0010)
  
  
  for (b in 1:B) {
    # create bootstrapped panel by drawing individuals and taking all available observations for them (cluster)
    boot_ids = sample(ids, size = n_ids, replace = TRUE)
    boot_rows = unlist(split_index[as.character(boot_ids)], use.names = FALSE)
    df_country_bootst = df_country_extension[boot_rows, ]
    
    # take errors of the models without thresholds and "mix them up"
    # mixing up means that individuals errors are all multiplied either by 1 or -1
    # this keep heteroskedasticity and serial correlation
    v_draw = sample(c(-1,1), size = n_ids, replace = TRUE)
    v_vec = rep(v_draw, times = lengths(split_index[as.character(boot_ids)]))
    df_country_bootst$res_star = v_vec * res0[boot_rows]
    df_country_bootst$res_wrch_star = v_vec * res0_wrch[boot_rows]
    
    rownames(df_country_bootst) = NULL

    nr_of_waves <- length(unique(df_country_extension$a0030))
    
    df_country_bootst <- df_country_bootst %>%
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
    
    df_country_bootst_wrch <- df_country_bootst %>%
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
                 data = df_country_bootst, weights = wgt)

    SSR0_star = sum(df_country_bootst$wgt * resid(m0_star)^2)
    
    m0_wrch_star = lm(exp_infl_dm ~ 0 +
                        reg1_lag_exp_infl_dm + reg1_FE_tm1_dm +
                        infl_tm1_X_FE_tm1_dm, 
                      data = df_country_bootst_wrch, weights = wgt)
    
    SSR0_wrch_star = sum(df_country_bootst_wrch$wgt * resid(m0_wrch_star)^2)
    
    # apply grid search to bootstrapped sample and get minimized SSR1
    results = find_1t(df_country_bootst, split = country, mode = "1t", bootstrap = TRUE)
    SSR1_star = min(results[[1]])
    F_s[country, b] = dim(df_country_bootst)[1]*(SSR0_star - SSR1_star)/SSR1_star
    
    
    results = find_1t(df_country_bootst_wrch, split = country, mode = "1t_wrch", bootstrap = TRUE)
    SSR1_wrch_star = min(results[[2]])
    F_wrch_s[country, b] = dim(df_country_bootst_wrch)[1]*(SSR0_wrch_star - SSR1_wrch_star)/SSR1_wrch_star
    
    
    
    print(paste("bootstrap", b, " for country", country, " completed"))
  }
  
}

F_s
# write.csv(F_s, file = path_F, row.names = TRUE)

F_wrch_s
# write.csv(F_wrch_s, file = path_F_wrch, row.names = TRUE)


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

# F_s = read.csv(path_F)[,2:(B+1)]
# rownames(F_s) = countries
# F_s
# 
# F_wrch_s = read.csv(path_F_wrch)[,2:(B+1)]
# rownames(F_wrch_s) = countries
# F_wrch_s

reg1_vars = c("reg1_lag_exp_infl_dm", "reg1_FE_tm1_dm")
reg1_wrch_vars = c("reg1_lag_exp_infl_dm", "reg1_FE_tm1_dm", "reg1_infl_tm1_X_FE_tm1_dm")
reg2_vars = c("reg2_lag_exp_infl_dm", "reg2_FE_tm1_dm")
reg2_wrch_vars = c("reg2_lag_exp_infl_dm", "reg2_FE_tm1_dm", "reg2_infl_tm1_X_FE_tm1_dm")
reg3_vars = c("reg3_lag_exp_infl_dm", "reg3_FE_tm1_dm")
reg3_wrch_vars = c("reg3_lag_exp_infl_dm", "reg3_FE_tm1_dm", "reg3_infl_tm1_X_FE_tm1_dm")

results <- list()

for (country in countries) {
  # setup result table
  results[[country]] <- matrix(NA, 31, 6)
  
  rownames(results[[country]]) <- c(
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
  
  colnames(results[[country]]) <- c(
    "0t", "0t_wrch", "1t", "1t_wrch", "2t", "2t_wrch"
  )
  
  # define the datasets
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  n_total <- nrow(df_country)
  individuals <- length(unique(df_country$a0010))
  T_total <- length(unique(df_country$a0030))

  results[[country]]["n_obs", ] <- n_total
  results[[country]]["individuals", ] <- individuals
  results[[country]]["T_obs", ] <- T_total
  

  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  # for plots
  # min_infl = min(cpi_country$infl_tm1, na.rm = TRUE)
  # max_infl = max(cpi_country$infl_tm1, na.rm = TRUE)
    
  
  ##########################
  ### 0 threshold models ###
  ##########################
  
  df_country_extension <- df_country %>% # not really necessary but simplifies notation later on
    mutate(
      reg1 = 1, 
      
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg1_FE_tm1_dm = FE_tm1_dm * reg1,
      
      reg1_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg1
    )
  
  results[[country]]["n1_share", c("0t","0t_wrch")] <- 1
  results[[country]]["T1_share", c("0t","0t_wrch")] <- 1
  
  #### 0t model ####
  m = lm(exp_infl_dm ~ 0 +
           reg1_lag_exp_infl_dm + reg1_FE_tm1_dm, 
         data = df_country_extension, weights = wgt)
  
  SSR0 = sum(df_country_extension$wgt * resid(m)^2)
  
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
  
  
  
  #### 0t_wrch model ####
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + reg1_infl_tm1_X_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  SSR0_wrch = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "0t_wrch"] = individuals * log(SSR0_wrch) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "0t_wrch"] = SSR0_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl = mean(cpi_country$infl_tm1, na.rm = TRUE)
  
  # gamma 1
  vars = reg1_wrch_vars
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
  
  results[[country]]["gamma_1", "0t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "0t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_1", "0t_wrch"] = slope
  results[[country]]["SE_slope_1", "0t_wrch"] = se_slope
  
  
  
  #########################
  ### 1 threshold model ###
  #########################
  
  #### 1t model ####
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t"]
  results[[country]]["pi_bar_1", "1t"] = pi_bar_hat
  pi_bar_hat = bring_to_qoq(pi_bar_hat)

  CI_lower = round(pi_bar_hats[country, "pi_bar_hat_lower_1t"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_hat_upper_1t"],1)
  results[[country]]["pi_bar_1_CI_95", "1t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  
  df_country_extension <- df_country %>% 
    mutate(
      reg2 = ifelse(infl_tm1 >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1
    )
  
  results[[country]]["n1_share", "1t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "1t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["T1_share", "1t"] <- mean(cpi_country$infl_tm1 < pi_bar_hat, na.rm = TRUE)
  results[[country]]["T2_share", "1t"] <- mean(cpi_country$infl_tm1 >= pi_bar_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  SSR1 = sum(df_country_extension$wgt * resid(m)^2)
  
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
  se_H = deltamethod(~ (x4/x3) - (x2/x1), beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[country]]["p:gamma_1=gamma_2", "1t"] = p_value
  
  # H_0: t=0
  F_obs = dim(df_country_extension)[1]*(SSR0 - SSR1)/SSR1
  
  p_value = mean(F_obs <= F_s[country, ])
  
  results[[country]]["p:t=0", "1t"] = p_value
  
  
  
  #### 1t_wrch model ####
  pi_bar_hat = pi_bar_hats[country, "pi_bar_hat_1t_wrch"]
  results[[country]]["pi_bar_1", "1t_wrch"] = pi_bar_hat
  pi_bar_hat = bring_to_qoq(pi_bar_hat)
  
  CI_lower = round(pi_bar_hats[country, "pi_bar_hat_lower_1t_wrch"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar_hat_upper_1t_wrch"],1)
  results[[country]]["pi_bar_1_CI_95", "1t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>%
    mutate(
      reg2 = ifelse(infl_tm1 >= pi_bar_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar_hat, 1, 0), 
      
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1,
      
      reg2_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg2,
      reg1_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg1
    )
  
  results[[country]]["n1_share", "1t_wrch"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "1t_wrch"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["T1_share", "1t_wrch"] <- mean(cpi_country$infl_tm1 < pi_bar_hat, na.rm = TRUE)
  results[[country]]["T2_share", "1t_wrch"] <- mean(cpi_country$infl_tm1 >= pi_bar_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + reg1_infl_tm1_X_FE_tm1_dm +
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + reg2_infl_tm1_X_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  
  SSR1_wrch = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "1t_wrch"] = individuals * log(SSR1_wrch) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "1t_wrch"] = SSR1_wrch
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_1t_wrch = mean(cpi_country$infl_t[cpi_country$infl_tm1 < pi_bar_hat], na.rm = TRUE)
  m_infl2_1t_wrch = mean(cpi_country$infl_t[cpi_country$infl_tm1 >= pi_bar_hat], na.rm = TRUE)
  
  # gamma 1
  vars = reg1_wrch_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl1_1t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl1_1t_wrch)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_1", "1t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "1t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_1", "1t_wrch"] = slope
  results[[country]]["SE_slope_1", "1t_wrch"] = se_slope
  
  # gamma 2
  vars = reg2_wrch_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl2_1t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl2_1t_wrch)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_2", "1t_wrch"] = gamma_2
  results[[country]]["SE_gamma_2", "1t_wrch"] = se_gamma_2
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_2", "1t_wrch"] = slope
  results[[country]]["SE_slope_2", "1t_wrch"] = se_slope
  
  # H_0: gamma 1 = gamma 2
  vars = c(reg1_wrch_vars, reg2_wrch_vars)
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = gamma_2 - gamma_1
  se_H = deltamethod(~ ((x5+x6*m_infl2_1t_wrch)/x4) - ((x2+x3*m_infl1_1t_wrch)/x1), beta_sub, V_sub)
  
  t_stat = H / se_H
  p_value = 2 * (1 - pnorm(abs(t_stat)))
  
  results[[country]]["p:gamma_1=gamma_2", "1t_wrch"] = p_value
  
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
  F_wrch_obs = dim(df_country_extension)[1]*(SSR0_wrch - SSR1_wrch)/SSR1_wrch
  
  p_value = mean(F_wrch_obs <= F_wrch_s[country, ])
  
  results[[country]]["p:t=0", "1t_wrch"] = p_value
  
  
  
  
  ##########################
  ### 2 thresholds model ###
  ##########################
  
  #### 2t ####
  pi_bar1_hat = pi_bar_hats[country, "pi_bar1_hat_2t"]
  pi_bar2_hat = pi_bar_hats[country, "pi_bar2_hat_2t"]
  results[[country]]["pi_bar_1", "2t"] = pi_bar1_hat
  results[[country]]["pi_bar_2", "2t"] = pi_bar2_hat
  pi_bar1_hat = bring_to_qoq(pi_bar1_hat)
  pi_bar2_hat = bring_to_qoq(pi_bar2_hat)
  
  CI_lower = round(pi_bar_hats[country, "pi_bar1_hat_lower_2t"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar1_hat_upper_2t"],1)
  results[[country]]["pi_bar_1_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[country, "pi_bar2_hat_lower_2t"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar2_hat_upper_2t"],1)
  results[[country]]["pi_bar_2_CI_95", "2t"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>% 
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
  
  results[[country]]["n1_share", "2t"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "2t"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "2t"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  results[[country]]["T1_share", "2t"] <- mean(cpi_country$infl_tm1 < pi_bar1_hat, na.rm = TRUE)
  results[[country]]["T2_share", "2t"] <- mean(cpi_country$infl_tm1 >= pi_bar1_hat & cpi_country$infl_tm1 < pi_bar2_hat, na.rm = TRUE)
  results[[country]]["T3_share", "2t"] <- mean(cpi_country$infl_tm1 >= pi_bar2_hat, na.rm = TRUE)
  
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + 
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + 
            reg3_lag_exp_infl_dm + reg3_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt * resid(m)^2)
  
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
      ~ (x4/x3) - (x2/x1),
      ~ (x6/x5) - (x4/x3)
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
  pi_bar1_hat = bring_to_qoq(pi_bar1_hat)
  pi_bar2_hat = bring_to_qoq(pi_bar2_hat)
  
  CI_lower = round(pi_bar_hats[country, "pi_bar1_hat_lower_2t_wrch"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar1_hat_upper_2t_wrch"],1)
  results[[country]]["pi_bar_1_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  CI_lower = round(pi_bar_hats[country, "pi_bar2_hat_lower_2t_wrch"],1)
  CI_upper = round(pi_bar_hats[country, "pi_bar2_hat_upper_2t_wrch"],1)
  results[[country]]["pi_bar_2_CI_95", "2t_wrch"] = paste("(", CI_lower, ",", CI_upper, ")")
  
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(infl_tm1 >= pi_bar2_hat, 1, 0),
      reg2 = ifelse(infl_tm1 >= pi_bar1_hat & infl_tm1 < pi_bar2_hat, 1, 0), 
      reg1 = ifelse(infl_tm1 < pi_bar1_hat, 1, 0), 
      
      reg3_lag_exp_infl_dm = lag_exp_infl_dm * reg3,
      reg2_lag_exp_infl_dm = lag_exp_infl_dm * reg2, 
      reg1_lag_exp_infl_dm = lag_exp_infl_dm * reg1, 
      
      reg3_FE_tm1_dm = FE_tm1_dm * reg3, 
      reg2_FE_tm1_dm = FE_tm1_dm * reg2, 
      reg1_FE_tm1_dm = FE_tm1_dm * reg1,
      
      reg3_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg3,
      reg2_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg2,
      reg1_infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1_dm * reg1
    )
  
  results[[country]]["n1_share", "2t_wrch"] <- mean(df_country_extension$reg1, na.rm = TRUE)
  results[[country]]["n2_share", "2t_wrch"] <- mean(df_country_extension$reg2, na.rm = TRUE)
  results[[country]]["n3_share", "2t_wrch"] <- mean(df_country_extension$reg3, na.rm = TRUE)
  results[[country]]["T1_share", "2t_wrch"] <- mean(cpi_country$infl_tm1 < pi_bar1_hat, na.rm = TRUE)
  results[[country]]["T2_share", "2t_wrch"] <- mean(cpi_country$infl_tm1 >= pi_bar1_hat & cpi_country$infl_tm1 < pi_bar2_hat, na.rm = TRUE)
  results[[country]]["T3_share", "2t_wrch"] <- mean(cpi_country$infl_tm1 >= pi_bar2_hat, na.rm = TRUE)
  
  m <- lm(exp_infl_dm ~ 0 +
            reg1_lag_exp_infl_dm + reg1_FE_tm1_dm + reg1_infl_tm1_X_FE_tm1_dm +
            reg2_lag_exp_infl_dm + reg2_FE_tm1_dm + reg2_infl_tm1_X_FE_tm1_dm +
            reg3_lag_exp_infl_dm + reg3_FE_tm1_dm + reg3_infl_tm1_X_FE_tm1_dm, 
          data = df_country_extension, weights = wgt)
  
  SSR = sum(df_country_extension$wgt * resid(m)^2)
  
  results[[country]]["BIC", "2t_wrch"] = individuals * log(SSR) +  length(m$coefficients)*log(individuals)
  results[[country]]["SSR", "2t_wrch"] = SSR
  
  beta = m$coefficients
  V = vcovCL(m, cluster = ~ a0010)
  
  m_infl1_2t_wrch = mean(cpi_country$infl_t[cpi_country$infl_tm1 < pi_bar1_hat], na.rm = TRUE)
  m_infl2_2t_wrch = mean(cpi_country$infl_t[cpi_country$infl_tm1 >= pi_bar1_hat & cpi_country$infl_t < pi_bar2_hat], na.rm = TRUE)
  m_infl3_2t_wrch = mean(cpi_country$infl_t[cpi_country$infl_tm1 >= pi_bar2_hat], na.rm = TRUE)
  
  # gamma 1
  vars = reg1_wrch_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_1 = (beta_sub[2]+beta_sub[3]*m_infl1_2t_wrch)/beta_sub[1]
  se_gamma_1 = deltamethod(~ (x2+x3*m_infl1_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_1", "2t_wrch"] = gamma_1
  results[[country]]["SE_gamma_1", "2t_wrch"] = se_gamma_1
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_1", "2t_wrch"] = slope
  results[[country]]["SE_slope_1", "2t_wrch"] = se_slope
  
  # gamma 2
  vars = reg2_wrch_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_2 = (beta_sub[2]+beta_sub[3]*m_infl2_2t_wrch)/beta_sub[1]
  se_gamma_2 = deltamethod(~ (x2+x3*m_infl2_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_2", "2t_wrch"] = gamma_2
  results[[country]]["SE_gamma_2", "2t_wrch"] = se_gamma_2
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_2", "2t_wrch"] = slope
  results[[country]]["SE_slope_2", "2t_wrch"] = se_slope
  
  # gamma 3
  vars = reg3_wrch_vars
  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  gamma_3 = (beta_sub[2]+beta_sub[3]*m_infl3_2t_wrch)/beta_sub[1]
  se_gamma_3 = deltamethod(~ (x2+x3*m_infl3_2t_wrch)/x1, beta_sub, V_sub)
  
  results[[country]]["gamma_3", "2t_wrch"] = gamma_3
  results[[country]]["SE_gamma_3", "2t_wrch"] = se_gamma_3
  
  slope = beta_sub[3]/beta_sub[1]
  se_slope = deltamethod(~ x3/x1, beta_sub, V_sub)
  
  results[[country]]["slope_3", "2t_wrch"] = slope
  results[[country]]["SE_slope_3", "2t_wrch"] = se_slope
  
  # H_0: gamma 1 = gamma 2 = gamma 3
  vars = c(reg1_wrch_vars, reg2_wrch_vars, reg3_wrch_vars)

  beta_sub = beta[vars]
  V_sub = V[vars, vars]
  
  H = c(gamma_2 - gamma_1, gamma_3 - gamma_2)
  V_H <- deltamethod(
    list(
      ~ ((x5+x6*m_infl2_2t_wrch)/x4) - ((x2+x3*m_infl1_2t_wrch)/x1),
      ~ ((x8+x9*m_infl3_2t_wrch)/x7) - ((x5+x6*m_infl2_2t_wrch)/x4)
    ),
    beta_sub,
    V_sub,
    ses = FALSE
  )
  W = t(H) %*% solve(V_H) %*% H
  p_value = 1 - pchisq(W, df = 2)
  
  results[[country]]["p:gamma_1=gamma_2=gamma_3", "2t_wrch"] = p_value
  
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
  best_model <- which(results[[country]]["BIC",] == min(as.numeric(results[[country]]["BIC",])))
  results[[country]]["best_model", best_model] = "X"
  
  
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


