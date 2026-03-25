
output_path = file.path(base_output_path, paste0("countries"))
graphics_path = file.path(output_path, paste0("graphics"))

window_length = 12 # in months/ survey waves
t_index = (min(df$a0030)+window_length-1):max(df$a0030)

# scale wave in each country-wave s.t. sum = 1 over all waves (so each wave has the same weight)
df <- df_origin %>%
  group_by(a0030, a0020) %>%
  mutate(
    wgt = wgt / (sum(wgt) * nr_of_waves)
  ) %>%
  ungroup()

# no interaction with inflation
for (country in countries) {
  results <- matrix(0, length(t_index), 9)
  colnames(results) <- c("country", "t", "gamma", "gamma_se", "beta1", "beta1_se", "beta2", "beta2_se", "mean_infl")
  results[, "country"] = country
  results[, "t"] = t_index
  
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  for (t in t_index) {

    df_country_extension <- df_country %>%
      filter(
        a0030 > t - window_length,
        a0030 <= t
      )
    
    cpi_country_extension <- cpi_country %>%
      filter(
        a0030 > t - window_length,
        a0030 <= t
      )

    m = lm(exp_infl_dm ~ 0 +
             lag_exp_infl_dm + FE_tm1_dm, 
           data = df_country_extension, weights = wgt)
    
    beta = m$coefficients
    V = vcovCL(m, cluster = ~ a0010)
    
    results[t-t_index[1]+1, "beta1"] = beta["lag_exp_infl_dm"]
    results[t-t_index[1]+1, "beta1_se"] = sqrt(V["lag_exp_infl_dm", "lag_exp_infl_dm"])
    
    results[t-t_index[1]+1, "beta2"] = beta["FE_tm1_dm"]
    results[t-t_index[1]+1, "beta2_se"] = sqrt(V["FE_tm1_dm", "FE_tm1_dm"])

    vars = c("lag_exp_infl_dm", "FE_tm1_dm")
    beta_sub = beta[vars]
    V_sub = V[vars, vars]
    
    gamma = beta_sub[2]/beta_sub[1]
    gamma_se = deltamethod(~ x2/x1, beta_sub, V_sub)

    results[t-t_index[1]+1, "gamma"] = gamma
    results[t-t_index[1]+1, "gamma_se"] = gamma_se
    
    mean_infl = mean(cpi_country_extension$infl_tm1, na.rm = TRUE)
    results[t-t_index[1]+1, "mean_infl"] = mean_infl

    print(paste("window ", t, " for country ", country, " completed"))
  }

  results = as.data.frame(results)
  
  results <- results %>%
    mutate(
      date = as.Date("2020-01-01") + months(as.numeric(results$t) - 1),
      beta1 = as.numeric(beta1),
      beta1_se = as.numeric(beta1_se),
      beta2 = as.numeric(beta2),
      beta2_se = as.numeric(beta2_se),
      gamma = as.numeric(gamma),
      gamma_se = as.numeric(gamma_se),
      mean_infl = as.numeric(mean_infl),
      gamma_se = ifelse(gamma + 1.96*gamma_se > 1.5 | gamma - 1.96*gamma_se < -1.5, NA_real_, gamma_se),
      gamma = ifelse(gamma > 1 | gamma < -1, NA_real_, gamma)
    )

  # plot gamma
  p <- ggplot(results,
              aes(x = date, y = gamma)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = gamma - 1.96 * gamma_se,
        ymax = gamma + 1.96 * gamma_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Inflation Attention Index ", country),
      x = "Month",
      y = "Attention"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()

  ggsave(
    filename = file.path(graphics_path, paste0("inflation_attention_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot beta1
  p <- ggplot(results,
              aes(x = date, y = beta1)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = beta1 - 1.96 * beta1_se,
        ymax = beta1 + 1.96 * beta1_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Beta1 ", country),
      x = "Month",
      y = "beta1"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta1_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot beta2
  p <- ggplot(results,
              aes(x = date, y = beta2)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = beta2 - 1.96 * beta2_se,
        ymax = beta2 + 1.96 * beta2_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Beta2 ", country),
      x = "Month",
      y = "beta2"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta2_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot attention vs inflation
  p <- ggplot(results,
              aes(x = mean_infl, y = gamma)) +
    geom_point() +
    labs(
      title = paste("Inflation Attention Index ", country),
      x = "Mean Inflation (over window)",
      y = "Attention"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("attention_vs_infl_scatter_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
}



# with interaction with inflation
for (country in countries) {
  results <- matrix(0, length(t_index), 9)
  colnames(results) <- c("country", "t", "gamma", "gamma_se", "beta1", "beta1_se", "beta2", "beta2_se", "mean_infl")
  results[, "country"] = country
  results[, "t"] = t_index
  
  df_country <- df %>%
    filter(
      a0020 == country
    )
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country
    )
  
  for (t in t_index) {
    
    df_country_extension <- df_country %>%
      filter(
        a0030 > t - window_length,
        a0030 <= t
      )
    
    cpi_country_extension <- cpi_country %>%
      filter(
        a0030 > t - window_length,
        a0030 <= t
      )
    
    m <- lm(exp_infl_dm ~ 0 +
              lag_exp_infl_dm + FE_tm1_dm +
              infl_tm1_X_FE_tm1_dm, 
            data = df_country_extension, weights = wgt)
    
    beta = m$coefficients
    V = vcovCL(m, cluster = ~ a0010)
    
    results[t-t_index[1]+1, "beta1"] = beta["lag_exp_infl_dm"]
    results[t-t_index[1]+1, "beta1_se"] = sqrt(V["lag_exp_infl_dm", "lag_exp_infl_dm"])
    
    results[t-t_index[1]+1, "beta2"] = beta["FE_tm1_dm"]
    results[t-t_index[1]+1, "beta2_se"] = sqrt(V["FE_tm1_dm", "FE_tm1_dm"])
    
    vars = c("lag_exp_infl_dm", "FE_tm1_dm", "infl_tm1_X_FE_tm1_dm")
    beta_sub = beta[vars]
    V_sub = V[vars, vars]
    
    mean_infl = mean(cpi_country_extension$infl_tm1, na.rm = TRUE)
    results[t-t_index[1]+1, "mean_infl"] = mean_infl
    
    gamma = beta_sub[2]/beta_sub[1] + beta_sub[3]/beta_sub[1] * mean_infl
    gamma_se = deltamethod(~ (x2/x1) + (x3/x1) * mean_infl, beta_sub, V_sub)
    
    results[t-t_index[1]+1, "gamma"] = gamma
    results[t-t_index[1]+1, "gamma_se"] = gamma_se
    
    print(paste("window ", t, " for country ", country, " completed"))
  }
  
  results = as.data.frame(results)
  
  results <- results %>%
    mutate(
      date = as.Date("2020-01-01") + months(as.numeric(results$t) - 1),
      beta1 = as.numeric(beta1),
      beta1_se = as.numeric(beta1_se),
      beta2 = as.numeric(beta2),
      beta2_se = as.numeric(beta2_se),
      gamma = as.numeric(gamma),
      gamma_se = as.numeric(gamma_se),
      mean_infl = as.numeric(mean_infl),
      gamma_se = ifelse(gamma + 1.96*gamma_se > 1.5 | gamma - 1.96*gamma_se < -1.5, NA_real_, gamma_se),
      gamma = ifelse(gamma > 1 | gamma < -1, NA_real_, gamma)
    )
  
  # plot gamma
  p <- ggplot(results,
              aes(x = date, y = gamma)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = gamma - 1.96 * gamma_se,
        ymax = gamma + 1.96 * gamma_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Inflation Attention Index wrch ", country),
      x = "Month",
      y = "Attention"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("inflation_attention_wrch_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot beta1
  p <- ggplot(results,
              aes(x = date, y = beta1)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = beta1 - 1.96 * beta1_se,
        ymax = beta1 + 1.96 * beta1_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Beta1 wrch ", country),
      x = "Month",
      y = "beta1"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta1_wrch_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot beta2
  p <- ggplot(results,
              aes(x = date, y = beta2)) +
    geom_line() +
    geom_ribbon(
      aes(
        ymin = beta2 - 1.96 * beta2_se,
        ymax = beta2 + 1.96 * beta2_se
      ),
      alpha = 0.2
    ) +
    labs(
      title = paste("Beta2 wrch ", country),
      x = "Month",
      y = "beta2"
    ) +
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%Y-%m"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta2_wrch_ts_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # plot attention vs inflation
  p <- ggplot(results,
              aes(x = mean_infl, y = gamma)) +
    geom_point() +
    labs(
      title = paste("Inflation Attention Index ", country),
      x = "Mean Inflation (over window)",
      y = "Attention"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(graphics_path, paste0("attention_vs_infl_wrch_scatter_", country, ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
}

