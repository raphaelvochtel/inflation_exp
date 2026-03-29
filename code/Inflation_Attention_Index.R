
graphics_path = file.path(base_output_path, paste0("countries/graphics"))

countries = c("DE", "ES", "FR", "IT")
split_labels = c("Germany", "Spain", "France", "Italy")
names(split_labels) = countries

window_length = 12

t_index = (min(df$a0030)+window_length-1):max(df$a0030)

# no interaction
for (country in countries) {
  results <- matrix(0, length(t_index), 10)
  colnames(results) <- c("country", "t", "gamma", "gamma_se", "beta1", "beta1_se", "beta2", "beta2_se", "mean_infl", "mean_se_infl")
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
           data = df_country_extension)
    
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
    
    mean_se_infl = mean(cpi_country_extension$se_infl_tm1, na.rm = TRUE)
    results[t-t_index[1]+1, "mean_se_infl"] = mean_se_infl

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
      mean_se_infl = as.numeric(mean_se_infl)
    )

  # plot gamma
  p <- ggplot(results,
              aes(x = date, y = gamma)) +
    geom_line() +
    geom_hline(yintercept = 0, color = "blue", linetype="dotted") +
    geom_ribbon(
      aes(
        ymin = gamma - 1.96 * gamma_se,
        ymax = gamma + 1.96 * gamma_se
      ),
      alpha = 0.2
    ) +
    coord_cartesian(ylim = c(-0.1, 1)) +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )

  ggsave(
    filename = file.path(graphics_path, paste0("inflation_attention_ts_", split_labels[country], ".png")),
    plot = p,
    width = 10,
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
    coord_cartesian(ylim = c(0, 0.8)) +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta1_ts_", split_labels[country], ".png")),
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
    coord_cartesian(ylim = c(-0.1, 0.5)) +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("beta2_ts_", split_labels[country], ".png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  # # plot attention relations
  # 
  # # attention vs inflation
  # results$gamma_res = residuals(lm(gamma ~ mean_se_infl, results))
  # results$mean_infl_res = residuals(lm(mean_infl ~ mean_se_infl, results))
  # 
  # p <- ggplot(results,
  #             aes(x = mean_infl_res, y = gamma_res)) +
  #   geom_point() +
  #   geom_text(aes(label = t),
  #             size = 3,
  #             vjust = -0.7) +
  #   labs(
  #     title = paste("Inflation Attention Index ", country),
  #     x = "Mean Inflation (over window) (residual of variance)",
  #     y = "Attention (residual of variance)"
  #   ) +
  #   theme_minimal()
  # 
  # results$gamma_res = residuals(lm(gamma ~ mean_infl, results))
  # results$mean_se_infl_res = residuals(lm(mean_infl ~ mean_infl, results))
  # 
  # p <- ggplot(results,
  #             aes(x = mean_se_infl_res, y = gamma_res)) +
  #   geom_point() +
  #   geom_text(aes(label = t),
  #             size = 3,
  #             vjust = -0.7) +
  #   labs(
  #     title = paste("Inflation Attention Index ", country),
  #     x = "Mean SE Inflation (over window) (residual of infl level)",
  #     y = "Attention (residual of infl level)"
  #   ) +
  #   theme_minimal()
}


# decomposition way 1
for (country in countries) {
  results <- matrix(0, length(t_index), 6)
  colnames(results) <- c("country", "t", "base_gamma", "infl_level_gamma", "infl_sd_gamma", "total_gamma")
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
    
    mean_infl = mean(cpi_country_extension$infl_tm1, na.rm = TRUE)
    mean_infl_sd = mean(cpi_country_extension$sd_infl_tm1, na.rm = TRUE)

    m = lm(exp_infl_dm ~ 0 +
             lag_exp_infl_dm + FE_tm1_dm + infl_tm1_X_FE_tm1_dm + sd_infl_tm1_X_FE_tm1_dm, 
           data = df_country_extension)
    
    beta = m$coefficients
    V = vcovCL(m, cluster = ~ a0010)
    
    base_gamma = beta[2]/beta[1]
    infl_level_gamma = (beta[3]/beta[1]) * mean_infl
    infl_sd_gamma = (beta[4]/beta[1]) * mean_infl_sd
    total_gamma = base_gamma + infl_level_gamma + infl_sd_gamma
    
    results[t-t_index[1]+1,"base_gamma"] = base_gamma
    results[t-t_index[1]+1,"infl_level_gamma"] = infl_level_gamma
    results[t-t_index[1]+1,"infl_sd_gamma"] = infl_sd_gamma
    results[t-t_index[1]+1,"total_gamma"] = total_gamma
    
    
    print(paste("window ", t, " for country ", country, " completed"))
  }
  
  results = as.data.frame(results)
  
  results <- results %>%
    mutate(
      date = as.Date("2020-01-01") + months(as.numeric(results$t) - 1),
      base_gamma = as.numeric(base_gamma),
      infl_level_gamma = as.numeric(infl_level_gamma),
      infl_sd_gamma = as.numeric(infl_sd_gamma),
      total_gamma = as.numeric(total_gamma)
    )
  
  # plot gamma
  results_long <- results %>%
    select(date, base_gamma, infl_level_gamma, infl_sd_gamma, total_gamma) %>%
    pivot_longer(
      cols = c(base_gamma, infl_level_gamma, infl_sd_gamma),
      names_to = "component",
      values_to = "value"
    )
  
  p <- ggplot() +
    geom_bar(
      data = results_long,
      aes(x = date, y = value, fill = component),
      stat = "identity"
    ) +
    geom_line(
      data = results,
      aes(x = date, y = total_gamma),
      color = "black",
      linewidth = 1
    ) +
    geom_hline(yintercept = 0, color = "blue", linetype = "dotted") +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("inflation_attention_ts_", split_labels[country], "_decomposition.png")),
    plot = p,
    width = 10,
    height = 5,
    dpi = 300
  )
}

# decomposition way 2
for (country in countries) {
  df_country <- df %>%
    filter(a0020 == country)
  
  cpi_country <- cpi_data %>%
    filter(a0020 == country)
  
  m <- lm(
    exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm + infl_tm1_X_FE_tm1_dm + sd_infl_tm1_X_FE_tm1_dm, 
    data = df_country)
  
  beta <- coef(m)
  
  slope_infl_level <- beta[3] / beta[1]
  slope_infl_sd    <- beta[4] / beta[1]
  base_gamma_val   <- beta[2] / beta[1]
  
  results <- cpi_country %>%
    mutate(
      country = country,
      date = as.Date("2020-01-01") + months(as.numeric(a0030) - 1),
      
      base_gamma = base_gamma_val,
      
      infl_level_gamma = infl_tm1 * slope_infl_level,
      infl_sd_gamma    = sd_infl_tm1 * slope_infl_sd,
      
      total_gamma = base_gamma + infl_level_gamma + infl_sd_gamma
    ) %>%
    select(
      country, date,
      base_gamma,
      infl_level_gamma,
      infl_sd_gamma,
      total_gamma
    )
  # plot gamma
  results_long <- results %>%
    select(date, base_gamma, infl_level_gamma, infl_sd_gamma, total_gamma) %>%
    pivot_longer(
      cols = c(base_gamma, infl_level_gamma, infl_sd_gamma),
      names_to = "component",
      values_to = "value"
    )
  
  p <- ggplot() +
    geom_bar(
      data = results_long,
      aes(x = date, y = value, fill = component),
      stat = "identity"
    ) +
    geom_line(
      data = results,
      aes(x = date, y = total_gamma),
      color = "black",
      linewidth = 1
    ) +
    geom_hline(yintercept = 0, color = "blue", linetype = "dotted") +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("inflation_attention_ts_", split_labels[country], "_decomposition_type_2.png")),
    plot = p,
    width = 10,
    height = 5,
    dpi = 300
  )
}

# plot inflation and inflation variance
for (country in countries) {
  
  cpi_country <- cpi_data %>%
    filter(
      a0020 == country,
      a0030 >= 18
    ) %>%
    mutate(
      date = as.Date("2020-01-01") + months(as.numeric(a0030) - 1),
    )
  
  # inflation
  p <- ggplot(cpi_country,
              aes(x = date, y = infl_tm1)) +
    geom_line() +
    geom_hline(yintercept = 0, color = "blue", linetype="dotted") +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("inflation_ts_", split_labels[country], ".png")),
    plot = p,
    width = 10,
    height = 5,
    dpi = 300
  )
  
  
  # inflation standard deviation
  p <- ggplot(cpi_country,
              aes(x = date, y = sd_infl_tm1)) +
    geom_line() +
    geom_hline(yintercept = 0, color = "blue", linetype="dotted") +
    scale_x_date(
      date_breaks = "12 months",
      date_labels = "%Y-%m"
    ) +
    labs(
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    )
  
  ggsave(
    filename = file.path(graphics_path, paste0("inflation_sd_ts_", split_labels[country], ".png")),
    plot = p,
    width = 10,
    height = 5,
    dpi = 300
  )
}
