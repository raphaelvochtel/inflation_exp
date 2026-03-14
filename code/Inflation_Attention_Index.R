source(paste0(my_dir,'/code/00_setup_data.R') )

countries = full_and_plenty_samp

window_length = 3 # in months/ survey waves

#### estimate time series of attention
t_index = (7+window_length-1):max(df$a0030)

gamma_ts <- matrix(0, length(countries), length(t_index))
rownames(gamma_ts) = countries
colnames(gamma_ts) = t_index

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  non_NA <- complete.cases(
    df_country$exp_infl_1q_pf,
    df_country$lag_exp_infl_1q_pf,
    df_country$FE_past_q_pf
  )
  
  df_country <- df_country[non_NA,]
  
  overview = matrix(NA, max(df$a0030), 4)
  rownames(overview) = 1:max(df$a0030)
  inds = c("exp_infl_1q_pf", "lag_exp_infl_1q_pf", "FE_past_q_pf", "infl_qoq")
  colnames(overview) = inds
  
  for (t in 7:72) {
    df_country_extension <- df_country %>%
      filter(
        a0030 == t
      )
  
    attach(df_country_extension)
    
    overview[t, ] = c(mean(exp_infl_1q_pf), mean(lag_exp_infl_1q_pf), mean(FE_past_q_pf), mean(infl_qoq))
    
    detach(df_country_extension)
    
  }
  
  for (ind in inds){
    plot_df = data.frame(
      date = as.Date("2020-01-01") + months(1:max(df$a0030) - 1),
      variable = overview[, ind]
    )
    
    p <- ggplot(plot_df,
                aes(x = date, y = variable)) +
      geom_line() +
      labs(
        title = paste(ind, " Time Series ", country),
        x = "Month",
        y = paste(ind)
      ) +
      scale_x_date(
        date_breaks = "6 months",
        date_labels = "%Y-%m"
      ) +
      theme_minimal()
    
    ggsave(
      filename = file.path(output_path, paste0("time_series/", country, "_", ind, ".png")),,
      plot = p,
      width = 8,
      height = 5,
      dpi = 300
    )
  }

  for (t in t_index) {

    df_country_extension <- df_country %>%
      filter(
        a0030 > t - window_length,
        a0030 <= t
      )

    m <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf,
            data = df_country_extension, weights = wgt)

    beta = m$coefficients

    gamma_ts[country, t-t_index[1]+1] = beta["FE_past_q_pf"]/beta["lag_exp_infl_1q_pf"]

    print(paste("window ", t, " completed"))
  }

  plot_df = data.frame(
    date = as.Date("2020-01-01") + months(t_index - 1),
    gamma = gamma_ts[country, ]
  )

  p <- ggplot(plot_df,
    aes(x = date, y = gamma)) +
    geom_line() +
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
    filename = file.path(output_path, paste0("time_series/", country, "_attention_ts_.png")),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
}

gamma_ts
