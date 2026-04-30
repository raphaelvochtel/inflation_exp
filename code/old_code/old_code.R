# full sample
m1 <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf, data = df_country, weights = wgt)
summary(m1)

rho_pi = coefficients(m1)[2]
rho_pi
pi_bar = coefficients(m1)[1]/(1-rho_pi)
pi_bar
gamma_pi = coefficients(m1)[3]/coefficients(m1)[2]
gamma_pi

summary(m2)

beta = coefficients(m2)

rho_L = beta["bth_lag_exp_infl_1q_pf"]
rho_H = beta["ath_lag_exp_infl_1q_pf"]

pi_L = (beta["bth"]/(1-rho_L))*4
pi_H = (beta["ath"]/(1-rho_H))*4

gamma_L = beta["bth_FE_past_q_pf"]/coefficients(m2)["bth_lag_exp_infl_1q_pf"]
gamma_H = beta["ath_FE_past_q_pf"]/coefficients(m2)["ath_lag_exp_infl_1q_pf"]

unname(c(rho_L, rho_H, pi_L, pi_H, gamma_L, gamma_H))

mean_df <- aggregate(
  exp_infl_3y_pf ~ a0030,
  data = df_country,
  mean,
  na.rm = TRUE
)

plot(mean_df$a0030, mean_df$exp_infl_3y_pf, type = "l")


# plot qoq-inflation
country = "IT"
cpi_data_y %>%
  filter(a0020 == country) %>%
  ggplot(aes(x = a0030, y = infl_yoy_t)) +
  geom_line() +
  labs(
    title = paste("YoY Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation yoy (%)"
  ) +
  theme_minimal()


cpi_data %>%
  ggplot(aes(x = a0030, y = infl_t)) +
  geom_line() +
  labs(
    title = paste("qoq Inflation"),
    x = "survey wave (1 = Jun 2015)",
    y = "Inflation qoq (%)"
  ) +
  theme_minimal()


country = "ES"
cpi_data %>%
  filter(a0020 == country) %>%
  #filter(a0030 >= 7) %>%
  ggplot(aes(x = a0030, y = infl_t)) +
  geom_line() +
  labs(
    title = paste("qoq Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation qoq (%)"
  ) +
  theme_minimal()


country = "ES"
cpi_data %>%
  filter(a0020 == country) %>%
  pivot_longer(
    cols = c(infl_t, infl_t_sa),
    names_to = "series",
    values_to = "infl"
  ) %>%
  ggplot(aes(x = a0030, y = infl, color = series)) +
  geom_line(size = 1) +
  labs(
    title = paste("qoq Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation qoq (%)",
    color = "Series"
  ) +
  theme_minimal()


country = "IT"
lower = bring_to_qoq(1.9)
upper = bring_to_qoq(4)

df_plot =
  cpi_data %>%
  filter(a0020 == country) %>%
  filter(a0030 >= 7) %>%
  mutate(
    regime = case_when(
      infl_tm1 < lower ~ "low",
      infl_tm1 < upper ~ "mid",
      TRUE ~ "high"
    )
  ) %>%
  mutate(
    block = cumsum(regime != lag(regime, default = first(regime)))
  )
shade_df =
  df_plot %>%
  group_by(regime, block) %>%
  summarise(
    xmin = min(a0030) - 0.5,
    xmax = max(a0030) + 0.5,
    .groups = "drop"
  )

ggplot(df_plot, aes(x = a0030, y = infl_tm1)) +
  
  geom_rect(
    data = shade_df,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = -Inf,
      ymax = Inf,
      fill = regime
    ),
    alpha = 0.6,
    inherit.aes = FALSE
  ) +
  
  geom_line(size = 1) +
  
  scale_fill_manual(
    values = c(
      low = "chartreuse3",
      mid = "cornflowerblue",
      high = "#E64B35"
    )
  ) +
  
  labs(
    title = paste("qoq Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation qoq (%)",
    fill = "Regime"
  ) +
  
  theme_minimal()






# compute LR 95% CI
df_country_extension <- df_country %>% 
  mutate( 
    reg2 = ifelse(lag_infl_qoq > gamma_hat/4, 1, 0), 
    reg1 = ifelse(lag_infl_qoq <= gamma_hat/4, 1, 0), 
    
    reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
    reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
    
    reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
    reg1_FE_past_q_pf = FE_past_q_pf * reg1
  )

m <- lm(exp_infl_1q_pf ~ 0 + 
          reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
          reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf, 
        data = df_country_extension, weights = wgt)

gamma_hats[country, "BIC"] = BIC(m)
gamma_hats[country, "AIC"] = AIC(m)

crit_LR = 7.35

sigma_hat_sq = SSR_min/nobs(m)

LR = (SSRs - SSR_min)/sigma_hat_sq

CI = pi_bars[LR <= crit_LR]

gamma_hats[country, "CI_lower"] = min(CI)
gamma_hats[country, "CI_upper"] = max(CI)


p2 <- ggplot(data.frame(pi_bars, SSRs), aes(x=pi_bars, y=SSRs)) +
  geom_line() +
  geom_vline(xintercept=gamma_hat, color="red") +
  labs(
    title = paste("SSRs for different thresholds ", country),
    x = "attention threshold",
    y = "SSR"
  ) +
  theme_minimal()

ggsave(
  filename = file.path(output_path, paste0("SSRs_", country, ".png")),,
  plot = p2,
  width = 8,
  height = 5,
  dpi = 300
)



# compute LR 95% CI
df_country_extension <- df_country %>% 
  mutate(
    reg3 = ifelse(lag_infl_qoq >= gamma2_hat/4, 1, 0),
    reg2 = ifelse(lag_infl_qoq > gamma1_hat/4 & lag_infl_qoq < gamma2_hat/4, 1, 0), 
    reg1 = ifelse(lag_infl_qoq <= gamma1_hat/4, 1, 0), 
    
    reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
    reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
    reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
    
    reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
    reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
    reg1_FE_past_q_pf = FE_past_q_pf * reg1
  )

m <- lm(exp_infl_1q_pf ~ 0 + 
          reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
          reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
          reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
        data = df_country_extension, weights = wgt)


gamma_hats[country, "BIC"] = BIC(m)
gamma_hats[country, "AIC"] = AIC(m)









### test for attention differences when crossing the one threshold ####

params = matrix(0,length(countries), 6)
rownames(params) = countries
colnames(params) = c("rho_L", "rho_H", "pi_L", "pi_H", "gamma_L", "gamma_L_SE", "gamma_H", "gamma_H_SE")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_mean = exp_infl_1y_mean/4,
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_mean = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_mean, 3L), NA_real_),
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_mean = infl_qoq - lag_exp_infl_1q_mean,
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  # test given the "optimal threshold"
  gamma_hat = gamma_hats[country, "gamma_hat"]
  
  df_country_extension <- df_country %>% 
    mutate(
      reg2 = ifelse(lag_infl_qoq > gamma_hat/4, 1, 0),
      reg1 = ifelse(lag_infl_qoq <= gamma_hat/4, 1, 0), 
      
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + ath_lag_exp_infl_1q_pf + ath_FE_past_q_pf, 
          data = df_country_extension, weights = wgt)
  
  beta = coefficients(m)
  
  params["rho_L", country] = unname(beta["reg1_lag_exp_infl_1q_pf"])
  params["rho_H", country] = unname(beta["reg2_lag_exp_infl_1q_pf"])
  
  params["pi_L", country] = unname((beta["reg1"]/(1-beta["reg1_lag_exp_infl_1q_pf"]))*4)
  params["pi_H", country] = unname((beta["reg2"]/(1-beta["reg2_lag_exp_infl_1q_pf"]))*4)
  
  params["gamma_L", country] = unname(beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"])
  params["gamma_H", country] = unname(beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"])
  
  coeftest(m, vcov = NeweyWest(m, lag = 12))
  
  
}

round(params, 2)


### test for attention differences when crossing the two thresholds ####

params = matrix(0,length(countries), 9)
rownames(params) = countries
colnames(params) = c("rho_1", "rho_2", "rho_3", "pi_1", "pi_2", "pi_3", "gamma_1", "gamma_2", "gamma_3")

for (country in countries) {
  df_country <- df %>%
    filter(
      a0020 == country
    ) %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    mutate(
      exp_infl_1q_mean = exp_infl_1y_mean/4,
      exp_infl_1q_pf = exp_infl_1y_pf/4,
      
      lag_exp_infl_1q_mean = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_mean, 3L), NA_real_),
      lag_exp_infl_1q_pf = ifelse(a0030 - lag(a0030, 3) == 3, lag(exp_infl_1q_pf, 3L), NA_real_),
      
      FE_past_q_mean = infl_qoq - lag_exp_infl_1q_mean,
      FE_past_q_pf = infl_qoq - lag_exp_infl_1q_pf
    ) %>%
    ungroup()
  
  # test given the "optimal threshold"
  gamma1_hat = gamma_hats[country, "gamma1_hat"]
  gamma2_hat = gamma_hats[country, "gamma2_hat"]
  
  df_country_extension <- df_country %>% 
    mutate(
      reg3 = ifelse(lag_infl_qoq >= gamma2_hat/4, 1, 0),
      reg2 = ifelse(lag_infl_qoq > gamma1_hat/4 & lag_infl_qoq < gamma2_hat/4, 1, 0), 
      reg1 = ifelse(lag_infl_qoq <= gamma1_hat/4, 1, 0), 
      
      reg3_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg3,
      reg2_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg2, 
      reg1_lag_exp_infl_1q_pf = lag_exp_infl_1q_pf * reg1, 
      
      reg3_FE_past_q_pf = FE_past_q_pf * reg3, 
      reg2_FE_past_q_pf = FE_past_q_pf * reg2, 
      reg1_FE_past_q_pf = FE_past_q_pf * reg1
    )
  
  m <- lm(exp_infl_1q_pf ~ 0 + 
            reg1 + reg1_lag_exp_infl_1q_pf + reg1_FE_past_q_pf + 
            reg2 + reg2_lag_exp_infl_1q_pf + reg2_FE_past_q_pf + 
            reg3 + reg3_lag_exp_infl_1q_pf + reg3_FE_past_q_pf,
          data = df_country_extension, weights = wgt)
  
  beta = coefficients(m)
  
  params[country, "rho_1"] = unname(beta["reg1_lag_exp_infl_1q_pf"])
  params[country, "rho_2"] = unname(beta["reg2_lag_exp_infl_1q_pf"])
  params[country, "rho_3"] = unname(beta["reg3_lag_exp_infl_1q_pf"])
  
  params[country, "pi_1"] = unname((beta["reg1"]/(1-beta["reg1_lag_exp_infl_1q_pf"]))*4)
  params[country, "pi_2"] = unname((beta["reg2"]/(1-beta["reg2_lag_exp_infl_1q_pf"]))*4)
  params[country, "pi_3"] = unname((beta["reg3"]/(1-beta["reg3_lag_exp_infl_1q_pf"]))*4)
  
  params[country, "gamma_1"] = unname(beta["reg1_FE_past_q_pf"]/beta["reg1_lag_exp_infl_1q_pf"])
  params[country, "gamma_2"] = unname(beta["reg2_FE_past_q_pf"]/beta["reg2_lag_exp_infl_1q_pf"])
  params[country, "gamma_3"] = unname(beta["reg3_FE_past_q_pf"]/beta["reg3_lag_exp_infl_1q_pf"])
  
}

round(params, 2)
round(cbind(gamma_hats, params), 2)



obs_per_regime <- df_country %>%
  group_by(a0010) %>%
  summarise(n_obs = n(), .groups = "drop")

quantile(obs_per_id$n_obs, probs = seq(0.1, 0.9, by = 0.1), na.rm = TRUE)



regime_size <- numeric(length(pi_bars))

for(i in seq_along(pi_bars)){
  
  pi_bar_0 <- pi_bars[i]
  pi_bar_0 <- ((1 + pi_bar_0/100)^(1/4) - 1) * 100
  
  regime_size[i] <- sum(
    df_country$wgt * (df_country$infl_tm1 >= pi_bar_0),
    na.rm = TRUE
  )
  
}

plot(
  pi_bars,
  regime_size,
  type = "l",
  xlab = "Threshold",
  ylab = "Weighted size of Regime 2"
)


regime_switch <- numeric(length(pi_bars) - 1)

for(i in 2:length(pi_bars)){
  
  pi_prev <- ((1 + pi_bars[i-1]/100)^(1/4) - 1) * 100
  pi_curr <- ((1 + pi_bars[i]/100)^(1/4) - 1) * 100
  
  reg_prev <- df_country$infl_tm1 >= pi_prev
  reg_curr <- df_country$infl_tm1 >= pi_curr
  
  regime_switch[i-1] <- sum(reg_prev != reg_curr, na.rm = TRUE)
  
}

plot(
  pi_bars[-1],
  regime_switch,
  type = "h",
  xlab = "Threshold",
  ylab = "Number of regime changes"
)



cpi_data <- cpi_data %>%
  filter(Maßeinheit == "Index, 2025=100") %>%
  select(geo, TIME_PERIOD, OBS_VALUE) %>%
  rename(a0020 := "geo",
         a0030 := "TIME_PERIOD",
         cpi   := "OBS_VALUE") %>%
  group_by(a0020) %>%
  arrange(a0030) %>%
  mutate(
    a0030 = row_number(),
    infl_t = (cpi - lag(cpi,3))/lag(cpi,3) * 100,
    infl_tm1 = ifelse(a0020 == lag(a0020, 1), lag(infl_t, 1L), NA_real_)
  ) %>%
  ungroup()


# create EA4 cpi 
# (not really relevant for analysis but just to compute mean attention for each regime when we allow for within-reg-change)
weights = data.frame(
  a0020 = c("DE","ES","FR","IT"),
  w   = c(0.32, 0.18, 0.28, 0.22)
)
cpi_data_EA4 <- cpi_data_q %>%
  filter(a0020 %in% c("DE","ES","FR","IT")) %>%
  left_join(weights, by = c("a0020")) %>%
  group_by(a0030) %>%
  summarise(
    cpi = sum(cpi * w, na.rm = TRUE) / sum(w),
    infl_t = sum(infl_t * w, na.rm = TRUE) / sum(w),
    infl_tm1 = sum(infl_tm1 * w, na.rm = TRUE) / sum(w),
  ) %>%
  arrange(a0030)







df_country <- df_using %>% filter(a0020 == "FR")

descriptive <- df_country %>%
  group_by(a0030) %>%
  summarise(w_norm = sum(w_norm),
            w_raw = sum(wgt),
            nobs = n(),
            .groups = "drop")
plot(descriptive$a0030, descriptive$w_norm, type = "l")
plot(descriptive$a0030, descriptive$w_raw, type = "l")

plot(descriptive$a0030, descriptive$nobs, type = "l")


country = "ES"

# raw
obs_per_wave <- df %>%
  group_by(a0030, a0020) %>%
  summarise(n_obs = n(), .groups = "drop") %>%
  arrange(a0020, a0030)

obs_per_wave_filtered <- obs_per_wave %>% filter(a0020 == country)
plot(obs_per_wave_filtered$a0030, obs_per_wave_filtered$n_obs, type = "l")

# after filtering non-NAs
obs_per_wave_using <- df_using %>%
  group_by(a0030, a0020) %>%
  summarise(n_obs = n(), .groups = "drop") %>%
  arrange(a0020, a0030)

obs_per_wave_using_filtered <- obs_per_wave_using %>% filter(a0020 == country)
plot(obs_per_wave_using_filtered$a0030, obs_per_wave_using_filtered$n_obs, type = "l")










cpi_data <- read.csv(file.path(CES_data_filepath, "infl_flash_estimate.csv"))

cpi_data_y <- cpi_data %>%
  filter(unit == "RCH_A") %>%
  rename(a0020 := "geo",
         a0030 := "TIME_PERIOD",
         infl_t := "OBS_VALUE") %>%
  group_by(a0020) %>%
  arrange(a0030) %>%
  mutate(
    infl_t = ifelse(a0030 == "2023-01" & a0020 == "DE", 8.7, infl_t),
    infl_tm1 = ifelse(a0020 == dplyr::lag(a0020, 1L), dplyr::lag(infl_t, 1L), NA_real_),
    a0030 = row_number() - 12,
  ) %>%
  ungroup() %>%
  filter(a0030 >= 7) %>%
  select(a0020, a0030, infl_t, infl_tm1) %>%
  arrange(a0020, a0030)

country = "DE"
cpi_data_y %>%
  filter(a0020 == country) %>%
  # filter(a0030 >= 7) %>%
  # filter((a0030-4)%%3 == 0) %>%
  ggplot(aes(x = a0030, y = infl_tm1)) +
  geom_line() +
  # geom_hline(yintercept = 0.83, color = "red") +
  # geom_hline(yintercept = 1.34, color = "blue") +
  labs(
    title = paste("Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation (%)"
  ) +
  theme_minimal()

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


if (split == "country") { split_labels = c("Austria", "Belgium", "Germany", "Greece", "Spain", "Finland", "France", "Ireland", "Italy", "Netherlands", "Portugal") }













#### BIN DIAGNOSTIC ####
# Set the split you want to inspect — the other three characteristics form the bins.
# Run this block standalone to check covariate overlap across groups.

diag_split <- "educ"   # one of: "gender", "age", "quint", "educ"

.split_label_map <- list(
  gender = c("male", "female"),
  age    = c("18-34", "35-49", "50-70", "71 plus"),
  quint  = c("Q1", "Q2", "Q3", "Q4", "Q5"),
  educ   = c("lower secondary", "higher secondary", "higher education")
)

.label_var <- function(var_values, lbl_vec) {
  # var_values are integers 1..length(lbl_vec); map to labels
  factor(lbl_vec[as.integer(var_values)], levels = lbl_vec)
}

.all_splits  <- c("gender", "age", "quint", "educ")
.cov_splits  <- setdiff(.all_splits, diag_split)

df_diag <- df %>%
  distinct(a0010, .keep_all = TRUE) %>%   # one row per individual
  transmute(
    split_grp = .label_var(!!sym(paste0(diag_split, "_var")),
                           .split_label_map[[diag_split]]),
    cov1 = .label_var(!!sym(paste0(.cov_splits[1], "_var")),
                      .split_label_map[[.cov_splits[1]]]),
    cov2 = .label_var(!!sym(paste0(.cov_splits[2], "_var")),
                      .split_label_map[[.cov_splits[2]]]),
    cov3 = .label_var(!!sym(paste0(.cov_splits[3], "_var")),
                      .split_label_map[[.cov_splits[3]]])
  ) %>%
  mutate(
    bin = paste(.cov_splits[1], as.character(cov1),
                .cov_splits[2], as.character(cov2),
                .cov_splits[3], as.character(cov3),
                sep = " | ")
  )

.bin_tab <- table(df_diag$split_grp, df_diag$bin)

cat(sprintf("\n=== Bin diagnostic: split = '%s' ===\n", diag_split))
cat(sprintf("Covariate bins: %s x %s x %s\n",
            .cov_splits[1], .cov_splits[2], .cov_splits[3]))
cat(sprintf("Total bins: %d  |  Bins with all groups present: %d  |  Bins missing at least one group: %d\n\n",
            ncol(.bin_tab),
            sum(apply(.bin_tab, 2, function(x) all(x > 0))),
            sum(apply(.bin_tab, 2, function(x) any(x == 0)))))

# Replicate the exact weighting logic from the main loop to identify bins
# kicked out due to extreme weights (IQR outlier rule).
.diag_split_var    <- paste0(diag_split, "_var")
.diag_split_labels <- .split_label_map[[diag_split]]
.diag_cov_vars     <- paste0(.cov_splits, "_var")

.df_wb_diag <- df %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, all_of(c(.diag_split_var, .diag_cov_vars)))

.df_wb_diag$bin <- apply(.df_wb_diag[, .diag_cov_vars, drop = FALSE], 1, paste, collapse = "|")

.df_wb_diag <- .df_wb_diag %>%
  group_by(bin, !!sym(.diag_split_var)) %>%
  mutate(n_grp = n()) %>%
  group_by(bin) %>%
  mutate(
    full_support = n_distinct(!!sym(.diag_split_var)) == length(.diag_split_labels),
    sum_n        = sum(n_grp)
  ) %>%
  ungroup() %>%
  mutate(wb_wgt = if_else(full_support, sum_n / (n_grp * length(.diag_split_labels)), NA_real_)) %>%
  mutate(
    .Q1    = quantile(wb_wgt, 0.25, na.rm = TRUE),
    .Q3    = quantile(wb_wgt, 0.75, na.rm = TRUE),
    .IQR   = .Q3 - .Q1,
    .lower = .Q1 - 1.5 * .IQR,
    .upper = .Q3 + 1.5 * .IQR
  ) %>%
  group_by(bin) %>%
  mutate(has_outlier = any(wb_wgt < .lower | wb_wgt > .upper, na.rm = TRUE)) %>%
  ungroup()

.kicked_bins <- .df_wb_diag %>%
  filter(has_outlier) %>%
  group_by(bin) %>%
  summarise(
    n_individuals = n(),
    min_wgt = round(min(wb_wgt, na.rm = TRUE), 3),
    max_wgt = round(max(wb_wgt, na.rm = TRUE), 3),
    .groups = "drop"
  )

cat(sprintf("\n--- Weight outlier check (IQR rule, same as estimation) ---\n"))
cat(sprintf("Weight range kept: [%.3f, %.3f]\n",
            unique(.df_wb_diag$.lower)[1], unique(.df_wb_diag$.upper)[1]))
cat(sprintf("Bins kicked due to extreme weights: %d  |  Individuals affected: %d\n\n",
            nrow(.kicked_bins), sum(.kicked_bins$n_individuals)))
if (nrow(.kicked_bins) > 0) print(.kicked_bins)

rm(df_diag, .bin_tab, .split_label_map, .all_splits, .cov_splits, .label_var,
   .diag_split_var, .diag_split_labels, .diag_cov_vars, .df_wb_diag, .kicked_bins)







# --- conduct_min_obs_sensitivity (removed from hf_Conduct_Analysis.R) ---
conduct_min_obs_sensitivity <- function(data, output_path, chosen_min_obs, min_obs_range = 3:24) {

  results <- data.frame(
    min_obs  = integer(),
    gamma    = numeric(),
    se_gamma = numeric(),
    n_obs    = numeric(),
    n_ind    = numeric()
  )

  for (thr in min_obs_range) {

    df_iter <- data %>%
      group_by(a0010) %>%
      filter(n() >= thr) %>%
      mutate(
        exp_infl_dm     = exp_infl     - mean(exp_infl,     na.rm = TRUE),
        lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm = TRUE),
        FE_tm1_dm       = FE_tm1       - mean(FE_tm1,       na.rm = TRUE)
      ) %>%
      ungroup() %>%
      filter(!is.na(exp_infl_dm) & !is.na(lag_exp_infl_dm) & !is.na(FE_tm1_dm))

    m    <- lm(exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm, data = df_iter)
    V    <- vcovCL(m, cluster = ~a0010)
    beta <- coef(m)

    results <- rbind(results, data.frame(
      min_obs  = thr,
      gamma    = as.numeric(beta["FE_tm1_dm"] / beta["lag_exp_infl_dm"]),
      se_gamma = as.numeric(deltamethod(~x2/x1, beta, V)),
      n_obs    = nrow(df_iter),
      n_ind    = length(unique(df_iter$a0010))
    ))
  }

  p <- results %>%
    ggplot(aes(x = min_obs)) +
    geom_ribbon(aes(ymin = gamma - 1.96 * se_gamma, ymax = gamma + 1.96 * se_gamma),
                fill = "steelblue", alpha = 0.2) +
    geom_line(aes(y = gamma), color = "steelblue", linewidth = 0.8) +
    geom_vline(xintercept = chosen_min_obs, linetype = "dashed", color = "grey50") +
    scale_x_continuous(breaks = min_obs_range) +
    labs(
      x = "minimum observations per individual",
      y = "attention estimate"
    ) +
    theme_minimal() +
    theme(
      axis.title = element_text(size = 14),
      axis.text  = element_text(size = 12)
    )

  ggsave(
    filename = file.path(output_path, "min_obs_sensitivity.png"),
    plot     = p,
    width    = 7,
    height   = 4,
    dpi      = 300
  )

  invisible(results)
}
