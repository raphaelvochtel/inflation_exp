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
p1 <- cpi_data %>%
  filter(a0020 == country) %>%
  ggplot(aes(x = a0030, y = infl_qoq)) +
  geom_line() +
  labs(
    title = paste("Quarter-on-Quarter Inflation ", country),
    x = "survey wave (1 = Jan 2020)",
    y = "Inflation qoq (%)"
  ) +
  theme_minimal()

ggsave(
  filename = file.path(output_path, paste0("qoq_infl_", country, ".png")),,
  plot = p1,
  width = 8,
  height = 5,
  dpi = 300
)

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



obs_per_id <- df_country_extension %>%
  group_by(a0010) %>%
  summarise(n_obs = n(), .groups = "drop")

quantile(obs_per_id$n_obs, probs = seq(0.1, 0.9, by = 0.1), na.rm = TRUE)