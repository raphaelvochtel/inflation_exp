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