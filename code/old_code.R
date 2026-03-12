# full sample
m1 <- lm(exp_infl_1q_pf ~ lag_exp_infl_1q_pf + FE_past_q_pf, data = df_country, weights = wgt)
summary(m1)

rho_pi = coefficients(m1)[2]
rho_pi
pi_bar = coefficients(m1)[1]/(1-rho_pi)
pi_bar
gamma_pi = coefficients(m1)[3]/coefficients(m1)[2]
gamma_pi