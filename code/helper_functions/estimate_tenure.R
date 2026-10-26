# Tenure robustness (iv9): adds d_log_tenure = log(tau_t) - log(tau_{t-3}) to the AH-IV equation, following the
# non-linear tenure-decay form of Gautier et al. (2025): f(tau) = alpha * log(tau) enters the level equation, so
# Delta_3 f = alpha * [log(tau_t) - log(tau_{t-3})], matching the Delta_3 spacing of all other regressors. tau_{t-3} comes
# from the same exact-wave join as E_{t-3} (column tenure_tm3), so it varies across respondents with their response
# frequency. No intercept (none survives first-differencing). sigma_pi^2 is unaffected (bin-based).
# df must contain tenure and tenure_tm3 (build_ah_sample keeps them). Returns list(est, tests) as estimate_spec().
estimate_tenure <- function(df, sigma_ind, instruments = c(iv9 = "E_tm9"), sigma_raw = NULL) {
  d <- df %>% mutate(d_log_tenure = log(tenure) - log(tenure_tm3))
  estimate_spec(d, sigma_ind, instruments = instruments, controls = "d_log_tenure", sigma_raw = sigma_raw)
}
