# Baseline specification (iv9; population row and the four binary splits) with another inflation series in the regressor
# d_infl_tm1 (core, food + energy). Nothing else changes: same respondents and observations, same groups, same instrument,
# same clustering, same sigma_pi^2 (bin-based, independent of the realized series; with the same bootstrap seed also the same SEs).
#   df_comb, infl_alt, by, demog, df_main   as in alt_infl_sample(), which builds the sample (and checks that it is the main sample)
#   sigma_ind, sigma_raw   sigma_pi^2 of the main specification (compute_sigma_ind()$ind / $raw)
# Returns list(est, tests) as estimate_spec() (spec iv9 only).
estimate_alt_infl <- function(df_comb, infl_alt, by, demog, df_main, sigma_ind, sigma_raw) {
  d <- alt_infl_sample(df_comb, infl_alt, by, demog, df_main)
  estimate_spec(d, sigma_ind, instruments = c(iv9 = "E_tm9"), sigma_raw = sigma_raw)
}
