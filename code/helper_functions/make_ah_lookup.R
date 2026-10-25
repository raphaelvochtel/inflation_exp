# Lookup of annual point forecasts converted to qoq (E_t), one row per respondent-wave, from the panel `df_comb`.
# Forecasts outside [lower, upper] (annual %) are set to missing (winsorization bounds); rows without a valid forecast
# or without gender / age / education are dropped. Columns kept: a0010, a0030, E_t, infl_tm1, tenure.
make_ah_lookup <- function(df_comb, lower = lob, upper = upb) {
  df_comb %>%
    mutate(
      exp_infl_1y_pf = ifelse(exp_infl_1y_pf < lower | exp_infl_1y_pf > upper, NA_real_, exp_infl_1y_pf),
      E_t            = bring_to_qoq(exp_infl_1y_pf)
    ) %>%
    filter(!is.na(E_t), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
    select(a0010, a0030, E_t, infl_tm1, tenure)
}
