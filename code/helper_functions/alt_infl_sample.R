# Estimation (AH) sample with another inflation series in the regressor d_infl_tm1 (core, food + energy), on exactly the
# observations of the main sample.
#   df_comb    panel of the survey script (its headline infl_t / infl_tm1 are replaced)
#   infl_alt   alternative series: join keys `by` + infl_t, infl_tm1 (build_ea_infl() / build_us_infl() / mix_infl())
#   by         join keys of the series ("a0020", "a0030" for the EA; "a0030" for the US)
#   demog      one row per individual with the binary group variables (ind_demog_bin)
#   df_main    estimation sample of the main specification: the AH sample is rebuilt with the alternative series, and the call
#              stops unless it contains exactly the same observations (the alternative must not change the sample); its
#              cl_wave column is reused
# Returns the sample as build_ah_sample()$ah plus cl_wave; row for row the main sample, only d_infl_tm1 differs. Time windows
# are cut from it with window_sample(), as for the main sample.
alt_infl_sample <- function(df_comb, infl_alt, by, demog, df_main) {
  lookup <- df_comb %>%
    select(-infl_t, -infl_tm1) %>%
    left_join(infl_alt, by = by) %>%
    make_ah_lookup()
  d <- build_ah_sample(lookup, demog, instrument = "E_tm9")$ah
  stopifnot("alternative inflation series changes the estimation sample" =
              identical(d$a0010, df_main$a0010) && identical(d$a0030, df_main$a0030))
  d$cl_wave <- df_main$cl_wave
  d
}
