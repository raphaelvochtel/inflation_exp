# Anderson-Hsiao first-difference sample.
#   FD equation: d_E_t = c1 * d_E_tm3 + c2 * d_infl_tm1 + error, with d_E_t = E_t - E_{t-3}, d_E_tm3 = E_{t-3} - E_{t-6},
#   d_infl_tm1 = infl_{t-1} - infl_{t-4}. Lags are looked up by exact wave (no dplyr::lag), so gap individuals are kept.
# lookup: output of make_ah_lookup(); demog: one row per individual (a0010 + group variables);
# instrument: "E_tm9" requires E_{t-9} (main sample), "E_tm6" would give the larger "true iv6" sample.
# Individuals with any |d_E_t| > swing_max (qoq) are dropped entirely. The cap on raw observations per respondent
# (max_raw_ea / max_raw_us) is applied upstream, when the panel is built, so the lookup only holds capped panels.
# Returns list(fd = all valid FD observations (before demographics), ah = estimation sample incl. demographics).
build_ah_sample <- function(lookup, demog, instrument = "E_tm9", swing_max = swt) {
  fd <- lookup %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1,
                           tenure_tm3 = tenure),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 9L, E_tm9 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    mutate(
      d_E_t      = E_t    - E_tm3,
      d_E_tm3    = E_tm3  - E_tm6,
      d_infl_tm1 = infl_tm1 - infl_tm4,
      swing      = abs(d_E_t)
    ) %>%
    group_by(a0010) %>%
    filter(!any(swing > swing_max, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(.data[[instrument]]))

  ah <- fd %>%
    left_join(demog, by = "a0010") %>%
    arrange(a0010, a0030)

  cat(sprintf("AH sample (%s required): %d valid FD obs / %d individuals; estimation sample %d obs / %d individuals\n",
              instrument, nrow(fd), n_distinct(fd$a0010), nrow(ah), n_distinct(ah$a0010)))
  list(fd = fd, ah = ah)
}
