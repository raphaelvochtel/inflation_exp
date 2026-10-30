# US income groups (bottom two vs top two quintiles) from the SCE household income brackets (Q47, 11 brackets, asked once
# at entry). Each respondent is placed among the entrants of a window of len entry months (income_window_bounds(): the
# months starting with the own entry month by default; the first cohort, wave 1, also holds the stock of respondents
# already in the panel at the start) and gets the group that income_bracket_groups() assigns to their bracket in that
# window: low, high, or NA = middle fifth, which is not part of the income split (those respondents stay in the population
# estimates and in every other split). The window removes the drift of the fixed nominal brackets.
# core_us: raw SCE data with a0010, a0030, inc_raw | window, len: see income_window_bounds() (master: income_window,
# income_window_len). Returns data frame a0010, quint_var (1 = low, 2 = high, NA = middle).
assign_income_halves_brackets <- function(core_us, window = income_window, len = income_window_len) {
  ent <- income_entrants(core_us)
  out <- bind_rows(lapply(sort(unique(ent$entry_wave)), function(m) {
    b <- income_window_bounds(m, window, len)
    grp <- income_bracket_groups(ent$inc_q[ent$entry_wave >= b[1] & ent$entry_wave <= b[2]])
    who <- ent[ent$entry_wave == m, ]
    data.frame(a0010 = who$a0010, quint_var = grp[who$inc_q])
  }))
  cat(sprintf("Income groups (US): %d respondents with a bracket; low %.1f%%, high %.1f%%, middle (not in the income split) %.1f%%\n",
              nrow(out), 100 * mean(out$quint_var %in% 1L), 100 * mean(out$quint_var %in% 2L), 100 * mean(is.na(out$quint_var))))
  out
}
