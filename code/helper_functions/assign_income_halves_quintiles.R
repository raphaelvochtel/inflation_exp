# EA income groups (bottom two vs top two quintiles) from the CES income quintiles.
# Quintiles 1-2 -> low (1), 4-5 -> high (2); the middle quintile is not part of the income split (NA). Those respondents
# stay in the population estimates and in every other split -- only the income-split cells exclude them. The CES
# quintiles are exact, so no assignment rule is needed (the SCE counterpart is assign_income_halves_brackets()).
# ind_demog: one row per individual with a0010 and quint_var (1-5). Returns data frame a0010, quint_var (1 / 2 / NA).
assign_income_halves_quintiles <- function(ind_demog) {
  q    <- ind_demog$quint_var
  half <- ifelse(q <= 2, 1L, ifelse(q >= 4, 2L, NA_integer_))
  cat(sprintf("Income groups (EA): %.1f%% of respondents with a quintile in the low group (Q1-2), %.1f%% in the high group (Q4-5), %.1f%% in the middle quintile (not in the income split)\n",
              100 * mean(q <= 2, na.rm = TRUE), 100 * mean(q >= 4, na.rm = TRUE), 100 * mean(q == 3, na.rm = TRUE)))
  data.frame(a0010 = ind_demog$a0010, quint_var = half)
}
