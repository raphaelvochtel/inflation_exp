# EA income halves (below / above the median) from the CES income quintiles.
# Quintiles 1-2 -> low (1), 4-5 -> high (2); the middle quintile cannot be assigned directly, so each of its respondents
# is assigned to the low half with probability p_low, chosen such that each half holds 50% of all respondents with a
# quintile (one seeded draw per respondent) -- the same device as for the SCE brackets (assign_income_halves_brackets()).
# ind_demog: one row per individual with a0010 and quint_var (1-5). Returns data frame a0010, quint_var (1 / 2).
assign_income_halves_quintiles <- function(ind_demog, seed) {
  q     <- ind_demog$quint_var
  n_q   <- table(factor(q, levels = 1:5))
  p_low <- (0.5 * sum(n_q) - sum(n_q[1:2])) / n_q[[3]]
  set.seed(seed)
  half  <- ifelse(is.na(q), NA_integer_,
                  ifelse(q <= 2, 1L,
                         ifelse(q >= 4, 2L, ifelse(runif(length(q)) < p_low, 1L, 2L))))
  cat(sprintf("Income halves (EA): %.1f%% of respondents in the low half; middle quintile: %.1f%% assigned to low\n",
              100 * mean(half == 1L, na.rm = TRUE), 100 * p_low))
  data.frame(a0010 = ind_demog$a0010, quint_var = half)
}
