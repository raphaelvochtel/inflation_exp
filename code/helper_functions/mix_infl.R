# Weighted average of two inflation series (output of build_ea_infl() / build_us_infl()): w * a + (1 - w) * b, applied to the
# seasonally adjusted 3-month rates (infl_t and infl_tm1; the average is linear, so infl_tm1 stays the one-month lag of infl_t).
# Used for the food + energy robustness: a = food, b = energy, w = w_food (master). `by` = join keys of the two series
# (c("a0020", "a0030") for the EA, "a0030" for the US). Months missing in either series are NA in the average.
mix_infl <- function(a, b, w, by) {
  stopifnot(w >= 0, w <= 1)
  inner_join(a, b, by = by, suffix = c("_a", "_b")) %>%
    mutate(
      infl_t   = w * infl_t_a   + (1 - w) * infl_t_b,
      infl_tm1 = w * infl_tm1_a + (1 - w) * infl_tm1_b
    ) %>%
    select(all_of(by), infl_t, infl_tm1)
}
