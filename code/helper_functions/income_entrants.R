# One row per SCE respondent with an income bracket: entry wave (first wave of the respondent) and the Q47 bracket (1-11)
# reported at entry (income is asked once, at entry). Used by assign_income_halves_brackets().
# core_us: raw SCE data with a0010, a0030, inc_raw. Returns data frame a0010, entry_wave, inc_q.
income_entrants <- function(core_us) {
  core_us %>%
    group_by(a0010) %>%
    summarise(entry_wave = min(a0030), inc_q = first(inc_raw[!is.na(inc_raw)]), .groups = "drop") %>%
    filter(!is.na(inc_q))
}
