# US income halves (below / above the median) from the SCE household income brackets (Q47, 11 brackets, asked once at
# entry). Each respondent is placed among the entrants of a trailing 12-month window (entry waves m-11..m; wave 1 also
# holds the stock of respondents already in the panel at the start): the window's bracket distribution is cut at 50%
# and respondents in the bracket straddling the median are randomly assigned to the two halves in the proportions that
# give each half 50% (seeded). The window removes the drift of the fixed nominal brackets.
# core_us: raw SCE data with a0010, a0030, inc_raw. Returns data frame a0010, quint_var (1 = low, 2 = high), rnd
# (TRUE = bracket straddles the median, i.e. assigned randomly).
assign_income_halves_brackets <- function(core_us, seed) {
  ent <- core_us %>%
    group_by(a0010) %>%
    summarise(entry_wave = min(a0030), inc_q = first(inc_raw[!is.na(inc_raw)]), .groups = "drop") %>%
    filter(!is.na(inc_q))

  set.seed(seed)
  out <- bind_rows(lapply(sort(unique(ent$entry_wave)), function(m) {
    win <- ent$inc_q[ent$entry_wave >= max(1, m - 11) & ent$entry_wave <= m]
    p   <- tabulate(win, nbins = 11) / length(win)
    hi  <- cumsum(p); lo <- hi - p
    # probability of each half for a respondent in bracket k = overlap of the bracket's cumulative-mass interval with
    # the half's interval, relative to the bracket's mass
    pr  <- sapply(1:2, function(j) pmax(0, pmin(hi, j / 2) - pmax(lo, (j - 1) / 2))) / pmax(p, 1e-12)
    who <- ent[ent$entry_wave == m, ]
    data.frame(a0010     = who$a0010,
               quint_var = vapply(who$inc_q, function(k) sample.int(2, 1, prob = pr[k, ]), 1L),
               rnd       = rowSums(pr[who$inc_q, , drop = FALSE] > 1e-9) > 1)
  }))
  cat(sprintf("Income halves (US): %d respondents with a bracket; share in the low half %.3f; randomly assigned %.1f%%\n",
              nrow(out), mean(out$quint_var == 1L), 100 * mean(out$rnd)))
  out
}
