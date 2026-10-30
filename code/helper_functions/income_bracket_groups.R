# Majority rule for the SCE income brackets: group of each of the 11 brackets given the brackets of the entrants in one
# window. The window's bracket distribution is cut at the 40% and 60% percentile; a bracket is low (1) if at least half of
# its mass lies below the 40% cut, high (2) if at least half lies above the 60% cut, otherwise it belongs to the middle
# fifth (NA, not part of the income split). Brackets without respondents in the window are NA.
# win: vector of the Q47 brackets (1-11) of the window's entrants. Returns an integer vector of length 11 (1 / 2 / NA).
income_bracket_groups <- function(win) {
  p  <- tabulate(win, nbins = 11) / length(win)
  hi <- cumsum(p)
  lo <- hi - p
  # share of each bracket's mass below the 40% cut / above the 60% cut
  f_low  <- pmax(0, pmin(hi, 0.4) - lo) / pmax(p, 1e-12)
  f_high <- pmax(0, hi - pmax(lo, 0.6)) / pmax(p, 1e-12)
  ifelse(f_low >= 0.5 - 1e-9, 1L, ifelse(f_high >= 0.5 - 1e-9, 2L, NA_integer_))
}
