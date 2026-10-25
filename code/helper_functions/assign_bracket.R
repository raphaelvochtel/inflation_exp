# Bracket index of annual point forecasts x under a magnitude-based bracket system (CES rule).
# mag: lower magnitude edges of the positive half (e.g. c(0, 2, 4, 8)); index 1 = top open bracket.
assign_bracket <- function(x, mag) {
  nh <- length(mag)
  m  <- findInterval(abs(x), mag)
  ifelse(x >= 0, nh + 1L - m, nh + m)
}
