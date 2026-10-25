# Converts the adjustable window definitions of the master (calendar months) into wave ranges.
#   tw: named list of c(from, to), each a calendar month "YYYY-MM" of the dependent observation; NA = open end
#   origin: calendar month of wave 1. Returns a named list of c(lo, hi) wave numbers (-Inf / Inf for open ends).
windows_to_waves <- function(tw, origin) {
  lapply(tw, function(w) {
    lo <- if (is.na(w[1L])) -Inf else date_to_wave(w[1L], origin)
    hi <- if (is.na(w[2L])) Inf  else date_to_wave(w[2L], origin)
    c(lo, hi)
  })
}
