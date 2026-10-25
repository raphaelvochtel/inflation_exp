# Wave index (1 = origin month) of a calendar month "YYYY-MM"; NA stays NA.
# Used to turn the adjustable window definitions of the master into wave numbers.
date_to_wave <- function(date, origin) {
  if (is.na(date)) return(NA_real_)
  interval(ym(origin), ym(date)) %/% months(1) + 1
}
