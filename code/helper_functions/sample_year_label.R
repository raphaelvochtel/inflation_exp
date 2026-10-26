# Sample-period label in calendar years ("2020--2026") of a set of dependent observations.
# The first dependent observation needs the expectations of t-3, t-6 and t-9, so the sample starts `lag` months earlier
# (that first stretch enters through the lags only) and the label counts it as part of the sample.
#   w_min, w_max: first / last wave a0030 of the dependent observation; origin: calendar month of wave 1 ("YYYY-MM").
sample_year_label <- function(w_min, w_max, origin, lag = 9L) {
  yr <- function(w) format(ym(origin) + months(as.integer(w) - 1L), "%Y")
  paste0(yr(w_min - lag), "--", yr(w_max))
}
