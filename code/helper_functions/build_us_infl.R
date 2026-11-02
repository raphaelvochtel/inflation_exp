# 3-month inflation of one monthly national CPI-U series from FRED (qoq-style, as the regressor of the AH equation).
#   file    csv with the date in the first and the (seasonally adjusted) index in the second column: CPIAUCSL (headline, main
#           specification), CPILFESL (core: all items less food and energy), CPIUFDSL (food), CPIENGSL (energy)
#   origin  calendar month of wave 1 ("YYYY-MM", a0030 == 1)
# The series are already seasonally adjusted by the BLS. Missing months (Oct 2025 at the source) make the 3-month changes that
# use them NA. infl_t = 3-month change in %, infl_tm1 = infl_t one month earlier; only waves a0030 >= 1.
# Returns a0030, infl_t, infl_tm1 (national series: no cross-sectional dimension).
build_us_infl <- function(file, origin) {
  z <- read.csv(file)
  data.frame(date = ymd(z[[1]]), cpi_sa = suppressWarnings(as.numeric(z[[2]]))) %>%
    filter(date >= ymd("1996-01-01")) %>%
    arrange(date) %>%
    mutate(
      a0030    = interval(ym(origin), date) %/% months(1) + 1,
      infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
      infl_tm1 = dplyr::lag(infl_t, 1L)
    ) %>%
    filter(a0030 >= 1) %>%
    select(a0030, infl_t, infl_tm1)
}
