# Seasonally adjusted 3-month inflation of one Eurostat HICP item, by country (qoq-style, as the regressor of the AH equation).
#   hicp    long Eurostat table (prc_hicp_minr): geo, coicop18, TIME_PERIOD ("YYYY-MM"), OBS_VALUE (index)
#   coicop  item: "TOTAL" (headline, main specification), "TOT_X_NRG_FOOD" (core: excluding energy, food, alcohol and tobacco),
#           "FOOD" (food including alcohol and tobacco), "NRG" (energy)
#   origin  calendar month of wave 1 ("YYYY-MM", a0030 == 1)
# Every country's index is seasonally adjusted with X-13ARIMA-SEATS (seas() defaults); infl_t = 3-month change in %,
# infl_tm1 = infl_t one month earlier; only waves a0030 >= 1. Returns a0020 (country), a0030, infl_t, infl_tm1.
build_ea_infl <- function(hicp, coicop, origin) {
  d <- hicp %>% filter(coicop18 == coicop)
  stopifnot(nrow(d) > 0L)
  d %>%
    rename(a0020 = "geo", cpi = "OBS_VALUE") %>%
    group_by(a0020) %>%
    mutate(date = ym(TIME_PERIOD)) %>%
    arrange(date) %>%
    group_modify(~{
      df      <- .x
      ts_obj  <- ts(df$cpi, frequency = 12,
                    start = c(year(min(df$date)), month(min(df$date))))
      df$cpi_sa <- as.numeric(final(seas(ts_obj)))
      df
    }) %>%
    mutate(
      a0030    = interval(ym(origin), date) %/% months(1) + 1,
      infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
      infl_tm1 = dplyr::lag(infl_t, 1L)
    ) %>%
    ungroup() %>%
    filter(a0030 >= 1) %>%
    select(a0020, a0030, infl_t, infl_tm1) %>%
    arrange(a0020, a0030)
}
