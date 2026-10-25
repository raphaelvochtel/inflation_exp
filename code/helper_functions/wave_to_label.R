# Calendar label ("Jan. 2021") of survey wave index w.
# origin: calendar month of wave 1 ("YYYY-MM"), e.g. "2020-01" (CES) or "2013-06" (SCE).
wave_to_label <- function(w, origin) {
  d <- ym(origin) + months(as.integer(w) - 1L)
  paste0(format(d, "%b"), ". ", format(d, "%Y"))
}
