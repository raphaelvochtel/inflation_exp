# Estimates per sample window (population + binary splits), iv9 by default.
#   windows: named list of c(lo, hi) wave numbers (-Inf / Inf allowed); the window refers to the wave a0030 of the
#            dependent observation E_t; sigma_pi^2 uses the raw observations (t, t-3, t-6, t-9) with waves inside it.
#   sigma_raw: `raw` element of compute_sigma_ind(); origin: calendar month of wave 1 (for the labels).
# Returns list(est, tests, windows): est / tests as estimate_spec() plus a column `window`; windows = one row per
# window with the wave range actually covered by the data, its calendar label and sample sizes.
estimate_windows <- function(df, sigma_raw, windows, origin, instruments = c(iv9 = "E_tm9")) {
  res <- lapply(names(windows), function(nm) {
    lo <- windows[[nm]][1L]; hi <- windows[[nm]][2L]
    d  <- df %>% filter(a0030 >= lo, a0030 <= hi)
    cat(sprintf("  window %s [%s, %s]: %d obs, %d individuals\n", nm, lo, hi, nrow(d), n_distinct(d$a0010)))
    sig <- sigma_ind_window(sigma_raw, unique(d$a0010), lo, hi)
    raw_w <- sigma_raw %>% filter(a0010 %in% unique(d$a0010), a0030 >= lo, a0030 <= hi)
    out <- estimate_spec(d, sig, instruments = instruments, sigma_raw = raw_w)
    out$est$window   <- nm
    out$tests$window <- nm
    out$info <- data.frame(window = nm, lo = lo, hi = hi,
                           first_wave = min(d$a0030), last_wave = max(d$a0030),
                           label = sample_year_label(min(d$a0030), max(d$a0030), origin),
                           n_obs = nrow(d), n_ind = n_distinct(d$a0010), stringsAsFactors = FALSE)
    out
  })
  list(est     = bind_rows(lapply(res, `[[`, "est")),
       tests   = bind_rows(lapply(res, `[[`, "tests")),
       windows = bind_rows(lapply(res, `[[`, "info")))
}
