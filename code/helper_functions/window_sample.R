# Sample of one time window [lo, hi] (wave numbers, -Inf / Inf allowed): the window contains every observation that
# enters an estimate, i.e. the dependent observation E_t (wave <= hi) AND its lags E_{t-3}, E_{t-6}, E_{t-9}
# (earliest lag t-`lag` >= lo). The first dependent observations of a window therefore start `lag` waves after lo, so
# no lag is sourced from before the window. sigma_pi^2 uses the raw waves inside the window.
#   df: AH sample (a0030 = wave of the dependent observation); sigma_raw: `raw` element of compute_sigma_ind()
# Returns list(d = AH-sample rows, sigma = individual sigma_pi^2 of the window, raw = raw sigma observations inside it).
window_sample <- function(df, sigma_raw, lo, hi, lag = 9L) {
  d   <- df %>% filter(a0030 - lag >= lo, a0030 <= hi)
  ids <- unique(d$a0010)
  list(d     = d,
       sigma = sigma_ind_window(sigma_raw, ids, lo, hi),
       raw   = sigma_raw %>% filter(a0010 %in% ids, a0030 >= lo, a0030 <= hi))
}
