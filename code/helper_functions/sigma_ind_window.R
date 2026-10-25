# Individual sigma_pi^2 (median of the wave-level predictive variances) restricted to raw waves in [lo, hi].
# sigma_raw: the `raw` element returned by compute_sigma_ind(); ids: individuals to keep.
sigma_ind_window <- function(sigma_raw, ids, lo = -Inf, hi = Inf) {
  sigma_raw %>%
    filter(a0010 %in% ids, a0030 >= lo, a0030 <= hi) %>%
    group_by(a0010) %>%
    summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), .groups = "drop")
}
