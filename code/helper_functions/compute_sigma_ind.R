# Individual prior variance sigma_pi^2 from the probabilistic bin answers.
#   df_ah     AH estimation sample (a0010, a0030 = wave t of the dependent observation)
#   pf_all    point forecasts, annual %: a0010, a0030, x
#   bins_all  bin answers: a0010, a0030 and all bin columns of `spec`
#   spec      bracket system (bin_spec_ea / bin_spec_us)
#   lags      waves entering the regression: t, t-3, t-6, t-9 for iv9
# Raw observations (i, t - k) of every retained AH observation are used for the pooled within-bracket moments
# (cells with < n_min point forecasts fall back to the midpoint) and for the individual statistic, the median of
# the wave-level predictive variances (qoq scale).
# Returns list(raw = one row per raw observation: mu/variance on qoq scale, mean/sd on annual scale,
#              ind = one row per individual: sigma_pi_sq_i, n_bin_obs, n_raw_obs = number of raw observations)
compute_sigma_ind <- function(df_ah, pf_all, bins_all, spec, lags = c(0L, 3L, 6L, 9L),
                              n_min = n_min_bin, lower = lob, upper = upb) {
  raw_obs <- bind_rows(lapply(lags, function(k)
    df_ah %>% transmute(a0010, a0030 = a0030 - k))) %>%
    distinct()

  pf   <- pf_all %>%
    inner_join(raw_obs, by = c("a0010", "a0030")) %>%
    filter(!is.na(x), x >= lower, x <= upper)
  bins <- bins_all %>%
    inner_join(raw_obs, by = c("a0010", "a0030"))

  cells_qoq <- bin_cell_moments(pf, "qoq", n_min, spec)
  cells_ann <- bin_cell_moments(pf, "ann", n_min, spec)

  raw <- bin_variance_mixture(bins, cells_qoq, spec) %>%
    rename(mu_pi_qoq = mu, sigma_pi_sq_qoq = v) %>%
    left_join(bin_variance_mixture(bins, cells_ann, spec) %>%
                transmute(a0010, a0030, mu_pi_ann = mu, sd_pi_ann = sqrt(v)),
              by = c("a0010", "a0030")) %>%
    filter(!is.na(sigma_pi_sq_qoq))

  ind <- raw %>%
    group_by(a0010) %>%
    summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), n_bin_obs = n(), .groups = "drop")

  cat(sprintf("sigma_pi^2: %d raw observations, %d with a valid bin answer, %d individuals of %d\n",
              nrow(raw_obs), nrow(raw), nrow(ind), n_distinct(df_ah$a0010)))
  list(raw = raw, ind = ind, n_raw_obs = nrow(raw_obs))
}
