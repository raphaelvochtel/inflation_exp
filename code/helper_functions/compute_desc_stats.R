# Descriptive statistics of point forecasts and bin-based beliefs for the population and every binary group.
#   df_desc: raw responses of the AH-sample observations with a valid bin answer: a0010, exp_infl_1y_pf (annual %),
#            mu_pi_ann, sd_pi_ann (annual-scale mean / sd of the bin distribution) and the binary group variables
# Returns one row per group (columns group_label, split ("population" or the panel title), n_obs, n_ind, mean/sd/quartiles
# of the point forecast, within-individual sd, mean of mu_it / sigma_it over all respondent-waves, mean within-individual
# sd of sigma_it).
compute_desc_stats <- function(df_desc, labels = binary_labels, splits = binary_splits) {
  comp_exp_stats <- function(d) {
    within_sd_exp <- d %>%
      group_by(a0010) %>%
      summarise(isd = sd(exp_infl_1y_pf, na.rm = TRUE), .groups = "drop") %>%
      pull(isd) %>%
      mean(na.rm = TRUE)
    data.frame(
      n_obs         = nrow(d),
      n_ind         = n_distinct(d$a0010),
      mean_e        = mean(d$exp_infl_1y_pf, na.rm = TRUE),
      sd_e          = sd(d$exp_infl_1y_pf, na.rm = TRUE),
      q25_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.25, na.rm = TRUE)),
      q50_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.50, na.rm = TRUE)),
      q75_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.75, na.rm = TRUE)),
      within_sd_exp = within_sd_exp
    )
  }

  # pooled over all respondent-waves (i, t): mean of mu_it and sigma_it (bin-mixture mean / sd of the estimation of prior
  # uncertainty, annual scale; sigma_it^2 is the wave-level predictive variance), and the mean over respondents of the
  # within-individual sd of sigma_it
  comp_bin_stats <- function(d) {
    within_sd_bin <- d %>%
      group_by(a0010) %>%
      summarise(isd = sd(sd_pi_ann, na.rm = TRUE), .groups = "drop") %>%
      pull(isd) %>%
      mean(na.rm = TRUE)
    data.frame(
      mean_mu_ann   = mean(d$mu_pi_ann, na.rm = TRUE),
      mean_sd_ann   = mean(d$sd_pi_ann, na.rm = TRUE),
      within_sd_bin = within_sd_bin
    )
  }

  make_row <- function(d, label_text, split_text) {
    cbind(data.frame(group_label = label_text, split = split_text, stringsAsFactors = FALSE),
          comp_exp_stats(d), comp_bin_stats(d))
  }

  out <- list(make_row(df_desc, "Population", "population"))
  for (s in splits) {
    sv  <- paste0(s, "_var")
    lab <- unname(labels[[sv]])
    for (i in seq_along(lab)) {
      d_g <- df_desc[!is.na(df_desc[[sv]]) & df_desc[[sv]] == i, ]
      out[[length(out) + 1L]] <- make_row(d_g, lab[i], cov_labels_map[[sv]])
    }
  }
  bind_rows(out)
}
