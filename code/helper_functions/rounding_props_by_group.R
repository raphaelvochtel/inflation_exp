# Group means of the rounding propensities (raw and corrected) and of the rounding-based sigma stand-in, for the
# population and every binary group. round_ind: output of compute_rounding_sigma(); demog: one row per individual with
# the binary group variables (make_binary_demog()). Returns one row per (split, label).
rounding_props_by_group <- function(round_ind, demog, labels = binary_labels, splits = binary_splits) {
  d_all <- demog %>% inner_join(round_ind, by = "a0010")

  summarize_rounding <- function(d) {
    data.frame(
      raw_0_5  = mean(d$p_0_5),  raw_1  = mean(d$p_1),  raw_2  = mean(d$p_2),
      raw_2_5  = mean(d$p_2_5),  raw_5  = mean(d$p_5),  raw_10 = mean(d$p_10),  raw_20 = mean(d$p_20),
      corr_0_5 = mean(d$corr_0_5), corr_1 = mean(d$corr_1), corr_2 = mean(d$corr_2),
      corr_2_5 = mean(d$corr_2_5), corr_5 = mean(d$corr_5), corr_10 = mean(d$corr_10),
      corr_20  = mean(d$corr_20),
      sigma_round_sq    = mean(d$sigma_pi_sq_i),
      se_sigma_round_sq = sd(d$sigma_pi_sq_i) / sqrt(nrow(d)),
      n_ind             = nrow(d)
    )
  }

  out <- cbind(data.frame(split = "population", label = "combined", stringsAsFactors = FALSE),
               summarize_rounding(d_all))
  for (s in splits) {
    sv  <- paste0(s, "_var")
    lab <- unname(labels[[sv]])
    for (i in seq_along(lab)) {
      d_g <- d_all[!is.na(d_all[[sv]]) & d_all[[sv]] == i, ]
      if (nrow(d_g) == 0L) next
      out <- rbind(out, cbind(data.frame(split = s, label = lab[i], stringsAsFactors = FALSE),
                              summarize_rounding(d_g)))
    }
  }
  out
}
