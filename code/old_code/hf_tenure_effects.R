# Tenure effects plot — Gautier & Montornès (2025) replication
# Removed from active analysis; kept here for reference.
#
# Methodology: regress exp_infl_1y_pf on tenure dummies + wave×country FEs.
# The wave×country FEs (λ_t × μ_c) remove the inflation cycle so that the
# tenure coefficients capture pure panel-conditioning rather than calendar-time
# variation. Plotting raw means instead confounds the two because expectations
# peaked ~12% in 2022 and people at high tenures cluster in different calendar
# periods than people at tenure 1.
#
# Call (before the min_obs_fe filter in EA_analysis.R):
#   plot_tenure_effects(df, base_output_path)

plot_tenure_effects <- function(df, output_path) {
  tenure_df <- df %>%
    arrange(a0010, a0030) %>%
    group_by(a0010) %>%
    mutate(tenure = row_number()) %>%
    ungroup() %>%
    filter(!is.na(exp_infl_1y_pf)) %>%
    mutate(
      tenure_f     = factor(tenure),
      wave_country = factor(paste(a0030, a0020, sep = "_"))
    )

  m        <- lm(exp_infl_1y_pf ~ tenure_f + wave_country, data = tenure_df)
  coef_all <- coef(m)
  se_all   <- sqrt(diag(vcov(m)))

  idx <- grepl("^tenure_f", names(coef_all))

  plot_df <- data.frame(
    tenure   = c(1L, as.integer(sub("tenure_f", "", names(coef_all)[idx]))),
    estimate = c(0,  unname(coef_all[idx])),
    se       = c(0,  unname(se_all[idx]))
  ) %>% arrange(tenure)

  p <- ggplot(plot_df %>% filter(tenure <= 24), aes(x = tenure, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "#707070") +
    geom_ribbon(aes(ymin = estimate - 1.96 * se, ymax = estimate + 1.96 * se),
                fill = "#006FB4", alpha = 0.15) +
    geom_line(colour = "#006FB4", linewidth = 0.8) +
    scale_x_continuous(limits = c(1, 24), breaks = c(1, 6, 12, 18, 24)) +
    labs(
      x = "tenure",
      y = "abs-% deviation to first wave"
    ) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      axis.title = element_text(size = 14),
      axis.text  = element_text(size = 12)
    )

  ggsave(
    filename = file.path(output_path, "tenure_effects.png"),
    plot     = p,
    device   = "png",
    width    = 7,
    height   = 4,
    dpi      = 300
  )
}
