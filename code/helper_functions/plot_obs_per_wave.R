# Bar chart of estimation-sample observations per wave, by group of one split (one file per split).
#   df: estimation sample; split_var: column with the group codes; var_labels: named vector code -> label
#   origin: calendar month of wave 1 ("YYYY-MM"); y_max: upper axis limit
plot_obs_per_wave <- function(df, split_var, var_labels, split_name, output_path,
                              origin, y_max = 15000, x_break_by = "6 months", prefix = "") {
  obs_per_wave <- df %>%
    filter(!is.na(!!sym(split_var))) %>%
    count(!!sym(split_var), a0030) %>%
    mutate(
      date        = ym(origin) + months(a0030 - 1),
      group_label = factor(var_labels[as.character(!!sym(split_var))], levels = unname(var_labels))
    )

  pal        <- c("#006FB4", "#F29527", "#467A39", "#DA2131", "#707070")
  grp_colors <- setNames(pal[seq_along(var_labels)], unname(var_labels))

  p <- ggplot(obs_per_wave, aes(x = date, y = n, fill = group_label)) +
    geom_col(width = 20) +
    scale_x_date(breaks = seq(ym(origin) + months(6), max(obs_per_wave$date), by = x_break_by),
                 date_labels = "%b %Y") +
    scale_y_continuous(limits = c(0, y_max), labels = scales::comma) +
    scale_fill_manual(values = grp_colors) +
    labs(x = NULL, y = "observations", fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
          axis.title = element_text(size = 14), axis.text.y = element_text(size = 12),
          legend.position = c(0.03, 0.97), legend.justification = c("left", "top"),
          legend.background = element_rect(fill = "white", colour = NA))

  ggsave(file.path(output_path, paste0(prefix, "obs_per_wave_", split_name, ".png")), plot = p,
         device = "png", width = 7, height = 4, dpi = 300)
}
