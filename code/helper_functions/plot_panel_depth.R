# Histogram of respondent panel depth (number of waves per respondent). Blue = at least one valid AH observation.
# raw: respondent-wave panel after the raw-observation cap (one row per respondent-wave, column a0010; respondents with more
#      rows than the cap are counted at the cap, i.e. they are stacked on the last bar); df: AH observations (e.g. the `fd` sample).
# legend: FALSE leaves the legend out (the colours are the same in the EA and US plot); otherwise it sits inside the panel, top right.
plot_panel_depth <- function(raw, df, output_path, prefix = "", legend = TRUE) {
  panel_depth_df <- raw %>%
    group_by(a0010) %>%
    summarise(n_waves = n(), .groups = "drop") %>%
    mutate(group = ifelse(a0010 %in% df$a0010, "at least one complete obs", "no complete obs")) %>%
    count(n_waves, group)

  p <- panel_depth_df %>%
    ggplot(aes(x = n_waves, y = n, fill = group)) +
    geom_col(position = "stack", width = 0.8) +
    scale_x_continuous(breaks = sort(unique(c(1, seq(5, max(panel_depth_df$n_waves), by = 5), max(panel_depth_df$n_waves))))) +
    scale_y_continuous(labels = scales::comma) +
    scale_fill_manual(
      values = c("at least one complete obs" = "#006FB4", "no complete obs" = "#707070"),
      breaks = c("at least one complete obs", "no complete obs")
    ) +
    labs(y = "respondents", x = "tenure", fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(legend.position = if (legend) c(0.97, 0.97) else "none",
          legend.justification = c("right", "top"),
          legend.background = element_rect(fill = "white", colour = NA),
          axis.title = element_text(size = 14),
          axis.text  = element_text(size = 12))

  ggsave(filename = file.path(output_path, paste0(prefix, "panel_depth.png")), plot = p,
         device = "png", width = 7, height = 4, dpi = 300)
}
