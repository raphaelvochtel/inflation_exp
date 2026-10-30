# Dollar boundaries of the two SCE income groups over time. For every entry month (the entrant window of len months that
# starts or ends in that month, see income_window_bounds()) the plot shows the upper bound of the highest bracket in the low
# group (blue) and the lower bound of the lowest bracket in the high group (red); the grey area in between is the omitted
# middle fifth. Only windows that cover len entry months are shown. Uses income_bracket_groups(), i.e. exactly the
# assignment of assign_income_halves_brackets().
#   core_us: raw SCE data with a0010, a0030, inc_raw | output_path: folder | origin: calendar month of wave 1 ("2013-06")
#   window, len: see income_window_bounds() (master: income_window, income_window_len)
plot_income_cutoffs <- function(core_us, output_path, origin, file = "US_income_cutoffs.png",
                                window = income_window, len = income_window_len) {
  edges_lo <- c(0, 10, 20, 30, 40, 50, 60, 75, 100, 150, 200)         # lower bounds of the Q47 brackets 1-11, $ thousand
  edges_hi <- c(10, 20, 30, 40, 50, 60, 75, 100, 150, 200, Inf)       # upper bounds
  ent <- income_entrants(core_us)

  d <- bind_rows(lapply(sort(unique(ent$entry_wave)), function(m) {
    b <- income_window_bounds(m, window, len)
    grp <- income_bracket_groups(ent$inc_q[ent$entry_wave >= b[1] & ent$entry_wave <= b[2]])
    data.frame(wave = m, low_upper = max(edges_hi[grp %in% 1L]), high_lower = min(edges_lo[grp %in% 2L]),
               full = b[1] >= min(ent$entry_wave) & b[2] <= max(ent$entry_wave))
  })) %>%
    filter(full) %>%
    mutate(date = ym(origin) %m+% months(wave - 1), next_date = date %m+% months(1))

  lab_low  <- "upper bound of the low group"
  lab_high <- "lower bound of the high group"
  long <- bind_rows(data.frame(date = d$date, y = d$low_upper,  series = lab_low),
                    data.frame(date = d$date, y = d$high_lower, series = lab_high))
  breaks <- sort(unique(c(d$low_upper, d$high_lower)))
  mid    <- d[round(nrow(d) / 2), ]

  p <- ggplot() +
    geom_rect(data = d, aes(xmin = date, xmax = next_date, ymin = low_upper, ymax = high_lower),
              fill = "grey85", alpha = 0.7) +
    geom_step(data = long, aes(x = date, y = y, colour = series), linewidth = 0.9) +
    annotate("text", x = mid$date, y = (mid$low_upper + mid$high_lower) / 2, label = "omitted middle",
             family = "LM Roman", colour = "grey30", size = 4) +
    scale_colour_manual(values = setNames(c("#006FB4", "#DA2131"), c(lab_low, lab_high)),
                        breaks = c(lab_low, lab_high)) +
    scale_y_continuous(breaks = breaks, labels = paste0("$", breaks, "k"),
                       expand = expansion(mult = c(0.08, 0.08))) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    labs(x = "entry month", y = "income boundary", colour = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          axis.title = element_text(size = 14), axis.text = element_text(size = 12),
          legend.text = element_text(size = 12))

  ggsave(filename = file.path(output_path, file), plot = p, device = "png", width = 7, height = 4, dpi = 300)
  invisible(d)
}
