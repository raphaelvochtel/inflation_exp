# Decomposition of the group differences in attention, EA and US bars directly underneath each other.
# Contrast = "high minus low" (joint_contrasts: male - female, old - young, rich - poor, college - no college).
# By the rational-inattention condition  gamma = 1 - lambda / (2 rho^2 sigma^2)  the difference in
#   -log(1 - gamma)  =  log(sigma_a^2/sigma_b^2) + 2 log(rho_a/rho_b) - log(lambda_a/lambda_b)
# splits into a sigma^2 channel (blue), a rho channel (green) and a lambda channel (red); the diamond is the sum (~ the
# difference in gamma). Positive bars raise attention of the first-named group relative to the second.
#   est_ea, est_us: long estimates of one spec (columns split, label, rho, sigma, lambda)
# The rounding robustness works unchanged (its sigma / lambda columns hold the stand-in).
plot_gamma_differences_joint <- function(est_ea, est_us, file, contrasts = joint_contrasts,
                                         width = 7, height = 4.8) {
  chan_order  <- c("lambda", "rho_pi", "sigma_pi_sq")
  chan_colors <- c(sigma_pi_sq = "#006FB4", rho_pi = "#467A39", lambda = "#DA2131")
  bar_hw <- 0.2; step <- 0.55; gap <- 0.95   # half bar height, EA-US distance, distance between splits

  rect_list <- list(); net_list <- list()
  y_breaks  <- numeric(0); y_labels <- character(0)
  tag_df    <- NULL
  y_cur     <- 0

  for (s in names(contrasts)) {
    cc <- contrasts[[s]]
    ys <- c(EA = y_cur, US = y_cur - step)
    for (sv in c("EA", "US")) {
      est <- if (sv == "EA") est_ea else est_us
      ra  <- est[est$split == s & est$label == cc$a, ]
      rb  <- est[est$split == s & est$label == cc$b, ]
      if (nrow(ra) != 1L || nrow(rb) != 1L) next
      vals <- c(ra$rho, ra$sigma, ra$lambda, rb$rho, rb$sigma, rb$lambda)
      if (any(is.na(vals)) || any(vals <= 0)) {
        message("plot_gamma_differences_joint: ", sv, " ", cc$name, " skipped (rho, sigma or lambda not positive)")
        next
      }
      ch <- c(lambda = -log(ra$lambda / rb$lambda), rho_pi = 2 * log(ra$rho / rb$rho),
              sigma_pi_sq = log(ra$sigma / rb$sigma))
      xmin <- numeric(3); xmax <- numeric(3); pos_cum <- 0; neg_cum <- 0
      for (j in seq_along(ch)) {
        if (ch[j] >= 0) { xmin[j] <- pos_cum; xmax[j] <- pos_cum + ch[j]; pos_cum <- xmax[j] }
        else            { xmax[j] <- neg_cum; xmin[j] <- neg_cum + ch[j]; neg_cum <- xmin[j] }
      }
      rect_list[[length(rect_list) + 1L]] <- data.frame(
        channel = chan_order, xmin = xmin, xmax = xmax,
        ymin = ys[[sv]] - bar_hw, ymax = ys[[sv]] + bar_hw, stringsAsFactors = FALSE)
      net_list[[length(net_list) + 1L]] <- data.frame(x = sum(ch), y = ys[[sv]])
    }
    y_breaks <- c(y_breaks, mean(ys)); y_labels <- c(y_labels, cc$name)
    if (is.null(tag_df)) tag_df <- data.frame(label = c("EA", "US"), y = unname(ys))   # tags at the first bars only
    y_cur <- y_cur - step - gap
  }

  rect_df <- do.call(rbind, rect_list)
  net_df  <- do.call(rbind, net_list)
  if (is.null(rect_df) || nrow(rect_df) == 0L) return(invisible(NULL))
  rect_df$channel <- factor(rect_df$channel, levels = chan_order)

  xr <- range(c(rect_df$xmin, rect_df$xmax, 0))
  # tags just right of the bars of the first split (the only row that carries them); the x range is symmetric around 0,
  # so the bars stay centered in the panel
  first_rows <- rect_df$ymin >= min(tag_df$y) - bar_hw - 1e-9
  tag_df$x <- max(rect_df$xmax[first_rows], 0) + 0.04 * diff(xr)
  x_lim <- max(abs(xr), tag_df$x[1L] + 0.08 * diff(xr))

  p <- ggplot() +
    geom_vline(xintercept = 0, linewidth = 0.45, color = "grey20") +
    geom_rect(data = rect_df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = channel)) +
    geom_point(data = net_df, aes(x = x, y = y), shape = 23, size = 3.2,
               fill = "white", color = "black", stroke = 1.0) +
    geom_text(data = tag_df, aes(x = x, y = y, label = label), hjust = 0, size = 4.2, fontface = "bold",
              family = "LM Roman", color = "grey25") +
    scale_fill_manual(values = chan_colors) +
    scale_y_continuous(breaks = y_breaks, labels = y_labels) +
    coord_cartesian(xlim = c(-x_lim, x_lim)) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      legend.position    = "none",
      panel.grid.major.y = element_blank(),
      axis.text.x        = element_text(size = 12),
      axis.text.y        = element_text(size = 13, face = "bold")
    )

  ggsave(filename = file, plot = p, device = "png", width = width, height = height, dpi = 300)
  invisible(p)
}
