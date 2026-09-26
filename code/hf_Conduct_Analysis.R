
#### Utility ####

wald_test <- function(H_fun, beta, V) {
  J     <- numDeriv::jacobian(H_fun, beta)
  if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
  cov_H <- J %*% V %*% t(J)
  H_val <- H_fun(beta)
  W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
  pchisq(W, df = length(H_val), lower.tail = FALSE)
}


#### Diagnostic plots ####

plot_panel_depth <- function(core, df, output_path) {
  panel_depth_df <- core %>%
    group_by(a0010) %>%
    summarise(n_waves = n(), .groups = "drop") %>%
    mutate(group = ifelse(
      a0010 %in% df$a0010,
      "at least one complete obs",
      "no complete obs"
    )) %>%
    count(n_waves, group)

  p <- panel_depth_df %>%
    ggplot(aes(x = n_waves, y = n, fill = group)) +
    geom_col(position = "stack", width = 0.8) +
    scale_x_continuous(
      breaks = c(1, seq(5, max(panel_depth_df$n_waves), by = 5))
    ) +
    scale_y_continuous(labels = scales::comma) +
    scale_fill_manual(
      values = c("at least one complete obs" = "#006FB4", "no complete obs" = "#707070"),
      breaks = c("at least one complete obs", "no complete obs")
    ) +
    labs(y = "respondents", x = "tenure", fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(legend.position = c(0.97, 0.97),
          legend.justification = c("right", "top"),
          legend.background = element_rect(fill = "white", colour = NA),
          axis.title = element_text(size = 14),
          axis.text  = element_text(size = 12))

  ggsave(
    filename = file.path(output_path, "panel_depth.png"),
    plot     = p,
    device   = "png",
    width    = 7,
    height   = 4,
    dpi      = 300
  )
}


plot_obs_per_wave <- function(df, split_var, var_labels, legend_title, split_name, output_path) {
  obs_per_wave <- df %>%
    filter(!is.na(!!sym(split_var))) %>%
    count(!!sym(split_var), a0030) %>%
    mutate(
      date        = ym("2020-01") + months(a0030 - 1),
      group_label = factor(var_labels[as.character(!!sym(split_var))], levels = unname(var_labels))
    )

  pal        <- c("#006FB4", "#F29527", "#467A39", "#DA2131", "#707070")
  grp_colors <- setNames(pal[seq_along(var_labels)], unname(var_labels))

  p <- ggplot(obs_per_wave, aes(x = date, y = n, fill = group_label)) +
    geom_col(width = 20) +
    scale_x_date(breaks = seq(ym("2020-07"), max(obs_per_wave$date), by = "6 months"),
                 date_labels = "%b %Y") +
    scale_y_continuous(limits = c(0, 15000), labels = scales::comma) +
    scale_fill_manual(values = grp_colors) +
    labs(x = NULL, y = "observations", fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
          axis.title = element_text(size = 14), axis.text.y = element_text(size = 12),
          legend.position = c(0.03, 0.97), legend.justification = c("left", "top"),
          legend.background = element_rect(fill = "white", colour = NA))

  ggsave(file.path(output_path, paste0("obs_per_wave_", split_name, ".png")), plot = p,
         device = "png", width = 7, height = 4, dpi = 300)
}


plot_attrition_by_split <- function(df_comb, split_var, var_labels, legend_title, split_name,
                                    output_path, ah_ids) {
  # Solid lines: all individuals. Dashed: AH estimation sample.
  ind_comb <- df_comb %>%
    filter(!is.na(!!sym(split_var))) %>%
    arrange(a0010, a0030) %>%
    group_by(a0010) %>%
    summarise(max_tenure = n(), grp = first(!!sym(split_var)), .groups = "drop")
  ind_filtered <- ind_comb %>% filter(a0010 %in% ah_ids)
  max_t <- max(ind_comb$max_tenure)

  make_curves <- function(idata) {
    bind_rows(lapply(names(var_labels), function(g) {
      mt <- idata$max_tenure[!is.na(idata$grp) & as.character(idata$grp) == g]
      if (length(mt) == 0) return(NULL)
      tibble(group = var_labels[[g]], tenure = seq_len(max_t),
             pct = vapply(seq_len(max_t), function(t) mean(mt >= t) * 100, numeric(1)))
    }))
  }

  att_comb     <- make_curves(ind_comb)
  att_filtered <- make_curves(ind_filtered)

  pal        <- c("#006FB4", "#F29527", "#467A39", "#DA2131", "#707070")
  grp_colors <- setNames(pal[seq_along(var_labels)], unname(var_labels))

  p <- ggplot() +
    geom_line(data = att_comb,     aes(x = tenure, y = pct, color = group),
              linetype = "solid",  linewidth = 0.8) +
    geom_line(data = att_filtered, aes(x = tenure, y = pct, color = group),
              linetype = "dashed", linewidth = 0.6) +
    scale_x_continuous(limits = c(1, 24), breaks = seq(0, 24, by = 6),
                       expand = expansion(0)) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    scale_color_manual(values = grp_colors) +
    labs(x = "Tenure", y = "Attrition", color = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(legend.position = c(0.97, 0.97), legend.justification = c("right", "top"),
          legend.background = element_rect(fill = "white", colour = NA),
          axis.text = element_text(size = 11), axis.title = element_text(size = 12))

  ggsave(filename = file.path(output_path, paste0("attrition_", split_name, ".png")),
         plot = p, device = "png", width = 7, height = 4, dpi = 300)
}


plot_bin_variance_ts <- function(df_desc, split_var, var_labels, legend_title,
                                split_name, output_path) {
  plot_df <- df_desc %>%
    filter(!is.na(!!sym(split_var)), !is.na(sd_pi_ann)) %>%
    mutate(
      var_pi_ann  = sd_pi_ann^2,
      date        = ym("2020-01") + months(a0030 - 1),
      group_label = factor(var_labels[as.character(!!sym(split_var))],
                           levels = unname(var_labels))
    ) %>%
    group_by(group_label, date) %>%
    summarise(mean_var = mean(var_pi_ann, na.rm = TRUE), .groups = "drop")

  pal        <- c("#006FB4", "#F29527", "#467A39", "#DA2131", "#707070")
  grp_colors <- setNames(pal[seq_along(var_labels)], unname(var_labels))

  p <- ggplot(plot_df, aes(x = date, y = mean_var, color = group_label)) +
    geom_line(linewidth = 0.8) +
    scale_x_date(breaks = seq(ym("2020-07"), max(plot_df$date), by = "6 months"),
                 date_labels = "%b %Y") +
    scale_color_manual(values = grp_colors) +
    labs(x = NULL, y = NULL, color = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
          axis.title = element_text(size = 14), axis.text.y = element_text(size = 12),
          legend.position = c(0.97, 0.97), legend.justification = c("right", "top"),
          legend.background = element_rect(fill = "white", colour = NA))

  ggsave(file.path(output_path, paste0("bin_variance_ts_", split_name, ".png")),
         plot = p, device = "png", width = 7, height = 4, dpi = 300)
}


#### Gamma differences plot ####

plot_gamma_differences <- function(results, output_path,
                                   filename = "gamma_differences.png",
                                   instrument = "iv9",
                                   comparisons = NULL,
                                   sigma_col = "sigma_pi_sq",
                                   lambda_col = NULL,
                                   width = 7, height = 6) {

  if (is.null(comparisons)) {
    comparisons <- list(
      list(a = "male",            b = "female",          split = "gender"),
      list(a = "18-34",           b = "35-49",           split = "age"),
      list(a = "50-70",           b = "35-49",           split = "age"),
      list(a = "71+",             b = "35-49",           split = "age"),
      list(a = "Q1",              b = "Q3",              split = "quint"),
      list(a = "Q2",              b = "Q3",              split = "quint"),
      list(a = "Q4",              b = "Q3",              split = "quint"),
      list(a = "Q5",              b = "Q3",              split = "quint"),
      list(a = "lower sec.", b = "higher sec.", split = "educ"),
      list(a = "higher",          b = "higher sec.", split = "educ")
    )
  }

  rho_col    <- paste0("rho_", instrument)
  if (is.null(lambda_col)) lambda_col <- paste0("lambda_", instrument)

  chan_order  <- c("lambda", "rho_pi", "sigma_pi_sq")
  chan_colors <- c(sigma_pi_sq = "#006FB4", rho_pi = "#467A39", lambda = "#DA2131")

  rect_list   <- list()
  net_list    <- list()
  y_positions <- numeric(0)
  y_labels    <- character(0)
  prev_split  <- NULL
  y_cur       <- 0
  bar_hw      <- 0.275

  for (k in seq_along(comparisons)) {
    comp <- comparisons[[k]]
    r_a  <- results[results$split == comp$split & results$label == comp$a, ]
    r_b  <- results[results$split == comp$split & results$label == comp$b, ]
    if (nrow(r_a) != 1 || nrow(r_b) != 1) next

    vals <- c(r_a[[rho_col]], r_a[[sigma_col]], r_a[[lambda_col]],
              r_b[[rho_col]], r_b[[sigma_col]], r_b[[lambda_col]])
    if (any(is.na(vals)) || any(vals <= 0)) next

    sigma_ch  <-  log(r_a[[sigma_col]] / r_b[[sigma_col]])
    rho_ch    <-  2 * log(r_a[[rho_col]] / r_b[[rho_col]])
    lambda_ch <- -log(r_a[[lambda_col]] / r_b[[lambda_col]])
    net       <- sigma_ch + rho_ch + lambda_ch

    if (!is.null(prev_split))
      y_cur <- y_cur - ifelse(comp$split != prev_split, 1.6, 1.0)
    prev_split <- comp$split

    y_positions <- c(y_positions, y_cur)
    y_labels <- c(y_labels,
      if (!is.null(comp$label)) comp$label
      else paste0(comp$a, " – ", comp$b))

    ch_vals <- setNames(c(lambda_ch, rho_ch, sigma_ch), chan_order)
    xmin <- numeric(3); xmax <- numeric(3)
    pos_cum <- 0; neg_cum <- 0
    for (j in seq_along(ch_vals)) {
      if (ch_vals[j] >= 0) {
        xmin[j] <- pos_cum; xmax[j] <- pos_cum + ch_vals[j]; pos_cum <- xmax[j]
      } else {
        xmax[j] <- neg_cum; xmin[j] <- neg_cum + ch_vals[j]; neg_cum <- xmin[j]
      }
    }

    rect_list[[k]] <- data.frame(
      channel = chan_order, xmin = xmin, xmax = xmax,
      ymin = y_cur - bar_hw, ymax = y_cur + bar_hw,
      stringsAsFactors = FALSE)
    net_list[[k]] <- data.frame(x = net, y = y_cur)
  }

  rect_df <- do.call(rbind, rect_list)
  net_df  <- do.call(rbind, net_list)
  if (is.null(rect_df) || nrow(rect_df) == 0) return(invisible(NULL))

  rect_df$channel <- factor(rect_df$channel, levels = chan_order)

  p <- ggplot() +
    geom_vline(xintercept = 0, linewidth = 0.45, color = "grey20") +
    geom_rect(data = rect_df,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = channel)) +
    geom_point(data = net_df, aes(x = x, y = y),
               shape = 23, size = 3.5,
               fill = "white", color = "black", stroke = 1.0) +
    scale_fill_manual(values = chan_colors) +
    scale_y_continuous(breaks = y_positions, labels = y_labels) +
    scale_x_continuous(expand = expansion(mult = 0.08)) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      legend.position    = "none",
      panel.grid.major.y = element_blank(),
      axis.text.x        = element_text(size = 12),
      axis.text.y        = element_text(size = 13, face = "bold")
    )

  ggsave(filename = file.path(output_path, filename),
         plot = p, device = "png", width = width, height = height, dpi = 300)
  invisible(p)
}


#### Multi-results gamma differences plot ####

plot_gamma_differences_multi <- function(results_list, output_path,
                                         filename = "gamma_differences_multi.png",
                                         instrument = "iv9",
                                         comparisons = NULL,
                                         bar_hw = 0.25,
                                         width = 8, height = 9) {
  # results_list: named list of results dataframes (e.g. list("Full" = r1, "W1" = r2, "W2" = r3))
  # Draws multiple bars per comparison, one per element of results_list.

  if (is.null(comparisons)) {
    comparisons <- list(
      list(a = "male",            b = "female",          split = "gender"),
      list(a = "18-34",           b = "35-49",           split = "age"),
      list(a = "50-70",           b = "35-49",           split = "age"),
      list(a = "71+",             b = "35-49",           split = "age"),
      list(a = "Q1",              b = "Q3",              split = "quint"),
      list(a = "Q2",              b = "Q3",              split = "quint"),
      list(a = "Q4",              b = "Q3",              split = "quint"),
      list(a = "Q5",              b = "Q3",              split = "quint"),
      list(a = "lower sec.", b = "higher sec.", split = "educ"),
      list(a = "higher",          b = "higher sec.", split = "educ")
    )
  }

  rho_col    <- paste0("rho_", instrument)
  lambda_col <- paste0("lambda_", instrument)

  chan_order  <- c("lambda", "rho_pi", "sigma_pi_sq")
  chan_colors <- c(sigma_pi_sq = "#006FB4", rho_pi = "#467A39", lambda = "#DA2131")

  n_sets   <- length(results_list)
  set_names <- names(results_list)
  bar_gap  <- 2 * bar_hw + 0.04

  rect_list <- list()
  net_list  <- list()
  y_positions <- numeric(0)
  y_labels    <- character(0)
  set_y_pos   <- numeric(0)
  set_x_pos   <- numeric(0)
  set_lab     <- character(0)
  prev_split  <- NULL
  y_cur       <- 0

  for (k in seq_along(comparisons)) {
    comp <- comparisons[[k]]

    if (!is.null(prev_split))
      y_cur <- y_cur - ifelse(comp$split != prev_split, 1.4 + (n_sets - 1) * bar_gap,
                              0.9 + (n_sets - 1) * bar_gap)
    prev_split <- comp$split

    comp_label <- if (!is.null(comp$label)) comp$label
                  else paste0(comp$a, " – ", comp$b)
    y_positions <- c(y_positions, y_cur)
    y_labels    <- c(y_labels, comp_label)

    for (s in seq_along(results_list)) {
      res <- results_list[[s]]
      r_a <- res[res$split == comp$split & res$label == comp$a, ]
      r_b <- res[res$split == comp$split & res$label == comp$b, ]
      if (nrow(r_a) != 1 || nrow(r_b) != 1) next

      vals <- c(r_a[[rho_col]], r_a$sigma_pi_sq, r_a[[lambda_col]],
                r_b[[rho_col]], r_b$sigma_pi_sq, r_b[[lambda_col]])
      if (any(is.na(vals)) || any(vals <= 0)) next

      sigma_ch  <-  log(r_a$sigma_pi_sq / r_b$sigma_pi_sq)
      rho_ch    <-  2 * log(r_a[[rho_col]] / r_b[[rho_col]])
      lambda_ch <- -log(r_a[[lambda_col]] / r_b[[lambda_col]])
      net       <- sigma_ch + rho_ch + lambda_ch

      y_bar <- y_cur - (s - 1) * bar_gap

      ch_vals <- setNames(c(lambda_ch, rho_ch, sigma_ch), chan_order)
      xmin <- numeric(3); xmax <- numeric(3)
      pos_cum <- 0; neg_cum <- 0
      for (j in seq_along(ch_vals)) {
        if (ch_vals[j] >= 0) {
          xmin[j] <- pos_cum; xmax[j] <- pos_cum + ch_vals[j]; pos_cum <- xmax[j]
        } else {
          xmax[j] <- neg_cum; xmin[j] <- neg_cum + ch_vals[j]; neg_cum <- xmin[j]
        }
      }

      if (k == 1) {
        set_y_pos <- c(set_y_pos, y_bar)
        set_x_pos <- c(set_x_pos, pos_cum)
        set_lab   <- c(set_lab, set_names[s])
      }

      rect_list[[length(rect_list) + 1]] <- data.frame(
        channel = chan_order, xmin = xmin, xmax = xmax,
        ymin = y_bar - bar_hw, ymax = y_bar + bar_hw,
        stringsAsFactors = FALSE)
      net_list[[length(net_list) + 1]] <- data.frame(x = net, y = y_bar)
    }
  }

  rect_df <- do.call(rbind, rect_list)
  net_df  <- do.call(rbind, net_list)
  if (is.null(rect_df) || nrow(rect_df) == 0) return(invisible(NULL))

  rect_df$channel <- factor(rect_df$channel, levels = chan_order)

  # Set labels, placed just to the right of each of the top group's bars
  set_label_df <- data.frame(x = set_x_pos, y = set_y_pos, label = set_lab, stringsAsFactors = FALSE)

  # Comparison labels at the top bar position of each group
  comp_label_df <- data.frame(y = y_positions, label = y_labels, stringsAsFactors = FALSE)

  p <- ggplot() +
    geom_vline(xintercept = 0, linewidth = 0.45, color = "grey20") +
    geom_rect(data = rect_df,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = channel)) +
    geom_point(data = net_df, aes(x = x, y = y),
               shape = 23, size = 3.0,
               fill = "white", color = "black", stroke = 0.9) +
    geom_text(data = set_label_df,
              aes(x = x, y = y, label = label),
              hjust = 0, nudge_x = 0.1, size = 4.2, fontface = "bold", color = "grey20") +
    scale_fill_manual(values = chan_colors) +
    scale_y_continuous(breaks = comp_label_df$y, labels = comp_label_df$label) +
    scale_x_continuous(expand = expansion(mult = c(0.22, 0.08))) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      legend.position    = "none",
      panel.grid.major.y = element_blank(),
      axis.text.x        = element_text(size = 11),
      axis.text.y        = element_text(size = 12, face = "bold"),
      plot.margin        = margin(5, 10, 5, 5)
    )

  ggsave(filename = file.path(output_path, filename),
         plot = p, device = "png", width = width, height = height, dpi = 300)
  invisible(p)
}


#### Estimation ####

conduct_rev_att <- function(split, split_labels, data) {
  # AH-IV estimates for two instruments (E_tm6, E_tm9) on the same sample.
  # Returns raw betas + VCVs plus derived gamma, rho, and Wald test p-values.
  # lambda_tilde (which also needs sigma_pi_sq from bins) is computed in EA_analysis.R.

  N         <- length(split_labels)
  splits    <- seq_along(split_labels)
  split_var <- paste0(split, "_var")

  df_est <- data

  n_obs <- setNames(
    sapply(splits, function(i) sum(df_est[[split_var]] == i, na.rm = TRUE)),
    split_labels
  )
  n_ind <- setNames(
    sapply(splits, function(i) n_distinct(df_est$a0010[df_est[[split_var]] == i])),
    split_labels
  )

  # Run one AH-IV spec; pfx is "iv6" or "iv9"
  run_spec <- function(instrument, pfx) {
    beta      <- numeric(0)
    V_list    <- list()
    f_stat_v  <- setNames(numeric(N), split_labels)
    se_c1_v   <- setNames(numeric(N), split_labels)
    se_c2_v   <- setNames(numeric(N), split_labels)

    for (i in splits) {
      lbl  <- split_labels[i]
      df_g <- df_est %>% filter(!!sym(split_var) == i)

      m_g <- feols(
        as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
        data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE
      )
      c1_g <- coef(m_g)["fit_d_E_tm3"]
      c2_g <- coef(m_g)["d_infl_tm1"]
      V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]

      f_stat_v[lbl] <- tryCatch({
        val <- fitstat(m_g, "ivf")[[1L]][["stat"]]
        if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
      }, error = function(e) NA_real_)
      se_c1_v[lbl]  <- sqrt(V_g[1L, 1L])
      se_c2_v[lbl]  <- sqrt(V_g[2L, 2L])

      nm   <- c(paste0("c1_", pfx, "_", lbl), paste0("c2_", pfx, "_", lbl))
      b    <- c(c1_g, c2_g); names(b) <- nm
      beta <- c(beta, b)
      dimnames(V_g) <- list(nm, nm)
      V_list[[lbl]] <- V_g
    }

    # Block-diagonal joint VCV (zero cross-group blocks since groups are mutually exclusive)
    V_full <- matrix(0, 2 * N, 2 * N,
                     dimnames = list(names(beta), names(beta)))
    for (i in splits) {
      pos <- (2 * i - 1):(2 * i)
      V_full[pos, pos] <- V_list[[split_labels[i]]]
    }

    gamma    <- setNames(numeric(N), split_labels)
    se_gamma <- setNames(numeric(N), split_labels)
    rho      <- setNames(numeric(N), split_labels)
    se_rho   <- setNames(numeric(N), split_labels)

    for (i in splits) {
      lbl <- split_labels[i]
      c1  <- beta[paste0("c1_", pfx, "_", lbl)]
      c2  <- beta[paste0("c2_", pfx, "_", lbl)]
      rho[i]   <- c1 + c2
      gamma[i] <- c2 / (c1 + c2)

      V_g <- V_full[(2 * i - 1):(2 * i), (2 * i - 1):(2 * i)]
      grad_g      <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
      se_gamma[i] <- sqrt(as.numeric(t(grad_g) %*% V_g %*% grad_g))
      se_rho[i]   <- sqrt(sum(V_g))  # SE of c1+c2
    }

    H_gamma <- function(b) {
      g <- sapply(splits, function(i) {
        c1_i <- b[paste0("c1_", pfx, "_", split_labels[i])]
        c2_i <- b[paste0("c2_", pfx, "_", split_labels[i])]
        c2_i / (c1_i + c2_i)
      })
      sapply(2:N, function(i) g[i] - g[1])
    }
    H_rho <- function(b) {
      r <- sapply(splits, function(i)
        b[paste0("c1_", pfx, "_", split_labels[i])] +
        b[paste0("c2_", pfx, "_", split_labels[i])])
      sapply(2:N, function(i) r[i] - r[1])
    }

    c1_vec <- setNames(
      sapply(split_labels, function(lbl) beta[paste0("c1_", pfx, "_", lbl)]),
      split_labels
    )
    c2_vec <- setNames(
      sapply(split_labels, function(lbl) beta[paste0("c2_", pfx, "_", lbl)]),
      split_labels
    )
    H_c1 <- function(b) {
      c1 <- sapply(splits, function(i) b[paste0("c1_", pfx, "_", split_labels[i])])
      sapply(2:N, function(i) c1[i] - c1[1])
    }
    H_c2 <- function(b) {
      c2 <- sapply(splits, function(i) b[paste0("c2_", pfx, "_", split_labels[i])])
      sapply(2:N, function(i) c2[i] - c2[1])
    }
    list(
      gamma    = gamma,    se_gamma = se_gamma,
      rho      = rho,      se_rho   = se_rho,
      p_gamma  = wald_test(H_gamma, beta, V_full),
      p_rho    = wald_test(H_rho,   beta, V_full),
      p_c1     = wald_test(H_c1,    beta, V_full),
      p_c2     = wald_test(H_c2,    beta, V_full),
      beta     = beta,     V        = V_full,
      c1       = c1_vec,   se_c1    = se_c1_v,
      c2       = c2_vec,   se_c2    = se_c2_v,
      f_stat   = f_stat_v
    )
  }

  iv6 <- run_spec("E_tm6", "iv6")
  iv9 <- run_spec("E_tm9", "iv9")

  list(
    gamma_iv6    = iv6$gamma,    se_iv6       = iv6$se_gamma,
    rho_iv6      = iv6$rho,      se_rho_iv6   = iv6$se_rho,
    p_gamma_iv6  = iv6$p_gamma,  p_rho_iv6    = iv6$p_rho,
    p_c1_iv6     = iv6$p_c1,     p_c2_iv6     = iv6$p_c2,
    beta_iv6     = iv6$beta,     V_iv6        = iv6$V,
    c1_iv6       = iv6$c1,       se_c1_iv6    = iv6$se_c1,
    c2_iv6       = iv6$c2,       se_c2_iv6    = iv6$se_c2,
    f_stat_iv6   = iv6$f_stat,
    gamma_iv9    = iv9$gamma,    se_iv9       = iv9$se_gamma,
    rho_iv9      = iv9$rho,      se_rho_iv9   = iv9$se_rho,
    p_gamma_iv9  = iv9$p_gamma,  p_rho_iv9    = iv9$p_rho,
    p_c1_iv9     = iv9$p_c1,     p_c2_iv9     = iv9$p_c2,
    beta_iv9     = iv9$beta,     V_iv9        = iv9$V,
    c1_iv9       = iv9$c1,       se_c1_iv9    = iv9$se_c1,
    c2_iv9       = iv9$c2,       se_c2_iv9    = iv9$se_c2,
    f_stat_iv9   = iv9$f_stat,
    n            = n_obs,        individuals  = n_ind
  )
}


conduct_rev_att_tenure <- function(split, split_labels, data) {
  # Robustness check: adds a within-individual survey-tenure control
  # d_log_tenure = log(tau_t) - log(tau_{t-1}) to the AH-IV FD equation,
  # following the non-linear tenure-decay functional form documented for the
  # CES by Gautier et al. (2025) (respondents state lower expectations the
  # longer they have been in the survey). f(tau) = alpha*log(tau) implies
  # Delta_3 f = alpha*[log(tau_t) - log(tau_{t-3})]; using raw tenure tau_{t-1}
  # as the lagged value captures the step-size of each AH observation's
  # advancement in the panel. No intercept: under the log spec no constant
  # survives first-differencing. Single spec (E_tm9 instrument, ME-free) --
  # this is a robustness check against the main iv9 table, not a second
  # full decomposition table.

  N         <- length(split_labels)
  splits    <- seq_along(split_labels)
  split_var <- paste0(split, "_var")

  df_est <- data %>% mutate(d_log_tenure = log(tenure) - log(tenure - 1L))

  n_obs <- setNames(
    sapply(splits, function(i) sum(df_est[[split_var]] == i, na.rm = TRUE)),
    split_labels
  )
  n_ind <- setNames(
    sapply(splits, function(i) n_distinct(df_est$a0010[df_est[[split_var]] == i])),
    split_labels
  )

  beta     <- numeric(0)
  V_list   <- list()
  f_stat_v <- setNames(numeric(N), split_labels)
  se_c1_v  <- setNames(numeric(N), split_labels)
  se_c2_v  <- setNames(numeric(N), split_labels)

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(split_var) == i)

    m_g <- feols(
      d_E_t ~ 0 + d_infl_tm1 + d_log_tenure | d_E_tm3 ~ 0 + E_tm9,
      data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE
    )
    c1_g <- coef(m_g)["fit_d_E_tm3"]
    c2_g <- coef(m_g)["d_infl_tm1"]
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]

    f_stat_v[lbl] <- tryCatch({
      val <- fitstat(m_g, "ivf")[[1L]][["stat"]]
      if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
    }, error = function(e) NA_real_)
    se_c1_v[lbl] <- sqrt(V_g[1L, 1L])
    se_c2_v[lbl] <- sqrt(V_g[2L, 2L])

    nm   <- c(paste0("c1_", lbl), paste0("c2_", lbl))
    b    <- c(c1_g, c2_g); names(b) <- nm
    beta <- c(beta, b)
    dimnames(V_g) <- list(nm, nm)
    V_list[[lbl]] <- V_g
  }

  V_full <- matrix(0, 2 * N, 2 * N, dimnames = list(names(beta), names(beta)))
  for (i in splits) {
    pos <- (2 * i - 1):(2 * i)
    V_full[pos, pos] <- V_list[[split_labels[i]]]
  }

  gamma    <- setNames(numeric(N), split_labels)
  se_gamma <- setNames(numeric(N), split_labels)
  rho      <- setNames(numeric(N), split_labels)
  se_rho   <- setNames(numeric(N), split_labels)

  for (i in splits) {
    lbl <- split_labels[i]
    c1  <- beta[paste0("c1_", lbl)]
    c2  <- beta[paste0("c2_", lbl)]
    rho[i]   <- c1 + c2
    gamma[i] <- c2 / (c1 + c2)

    V_g <- V_full[(2 * i - 1):(2 * i), (2 * i - 1):(2 * i)]
    grad_g      <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
    se_gamma[i] <- sqrt(as.numeric(t(grad_g) %*% V_g %*% grad_g))
    se_rho[i]   <- sqrt(sum(V_g))
  }

  H_gamma <- function(b) {
    g <- sapply(splits, function(i) {
      c1_i <- b[paste0("c1_", split_labels[i])]
      c2_i <- b[paste0("c2_", split_labels[i])]
      c2_i / (c1_i + c2_i)
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  H_rho <- function(b) {
    r <- sapply(splits, function(i)
      b[paste0("c1_", split_labels[i])] + b[paste0("c2_", split_labels[i])])
    sapply(2:N, function(i) r[i] - r[1])
  }
  c1_vec <- setNames(sapply(split_labels, function(lbl) beta[paste0("c1_", lbl)]), split_labels)
  c2_vec <- setNames(sapply(split_labels, function(lbl) beta[paste0("c2_", lbl)]), split_labels)
  H_c1 <- function(b) {
    c1 <- sapply(splits, function(i) b[paste0("c1_", split_labels[i])])
    sapply(2:N, function(i) c1[i] - c1[1])
  }
  H_c2 <- function(b) {
    c2 <- sapply(splits, function(i) b[paste0("c2_", split_labels[i])])
    sapply(2:N, function(i) c2[i] - c2[1])
  }

  list(
    gamma = gamma, se_gamma = se_gamma,
    rho   = rho,   se_rho   = se_rho,
    p_gamma = wald_test(H_gamma, beta, V_full),
    p_rho   = wald_test(H_rho,   beta, V_full),
    p_c1    = wald_test(H_c1,    beta, V_full),
    p_c2    = wald_test(H_c2,    beta, V_full),
    beta = beta, V = V_full,
    c1 = c1_vec, se_c1 = se_c1_v,
    c2 = c2_vec, se_c2 = se_c2_v,
    f_stat = f_stat_v,
    n = n_obs, individuals = n_ind
  )
}
