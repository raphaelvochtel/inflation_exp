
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


att_by_compl_obs_group <- function(data, output_path) {

  # bins defined in AH-obs terms; AH obs = raw - 6 for continuously observed individuals.
  # data should already be capped at first 18 AH obs per individual, so the last
  # bin (c(18,18)) captures both "raw = 24" and "raw > 24, capped" individuals.
  bins <- list(
    c(3,  5),   # raw  9-11
    c(6,  8),   # raw 12-14
    c(9,  11),  # raw 15-17
    c(12, 14),  # raw 18-20
    c(15, 17),  # raw 21-23
    c(18, 18)   # raw 24 (includes long-tenure individuals capped at 18 AH obs)
  )
  loop_labels    <- c("9-11", "12-14", "15-17", "18-20", "21-23", "24")
  bin_labels     <- c("9-11", "12-14", "15-17", "18-20", "21-23", "24")
  bin_labels_raw <- c("9-11\n(3-5)", "12-14\n(6-8)",
                      "15-17\n(9-11)", "18-20\n(12-14)", "21-23\n(15-17)",
                      "24\n(18)")

  results <- data.frame(
    bin_label = character(), gamma = numeric(), se_gamma = numeric(),
    n_obs = integer(), n_ind = integer()
  )

  for (i in seq_along(bins)) {
    lo <- bins[[i]][1]; hi <- bins[[i]][2]

    df_iter <- data %>%
      group_by(a0010) %>%
      filter(n() >= lo & n() <= hi) %>%
      ungroup() %>%
      filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

    n_ind <- n_distinct(df_iter$a0010)
    if (nrow(df_iter) < 10 || n_ind < 5) next

    m  <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                data = df_iter, cluster = ~a0010, warn = FALSE, notes = FALSE)
    c1 <- coef(m)["fit_d_E_tm3"]; c2 <- coef(m)["d_infl_tm1"]
    gamma <- as.numeric(c2 / (c1 + c2))
    V    <- vcov(m)
    grad <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
    names(grad) <- c("fit_d_E_tm3", "d_infl_tm1")
    se_gamma <- as.numeric(sqrt(t(grad) %*% V[names(grad), names(grad)] %*% grad))

    results <- rbind(results, data.frame(
      bin_label = loop_labels[i], gamma = gamma, se_gamma = se_gamma,
      n_obs = nrow(df_iter), n_ind = n_ind
    ))
  }

  results$bin_label <- factor(results$bin_label, levels = bin_labels)

  p <- results %>%
    ggplot(aes(x = bin_label, y = gamma)) +
    geom_errorbar(aes(ymin = gamma - 1.96 * se_gamma, ymax = gamma + 1.96 * se_gamma),
                  width = 0.2, color = "#006FB4", linewidth = 0.7) +
    geom_point(color = "#006FB4", size = 2.5) +
    scale_x_discrete(labels = setNames(bin_labels_raw, bin_labels)) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(x = "raw sample obs\n(useable obs)", y = "attention") +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.title = element_text(size = 14), axis.text = element_text(size = 12))

  ggsave(filename = file.path(output_path, "att_by_compl_obs_group.png"),
         plot = p, device = "png", width = 7, height = 4, dpi = 300)

  invisible(results)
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
    scale_y_continuous(limits = c(0, 15000)) +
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


plot_obs_per_topical_wave <- function(top_by_ind, df, split_var, var_labels, legend_title, split_name, output_path) {
  ind_grp <- df %>%
    distinct(a0010, !!sym(split_var))

  obs_per_wave <- top_by_ind %>%
    inner_join(ind_grp, by = "a0010") %>%
    filter(!is.na(!!sym(split_var))) %>%
    count(!!sym(split_var), a0030) %>%
    mutate(
      date        = ym("2020-01") + months(a0030 - 1),
      group_label = factor(var_labels[as.character(!!sym(split_var))], levels = unname(var_labels))
    )

  pal        <- c("#006FB4", "#F29527", "#467A39", "#DA2131", "#707070")
  grp_colors <- setNames(pal[seq_along(var_labels)], unname(var_labels))

  x_breaks <- sort(unique(obs_per_wave$date))

  p <- ggplot(obs_per_wave, aes(x = date, y = n, fill = group_label)) +
    geom_col(width = 60) +
    scale_x_date(breaks = x_breaks, date_labels = "%b %Y") +
    scale_fill_manual(values = grp_colors) +
    labs(x = NULL, y = "observations", fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
          axis.title = element_text(size = 14), axis.text.y = element_text(size = 12),
          legend.position = c(0.97, 0.97), legend.justification = c("right", "top"),
          legend.background = element_rect(fill = "white", colour = NA))

  ggsave(file.path(output_path, paste0("obs_per_topical_wave_", split_name, ".png")), plot = p,
         device = "png", width = 4.5, height = 4, dpi = 300)
}


plot_self_rep_att_dist <- function(top_by_ind, df, split_var, var_labels, split_name, output_path) {
  ind_grp <- df %>%
    distinct(a0010, !!sym(split_var))

  plot_df <- top_by_ind %>%
    inner_join(ind_grp, by = "a0010") %>%
    filter(!is.na(!!sym(split_var)), !is.na(self_assessed_att)) %>%
    count(!!sym(split_var), self_assessed_att) %>%
    group_by(!!sym(split_var)) %>%
    mutate(prop = n / sum(n)) %>%
    ungroup() %>%
    mutate(
      group_label = factor(var_labels[as.character(!!sym(split_var))],
                           levels = rev(unname(var_labels))),
      att_factor  = factor(self_assessed_att, levels = 1:5)
    )

  att_pal <- c("1" = "#006FB4", "2" = "#88B4D8", "3" = "#D4D4D4", "4" = "#E8A090", "5" = "#C0392B")

  bar_h  <- 0.35
  margin <- 1.4

  p <- ggplot(plot_df, aes(x = prop, y = group_label, fill = att_factor)) +
    geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), expand = c(0, 0)) +
    scale_fill_manual(values = att_pal, labels = c("1", "2", "3", "4", "5")) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text  = element_text(size = 12),
          axis.title = element_text(size = 14),
          legend.position = "bottom",
          legend.title    = element_text(size = 12),
          legend.text     = element_text(size = 11),
          panel.grid.major.y = element_blank())

  ggsave(file.path(output_path, paste0("self_rep_att_dist_", split_name, ".png")), plot = p,
         device = "png", width = 6, height = margin + length(var_labels) * bar_h, dpi = 300)
}


plot_self_rep_att_dist_wtd <- function(top_by_ind, df, df_ws, split_var, var_labels, split_name, output_path) {
  wb_ind <- df_ws %>%
    distinct(a0010, wb_wgt) %>%
    filter(!is.na(wb_wgt))

  ind_grp <- df %>%
    distinct(a0010, !!sym(split_var))

  plot_df <- top_by_ind %>%
    inner_join(ind_grp, by = "a0010") %>%
    inner_join(wb_ind, by = "a0010") %>%
    filter(!is.na(!!sym(split_var)), !is.na(self_assessed_att)) %>%
    group_by(!!sym(split_var), self_assessed_att) %>%
    summarise(wt = sum(wb_wgt), .groups = "drop") %>%
    group_by(!!sym(split_var)) %>%
    mutate(prop = wt / sum(wt)) %>%
    ungroup() %>%
    mutate(
      group_label = factor(var_labels[as.character(!!sym(split_var))],
                           levels = rev(unname(var_labels))),
      att_factor  = factor(self_assessed_att, levels = 1:5)
    )

  att_pal <- c("1" = "#006FB4", "2" = "#88B4D8", "3" = "#D4D4D4", "4" = "#E8A090", "5" = "#C0392B")

  bar_h  <- 0.35
  margin <- 1.4

  p <- ggplot(plot_df, aes(x = prop, y = group_label, fill = att_factor)) +
    geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), expand = c(0, 0)) +
    scale_fill_manual(values = att_pal, labels = c("1", "2", "3", "4", "5")) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text  = element_text(size = 12),
          axis.title = element_text(size = 14),
          legend.position = "bottom",
          legend.title    = element_text(size = 12),
          legend.text     = element_text(size = 11),
          panel.grid.major.y = element_blank())

  ggsave(file.path(output_path, paste0("self_rep_att_dist_wtd_", split_name, ".png")), plot = p,
         device = "png", width = 6, height = margin + length(var_labels) * bar_h, dpi = 300)
}


plot_attrition_by_split <- function(df_comb, split_var, var_labels, legend_title, split_name, output_path, ah_ids) {
  # Solid lines: all individuals (raw sample).
  # Dashed lines: individuals in the AH estimation sample.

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


# --------------- #


conduct_rev_att <- function(split, split_labels, data = NULL, struct_params = NULL) {
  # Separate per-group AH IV regressions. Because groups are mutually exclusive
  # and clustering is by individual, cross-group covariances in the sandwich
  # estimator are exactly zero — block-diagonal VCV gives identical results to
  # a single joint regression with group-interacted instruments, but is simpler
  # and avoids a 2N-endogenous-variable first stage.

  N <- length(split_labels)

  rn <- c(
    paste0("$\\gamma_\\text{",      split_labels, "}$"),
    paste0("se_$\\gamma_\\text{",   split_labels, "}$"),
    "p: all $\\gamma$ equal",
    paste0("$\\gamma^*_\\text{",    split_labels, "}$"),
    paste0("se_$\\gamma^*_\\text{", split_labels, "}$"),
    "p: all $\\gamma^*$ equal",
    paste0("$n_\\text{",            split_labels, "}$"),
    paste0("$\\text{individuals}_\\text{", split_labels, "}$")
  )
  results <- matrix(NA_real_, length(rn), 1L, dimnames = list(rn, "const"))


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Per-group IV regressions #####

  df_est <- data %>% filter(!is.na(wb_wgt))

  beta     <- numeric(0)
  V_list   <- list()
  m_by_lbl     <- if (!is.null(struct_params)) vector("list", N) else NULL
  var_m_by_lbl <- if (!is.null(struct_params)) vector("list", N) else NULL
  if (!is.null(m_by_lbl)) { names(m_by_lbl) <- split_labels; names(var_m_by_lbl) <- split_labels }

  for (i in seq_along(split_labels)) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    results[paste0("$n_\\text{",            lbl, "}$"), "const"] <- nrow(df_g)
    results[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"] <- n_distinct(df_g$a0010)

    m_g  <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                  data = df_g, weights = ~wb_wgt, cluster = ~a0010,
                  warn = FALSE, notes = FALSE)
    c1_g <- coef(m_g)["fit_d_E_tm3"]
    c2_g <- coef(m_g)["d_infl_tm1"]
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"),
                      c("fit_d_E_tm3", "d_infl_tm1")]

    nm_g          <- c(paste0("fit_d_E_tm3_", lbl), paste0("d_infl_tm1_", lbl))
    beta_g        <- c(c1_g, c2_g); names(beta_g) <- nm_g
    beta          <- c(beta, beta_g)
    dimnames(V_g) <- list(nm_g, nm_g)
    V_list[[lbl]] <- V_g

    # Precompute m_g = Cov(E_tm6, d_E_tm3) for bias correction
    if (!is.null(struct_params)) {
      wt      <- df_g$wb_wgt
      W_g     <- sum(wt, na.rm = TRUE)
      mE      <- weighted.mean(df_g$E_tm6,   w = wt, na.rm = TRUE)
      mdE     <- weighted.mean(df_g$d_E_tm3, w = wt, na.rm = TRUE)
      m_g_val <- sum(wt * (df_g$E_tm6 - mE) * (df_g$d_E_tm3 - mdE), na.rm = TRUE) / W_g

      ind_S   <- df_g %>%
        mutate(h = (E_tm6 - mE) * (d_E_tm3 - mdE)) %>%
        group_by(a0010) %>%
        summarise(wb_wgt = first(wb_wgt), T_i = n(), S_i = sum(h, na.rm = TRUE),
                  .groups = "drop")
      n_ind   <- nrow(ind_S)
      var_m_g_val <- (n_ind / (n_ind - 1)) *
        sum(ind_S$wb_wgt^2 * (ind_S$S_i - m_g_val * ind_S$T_i)^2, na.rm = TRUE) / W_g^2

      m_by_lbl[[lbl]]     <- m_g_val
      var_m_by_lbl[[lbl]] <- var_m_g_val
    }
  }

  # Block-diagonal VCV (zero cross-group entries by mutual exclusivity + ind. clustering)
  V <- matrix(0, 2*N, 2*N, dimnames = list(names(beta), names(beta)))
  for (i in seq_along(split_labels)) {
    pos <- (2*i - 1):(2*i); V[pos, pos] <- V_list[[split_labels[i]]]
  }


  ##### Attention estimates #####

  attn    <- numeric(N)
  se_attn <- numeric(N)

  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    c1  <- beta[paste0("fit_d_E_tm3_", lbl)]
    c2  <- beta[paste0("d_infl_tm1_",  lbl)]
    attn[i] <- as.numeric(c2 / (c1 + c2))

    grad <- rep(0, 2*N); names(grad) <- names(beta)
    grad[paste0("fit_d_E_tm3_", lbl)] <- -c2 / (c1 + c2)^2
    grad[paste0("d_infl_tm1_",  lbl)] <-  c1 / (c1 + c2)^2
    se_attn[i] <- as.numeric(sqrt(t(grad) %*% V %*% grad))
  }

  results[paste0("$\\gamma_\\text{",    split_labels, "}$"), "const"] <- attn
  results[paste0("se_$\\gamma_\\text{", split_labels, "}$"), "const"] <- se_attn

  H_fun <- function(b) {
    g <- sapply(seq_along(split_labels), function(i) {
      c2 <- b[paste0("d_infl_tm1_",  split_labels[i])]
      c1 <- b[paste0("fit_d_E_tm3_", split_labels[i])]
      as.numeric(c2 / (c1 + c2))
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_val <- wald_test(H_fun, beta, V)
  results["p: all $\\gamma$ equal", "const"] <- p_val


  ##### Bias correction #####
  # Corrects c1_IV upward for instrument contamination: E_tm6 contains ξ_{t-6}
  # which enters d_E_tm3 with sign -1, shrinking the first-stage denominator
  # by σ_ξ² and biasing c1 upward → γ downward.
  #
  # Correction: c1_corr = c1_IV · m / (m + σ_ξ²)
  # SE propagates uncertainty from (c1,c2) via 2SLS VCV, from m via HC1
  # cluster-robust sample-covariance variance, and from σ_ξ² via struct_params.

  if (!is.null(struct_params)) {

    gamma_true <- numeric(N)
    se_true    <- numeric(N)

    for (i in seq_along(split_labels)) {
      lbl     <- split_labels[i]
      c1      <- beta[paste0("fit_d_E_tm3_", lbl)]
      c2      <- beta[paste0("d_infl_tm1_",  lbl)]
      m_g     <- m_by_lbl[[lbl]]
      var_m_g <- var_m_by_lbl[[lbl]]
      sigma_g <- struct_params[[lbl]]$sigma_xi_sq
      var_s_g <- struct_params[[lbl]]$var_sigma

      if (is.na(m_g) || is.na(sigma_g) || m_g == 0 || (m_g + sigma_g) == 0 || m_g * (m_g + sigma_g) < 0) {
        gamma_true[i] <- NA_real_; se_true[i] <- NA_real_; next
      }

      r_g   <- m_g / (m_g + sigma_g)
      c1_c  <- r_g * c1
      denom <- c1_c + c2

      gamma_true[i] <- as.numeric(c2 / denom)

      g_c1    <- -r_g * c2 / denom^2
      g_c2    <-  c1_c    / denom^2
      g_r     <- -c1 * c2 / denom^2
      g_m     <-  g_r * sigma_g / (m_g + sigma_g)^2
      g_sigma <- -g_r * m_g     / (m_g + sigma_g)^2

      grad_iv <- rep(0, 2*N); names(grad_iv) <- names(beta)
      grad_iv[paste0("fit_d_E_tm3_", lbl)] <- g_c1
      grad_iv[paste0("d_infl_tm1_",  lbl)] <- g_c2
      var_iv  <- as.numeric(t(grad_iv) %*% V %*% grad_iv)

      se_true[i] <- as.numeric(sqrt(var_iv + g_m^2 * var_m_g + g_sigma^2 * var_s_g))
    }

    results[paste0("$\\gamma^*_\\text{",    split_labels, "}$"), "const"] <- gamma_true
    results[paste0("se_$\\gamma^*_\\text{", split_labels, "}$"), "const"] <- se_true

    H_fun_true <- function(b) {
      g_t <- sapply(seq_along(split_labels), function(i) {
        lbl   <- split_labels[i]
        c1    <- b[paste0("fit_d_E_tm3_", lbl)]
        c2    <- b[paste0("d_infl_tm1_",  lbl)]
        m_g   <- m_by_lbl[[lbl]]
        sig_g <- struct_params[[lbl]]$sigma_xi_sq
        if (is.na(m_g) || is.na(sig_g) || m_g == 0 || (m_g + sig_g) == 0 || m_g * (m_g + sig_g) < 0) return(NA_real_)
        r <- m_g / (m_g + sig_g)
        as.numeric(c2 / (r * c1 + c2))
      })
      if (any(is.na(g_t))) return(rep(NA_real_, N - 1L))
      sapply(2:N, function(i) g_t[i] - g_t[1])
    }
    p_val_true <- tryCatch(wald_test(H_fun_true, beta, V), error = function(e) NA_real_)
    results["p: all $\\gamma^*$ equal", "const"] <- p_val_true
  }

  return(results)
}


conduct_rev_att_tenure <- function(split, split_labels, data = NULL, struct_params = NULL) {
  # Identical to conduct_rev_att() except the FD regression includes the control
  # variable d_log_tenure = log(τ_t) − log(τ_{t-1}), the first difference of
  # log raw survey tenure.  This imposes f(τ) = α·log(τ) as the functional form
  # for the level tenure effect (motivated by Gautier et al. 2025), under which
  # Δ₃f = α·[log(τ_t) − log(τ_{t-3})].  Using raw tenure τ_{t-1} as the lagged
  # value (one raw obs back rather than three months back) captures the step-size
  # of each AH observation's advancement in the panel.  No intercept is added:
  # under the log specification no constant term survives first-differencing.
  # γ = c2/(c1+c2) is computed from the same two coefficients as the baseline;
  # the bias correction logic is unchanged.

  N <- length(split_labels)

  rn <- c(
    paste0("$\\gamma_\\text{",      split_labels, "}$"),
    paste0("se_$\\gamma_\\text{",   split_labels, "}$"),
    "p: all $\\gamma$ equal",
    paste0("$\\gamma^*_\\text{",    split_labels, "}$"),
    paste0("se_$\\gamma^*_\\text{", split_labels, "}$"),
    "p: all $\\gamma^*$ equal",
    paste0("$n_\\text{",            split_labels, "}$"),
    paste0("$\\text{individuals}_\\text{", split_labels, "}$")
  )
  results <- matrix(NA_real_, length(rn), 1L, dimnames = list(rn, "const"))


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Per-group IV regressions #####

  df_est <- data %>%
    filter(!is.na(wb_wgt)) %>%
    mutate(d_log_tenure = log(tenure) - log(tenure - 1L))

  beta     <- numeric(0)
  V_list   <- list()
  m_by_lbl     <- if (!is.null(struct_params)) vector("list", N) else NULL
  var_m_by_lbl <- if (!is.null(struct_params)) vector("list", N) else NULL
  if (!is.null(m_by_lbl)) { names(m_by_lbl) <- split_labels; names(var_m_by_lbl) <- split_labels }

  for (i in seq_along(split_labels)) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    results[paste0("$n_\\text{",            lbl, "}$"), "const"] <- nrow(df_g)
    results[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"] <- n_distinct(df_g$a0010)

    m_g  <- feols(d_E_t ~ 0 + d_infl_tm1 + d_log_tenure | d_E_tm3 ~ 0 + E_tm6,
                  data = df_g, weights = ~wb_wgt, cluster = ~a0010,
                  warn = FALSE, notes = FALSE)
    c1_g <- coef(m_g)["fit_d_E_tm3"]
    c2_g <- coef(m_g)["d_infl_tm1"]
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"),
                      c("fit_d_E_tm3", "d_infl_tm1")]

    nm_g          <- c(paste0("fit_d_E_tm3_", lbl), paste0("d_infl_tm1_", lbl))
    beta_g        <- c(c1_g, c2_g); names(beta_g) <- nm_g
    beta          <- c(beta, beta_g)
    dimnames(V_g) <- list(nm_g, nm_g)
    V_list[[lbl]] <- V_g

    if (!is.null(struct_params)) {
      wt      <- df_g$wb_wgt
      W_g     <- sum(wt, na.rm = TRUE)
      mE      <- weighted.mean(df_g$E_tm6,   w = wt, na.rm = TRUE)
      mdE     <- weighted.mean(df_g$d_E_tm3, w = wt, na.rm = TRUE)
      m_g_val <- sum(wt * (df_g$E_tm6 - mE) * (df_g$d_E_tm3 - mdE), na.rm = TRUE) / W_g

      ind_S   <- df_g %>%
        mutate(h = (E_tm6 - mE) * (d_E_tm3 - mdE)) %>%
        group_by(a0010) %>%
        summarise(wb_wgt = first(wb_wgt), T_i = n(), S_i = sum(h, na.rm = TRUE),
                  .groups = "drop")
      n_ind   <- nrow(ind_S)
      var_m_g_val <- (n_ind / (n_ind - 1)) *
        sum(ind_S$wb_wgt^2 * (ind_S$S_i - m_g_val * ind_S$T_i)^2, na.rm = TRUE) / W_g^2

      m_by_lbl[[lbl]]     <- m_g_val
      var_m_by_lbl[[lbl]] <- var_m_g_val
    }
  }

  V <- matrix(0, 2*N, 2*N, dimnames = list(names(beta), names(beta)))
  for (i in seq_along(split_labels)) {
    pos <- (2*i - 1):(2*i); V[pos, pos] <- V_list[[split_labels[i]]]
  }


  ##### Attention estimates #####

  attn    <- numeric(N)
  se_attn <- numeric(N)

  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    c1  <- beta[paste0("fit_d_E_tm3_", lbl)]
    c2  <- beta[paste0("d_infl_tm1_",  lbl)]
    attn[i] <- as.numeric(c2 / (c1 + c2))

    grad <- rep(0, 2*N); names(grad) <- names(beta)
    grad[paste0("fit_d_E_tm3_", lbl)] <- -c2 / (c1 + c2)^2
    grad[paste0("d_infl_tm1_",  lbl)] <-  c1 / (c1 + c2)^2
    se_attn[i] <- as.numeric(sqrt(t(grad) %*% V %*% grad))
  }

  results[paste0("$\\gamma_\\text{",    split_labels, "}$"), "const"] <- attn
  results[paste0("se_$\\gamma_\\text{", split_labels, "}$"), "const"] <- se_attn

  H_fun <- function(b) {
    g <- sapply(seq_along(split_labels), function(i) {
      c2 <- b[paste0("d_infl_tm1_",  split_labels[i])]
      c1 <- b[paste0("fit_d_E_tm3_", split_labels[i])]
      as.numeric(c2 / (c1 + c2))
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_val <- wald_test(H_fun, beta, V)
  results["p: all $\\gamma$ equal", "const"] <- p_val


  ##### Bias correction #####

  if (!is.null(struct_params)) {

    gamma_true <- numeric(N)
    se_true    <- numeric(N)

    for (i in seq_along(split_labels)) {
      lbl     <- split_labels[i]
      c1      <- beta[paste0("fit_d_E_tm3_", lbl)]
      c2      <- beta[paste0("d_infl_tm1_",  lbl)]
      m_g     <- m_by_lbl[[lbl]]
      var_m_g <- var_m_by_lbl[[lbl]]
      sigma_g <- struct_params[[lbl]]$sigma_xi_sq
      var_s_g <- struct_params[[lbl]]$var_sigma

      if (is.na(m_g) || is.na(sigma_g) || m_g == 0 || (m_g + sigma_g) == 0 || m_g * (m_g + sigma_g) < 0) {
        gamma_true[i] <- NA_real_; se_true[i] <- NA_real_; next
      }

      r_g   <- m_g / (m_g + sigma_g)
      c1_c  <- r_g * c1
      denom <- c1_c + c2

      gamma_true[i] <- as.numeric(c2 / denom)

      g_c1    <- -r_g * c2 / denom^2
      g_c2    <-  c1_c    / denom^2
      g_r     <- -c1 * c2 / denom^2
      g_m     <-  g_r * sigma_g / (m_g + sigma_g)^2
      g_sigma <- -g_r * m_g     / (m_g + sigma_g)^2

      grad_iv <- rep(0, 2*N); names(grad_iv) <- names(beta)
      grad_iv[paste0("fit_d_E_tm3_", lbl)] <- g_c1
      grad_iv[paste0("d_infl_tm1_",  lbl)] <- g_c2
      var_iv  <- as.numeric(t(grad_iv) %*% V %*% grad_iv)

      se_true[i] <- as.numeric(sqrt(var_iv + g_m^2 * var_m_g + g_sigma^2 * var_s_g))
    }

    results[paste0("$\\gamma^*_\\text{",    split_labels, "}$"), "const"] <- gamma_true
    results[paste0("se_$\\gamma^*_\\text{", split_labels, "}$"), "const"] <- se_true

    H_fun_true <- function(b) {
      g_t <- sapply(seq_along(split_labels), function(i) {
        lbl   <- split_labels[i]
        c1    <- b[paste0("fit_d_E_tm3_", lbl)]
        c2    <- b[paste0("d_infl_tm1_",  lbl)]
        m_g   <- m_by_lbl[[lbl]]
        sig_g <- struct_params[[lbl]]$sigma_xi_sq
        if (is.na(m_g) || is.na(sig_g) || m_g == 0 || (m_g + sig_g) == 0 || m_g * (m_g + sig_g) < 0) return(NA_real_)
        r <- m_g / (m_g + sig_g)
        as.numeric(c2 / (r * c1 + c2))
      })
      if (any(is.na(g_t))) return(rep(NA_real_, N - 1L))
      sapply(2:N, function(i) g_t[i] - g_t[1])
    }
    p_val_true <- tryCatch(wald_test(H_fun_true, beta, V), error = function(e) NA_real_)
    results["p: all $\\gamma^*$ equal", "const"] <- p_val_true
  }

  return(results)
}


conduct_rev_att_fe_comp <- function(split, split_labels, data = NULL, struct_params = NULL) {
  # Three-column comparison:
  #   CS  — levels OLS with common intercept (no FE); JOINT regression required
  #          because the common intercept is shared across groups — separating by
  #          group would change the demeaning and alter slope estimates.
  #   GFE — FD OLS without IV (Nickell-biased); SEPARATE per group — equivalent
  #          to joint (no intercept, mutually exclusive groups).
  #   IFE — AH IV; SEPARATE per group — same equivalence argument.

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }

  df_est <- data %>%
    filter(!is.na(wb_wgt)) %>%
    mutate(FE_tm1 = infl_tm1 - E_tm3)


  ##### Observation counts (use AH IV sample as reference) #####

  n_obs <- setNames(
    sapply(split_labels, function(lbl) sum(df_est[[paste0(split, "_var")]] == which(split_labels == lbl))),
    split_labels
  )
  n_ind <- setNames(
    sapply(split_labels, function(lbl)
      n_distinct(df_est$a0010[df_est[[paste0(split, "_var")]] == which(split_labels == lbl)])),
    split_labels
  )


  ##### CS: levels OLS with common intercept (joint — common intercept is shared) #####
  # Use make.names() for interaction column names so that labels with special
  # characters ("18-34", "50+") produce valid R identifiers — backtick-quoting
  # in formula strings is unreliable for such names in as.formula().

  safe_lbls <- make.names(split_labels)

  for (i in splits) {
    slbl <- safe_lbls[i]
    df_est <- df_est %>% mutate(
      !!paste0("E_tm3_",  slbl) := E_tm3  * (!!sym(paste0(split, "_var")) == i),
      !!paste0("FE_tm1_", slbl) := FE_tm1 * (!!sym(paste0(split, "_var")) == i)
    )
  }

  cs_terms <- unlist(lapply(safe_lbls, function(slbl)
    c(paste0("E_tm3_",  slbl), paste0("FE_tm1_", slbl))))
  m_cs    <- lm(as.formula(paste("E_t ~", paste(cs_terms, collapse = " + "))),
                data = df_est, weights = wb_wgt)
  beta_cs <- coef(m_cs); V_cs <- vcovCL(m_cs, cluster = ~a0010)
  beta_cs <- beta_cs[rownames(V_cs)]  # drop aliased NAs so dimensions match V_cs

  gamma_cs <- setNames(numeric(N), split_labels)
  se_cs    <- setNames(numeric(N), split_labels)
  for (i in splits) {
    slbl <- safe_lbls[i]
    b1   <- beta_cs[paste0("E_tm3_",  slbl)]
    b2   <- beta_cs[paste0("FE_tm1_", slbl)]
    if (is.na(b1) || is.na(b2)) { gamma_cs[i] <- NA; se_cs[i] <- NA; next }
    gamma_cs[i] <- as.numeric(b2 / b1)
    grad <- rep(0, length(beta_cs)); names(grad) <- names(beta_cs)
    grad[paste0("E_tm3_",  slbl)] <- -b2 / b1^2
    grad[paste0("FE_tm1_", slbl)] <-   1 / b1
    se_cs[i] <- as.numeric(sqrt(t(grad) %*% V_cs %*% grad))
  }
  H_fun_cs <- function(b) {
    g <- sapply(splits, function(i)
      b[paste0("FE_tm1_", safe_lbls[i])] / b[paste0("E_tm3_", safe_lbls[i])])
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_cs <- wald_test(H_fun_cs, beta_cs, V_cs)


  ##### GFE: levels OLS with group-specific intercept — separate per group #####
  # Mirrors the within-pipeline GFE column: group FE in levels (not FD).
  # Separate per group is equivalent to joint with group dummies since groups
  # are mutually exclusive; the intercept here IS the group-specific fixed effect.

  beta_gfe <- numeric(0); V_gfe_list <- list()

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    m_g  <- lm(E_t ~ E_tm3 + FE_tm1, data = df_g, weights = wb_wgt)
    b_g  <- coef(m_g)
    V_g  <- vcovCL(m_g, cluster = ~a0010)[c("E_tm3", "FE_tm1"), c("E_tm3", "FE_tm1")]
    nm_g <- c(paste0("E_tm3_",  lbl), paste0("FE_tm1_", lbl))
    b_g_nm <- c(b_g["E_tm3"], b_g["FE_tm1"]); names(b_g_nm) <- nm_g
    beta_gfe <- c(beta_gfe, b_g_nm)
    dimnames(V_g) <- list(nm_g, nm_g); V_gfe_list[[lbl]] <- V_g
  }
  V_gfe <- matrix(0, 2*N, 2*N, dimnames = list(names(beta_gfe), names(beta_gfe)))
  for (i in splits) { pos <- (2*i-1):(2*i); V_gfe[pos, pos] <- V_gfe_list[[split_labels[i]]] }

  gamma_gfe <- setNames(numeric(N), split_labels)
  se_gfe    <- setNames(numeric(N), split_labels)
  for (i in splits) {
    lbl <- split_labels[i]
    b1  <- beta_gfe[paste0("E_tm3_",  lbl)]
    b2  <- beta_gfe[paste0("FE_tm1_", lbl)]
    gamma_gfe[i] <- as.numeric(b2 / b1)
    grad <- rep(0, 2*N); names(grad) <- names(beta_gfe)
    grad[paste0("E_tm3_",  lbl)] <- -b2 / b1^2
    grad[paste0("FE_tm1_", lbl)] <-   1 / b1
    se_gfe[i] <- as.numeric(sqrt(t(grad) %*% V_gfe %*% grad))
  }
  H_fun_gfe <- function(b) {
    g <- sapply(splits, function(i)
      b[paste0("FE_tm1_", split_labels[i])] / b[paste0("E_tm3_", split_labels[i])])
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_gfe <- wald_test(H_fun_gfe, beta_gfe, V_gfe)


  ##### IFE: AH IV — separate per group #####

  beta_ife <- numeric(0); V_ife_list <- list()
  m_by_lbl_ife     <- if (!is.null(struct_params)) vector("list", N) else NULL
  var_m_by_lbl_ife <- if (!is.null(struct_params)) vector("list", N) else NULL
  if (!is.null(m_by_lbl_ife)) {
    names(m_by_lbl_ife) <- split_labels
    names(var_m_by_lbl_ife) <- split_labels
  }

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    m_g  <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                  data = df_g, weights = ~wb_wgt, cluster = ~a0010,
                  warn = FALSE, notes = FALSE)
    c1_g <- coef(m_g)["fit_d_E_tm3"]; c2_g <- coef(m_g)["d_infl_tm1"]
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]
    nm_g <- c(paste0("fit_d_E_tm3_", lbl), paste0("d_infl_tm1_", lbl))
    b_g  <- c(c1_g, c2_g); names(b_g) <- nm_g
    beta_ife <- c(beta_ife, b_g)
    dimnames(V_g) <- list(nm_g, nm_g); V_ife_list[[lbl]] <- V_g

    if (!is.null(struct_params)) {
      wt      <- df_g$wb_wgt
      W_g     <- sum(wt, na.rm = TRUE)
      mE      <- weighted.mean(df_g$E_tm6,   w = wt, na.rm = TRUE)
      mdE     <- weighted.mean(df_g$d_E_tm3, w = wt, na.rm = TRUE)
      m_g_val <- sum(wt * (df_g$E_tm6 - mE) * (df_g$d_E_tm3 - mdE), na.rm = TRUE) / W_g
      ind_S   <- df_g %>%
        mutate(h = (E_tm6 - mE) * (d_E_tm3 - mdE)) %>%
        group_by(a0010) %>%
        summarise(wb_wgt = first(wb_wgt), T_i = n(), S_i = sum(h, na.rm = TRUE), .groups = "drop")
      n_ind_g     <- nrow(ind_S)
      var_m_g_val <- (n_ind_g / (n_ind_g - 1)) *
        sum(ind_S$wb_wgt^2 * (ind_S$S_i - m_g_val * ind_S$T_i)^2, na.rm = TRUE) / W_g^2
      m_by_lbl_ife[[lbl]]     <- m_g_val
      var_m_by_lbl_ife[[lbl]] <- var_m_g_val
    }
  }
  V_ife <- matrix(0, 2*N, 2*N, dimnames = list(names(beta_ife), names(beta_ife)))
  for (i in splits) { pos <- (2*i-1):(2*i); V_ife[pos, pos] <- V_ife_list[[split_labels[i]]] }

  gamma_ife <- setNames(numeric(N), split_labels)
  se_ife    <- setNames(numeric(N), split_labels)
  for (i in splits) {
    lbl <- split_labels[i]
    c1  <- beta_ife[paste0("fit_d_E_tm3_", lbl)]
    c2  <- beta_ife[paste0("d_infl_tm1_",  lbl)]
    gamma_ife[i] <- as.numeric(c2 / (c1 + c2))
    grad <- rep(0, 2*N); names(grad) <- names(beta_ife)
    grad[paste0("fit_d_E_tm3_", lbl)] <- -c2 / (c1 + c2)^2
    grad[paste0("d_infl_tm1_",  lbl)] <-  c1 / (c1 + c2)^2
    se_ife[i] <- as.numeric(sqrt(t(grad) %*% V_ife %*% grad))
  }
  H_fun_ife <- function(b) {
    g <- sapply(splits, function(i) {
      c2 <- b[paste0("d_infl_tm1_",  split_labels[i])]
      c1 <- b[paste0("fit_d_E_tm3_", split_labels[i])]
      as.numeric(c2 / (c1 + c2))
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_ife <- wald_test(H_fun_ife, beta_ife, V_ife)

  if (!is.null(struct_params)) {
    gamma_ife_corr <- setNames(numeric(N), split_labels)
    se_ife_corr    <- setNames(numeric(N), split_labels)
    for (i in splits) {
      lbl     <- split_labels[i]
      c1      <- beta_ife[paste0("fit_d_E_tm3_", lbl)]
      c2      <- beta_ife[paste0("d_infl_tm1_",  lbl)]
      m_g     <- m_by_lbl_ife[[lbl]]
      var_m_g <- var_m_by_lbl_ife[[lbl]]
      sigma_g <- struct_params[[lbl]]$sigma_xi_sq
      var_s_g <- struct_params[[lbl]]$var_sigma
      if (is.na(m_g) || is.na(sigma_g) || m_g == 0 || (m_g + sigma_g) == 0 || m_g * (m_g + sigma_g) < 0) {
        gamma_ife_corr[i] <- NA_real_; se_ife_corr[i] <- NA_real_; next
      }
      r_g   <- m_g / (m_g + sigma_g)
      c1_c  <- r_g * c1
      denom <- c1_c + c2
      gamma_ife_corr[i] <- as.numeric(c2 / denom)
      g_c1    <- -r_g * c2 / denom^2
      g_c2    <-  c1_c    / denom^2
      g_r     <- -c1 * c2 / denom^2
      g_m     <-  g_r * sigma_g / (m_g + sigma_g)^2
      g_sigma <- -g_r * m_g     / (m_g + sigma_g)^2
      grad_iv <- rep(0, 2*N); names(grad_iv) <- names(beta_ife)
      grad_iv[paste0("fit_d_E_tm3_", lbl)] <- g_c1
      grad_iv[paste0("d_infl_tm1_",  lbl)] <- g_c2
      var_iv  <- as.numeric(t(grad_iv) %*% V_ife %*% grad_iv)
      se_ife_corr[i] <- as.numeric(sqrt(var_iv + g_m^2 * var_m_g + g_sigma^2 * var_s_g))
    }
    H_fun_ife_true <- function(b) {
      g_t <- sapply(splits, function(i) {
        lbl   <- split_labels[i]
        c1    <- b[paste0("fit_d_E_tm3_", lbl)]
        c2    <- b[paste0("d_infl_tm1_",  lbl)]
        m_g   <- m_by_lbl_ife[[lbl]]
        sig_g <- struct_params[[lbl]]$sigma_xi_sq
        if (is.na(m_g) || is.na(sig_g) || m_g == 0 || (m_g + sig_g) == 0 || m_g * (m_g + sig_g) < 0) return(NA_real_)
        r <- m_g / (m_g + sig_g)
        as.numeric(c2 / (r * c1 + c2))
      })
      if (any(is.na(g_t))) return(rep(NA_real_, N - 1L))
      sapply(2:N, function(i) g_t[i] - g_t[1])
    }
    p_ife_corr <- tryCatch(wald_test(H_fun_ife_true, beta_ife, V_ife), error = function(e) NA_real_)
    gamma_ife <- gamma_ife_corr
    se_ife    <- se_ife_corr
    p_ife     <- p_ife_corr
  }


  list(
    gamma_cs  = gamma_cs,  se_cs  = se_cs,  p_cs  = p_cs,
    gamma_gfe = gamma_gfe, se_gfe = se_gfe, p_gfe = p_gfe,
    gamma_ife = gamma_ife, se_ife = se_ife, p_ife = p_ife,
    n = n_obs, individuals = n_ind
  )
}


conduct_rev_att_fe_comp_cfe <- function(split, split_labels, data = NULL, struct_params = NULL) {
  # Country FE version. CS adds country dummies; GFE and IFE are unchanged
  # (FD already absorbs country effects — country is constant within individual,
  # so its first difference is identically zero and country dummies drop out).

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }

  df_est <- data %>%
    filter(!is.na(wb_wgt)) %>%
    mutate(FE_tm1 = infl_tm1 - E_tm3)

  n_obs <- setNames(
    sapply(split_labels, function(lbl) sum(df_est[[paste0(split, "_var")]] == which(split_labels == lbl))),
    split_labels
  )
  n_ind <- setNames(
    sapply(split_labels, function(lbl)
      n_distinct(df_est$a0010[df_est[[paste0(split, "_var")]] == which(split_labels == lbl)])),
    split_labels
  )


  ##### CS: levels OLS + country FE (joint) #####

  safe_lbls <- make.names(split_labels)

  for (i in splits) {
    slbl <- safe_lbls[i]
    df_est <- df_est %>% mutate(
      !!paste0("E_tm3_",  slbl) := E_tm3  * (!!sym(paste0(split, "_var")) == i),
      !!paste0("FE_tm1_", slbl) := FE_tm1 * (!!sym(paste0(split, "_var")) == i)
    )
  }

  cs_terms <- unlist(lapply(safe_lbls, function(slbl)
    c(paste0("E_tm3_",  slbl), paste0("FE_tm1_", slbl))))
  m_cs    <- lm(as.formula(paste("E_t ~ 0 + factor(a0020) +",
                                  paste(cs_terms, collapse = " + "))),
                data = df_est, weights = wb_wgt)
  beta_cs <- coef(m_cs); V_cs <- vcovCL(m_cs, cluster = ~a0010)
  beta_cs <- beta_cs[rownames(V_cs)]  # drop aliased NAs so dimensions match V_cs

  gamma_cs <- setNames(numeric(N), split_labels)
  se_cs    <- setNames(numeric(N), split_labels)
  for (i in splits) {
    slbl <- safe_lbls[i]
    b1   <- beta_cs[paste0("E_tm3_",  slbl)]
    b2   <- beta_cs[paste0("FE_tm1_", slbl)]
    if (is.na(b1) || is.na(b2)) { gamma_cs[i] <- NA; se_cs[i] <- NA; next }
    gamma_cs[i] <- as.numeric(b2 / b1)
    grad <- rep(0, length(beta_cs)); names(grad) <- names(beta_cs)
    grad[paste0("E_tm3_",  slbl)] <- -b2 / b1^2
    grad[paste0("FE_tm1_", slbl)] <-   1 / b1
    se_cs[i] <- as.numeric(sqrt(t(grad) %*% V_cs %*% grad))
  }
  H_fun_cs <- function(b) {
    g <- sapply(splits, function(i)
      b[paste0("FE_tm1_", safe_lbls[i])] / b[paste0("E_tm3_", safe_lbls[i])])
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_cs <- wald_test(H_fun_cs, beta_cs, V_cs)


  ##### GFE: levels OLS with group-specific intercept + country FE — separate per group #####

  beta_gfe <- numeric(0); V_gfe_list <- list()

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    m_g  <- lm(E_t ~ factor(a0020) + E_tm3 + FE_tm1, data = df_g, weights = wb_wgt)
    b_g  <- coef(m_g)
    V_g  <- vcovCL(m_g, cluster = ~a0010)[c("E_tm3", "FE_tm1"), c("E_tm3", "FE_tm1")]
    nm_g <- c(paste0("E_tm3_",  lbl), paste0("FE_tm1_", lbl))
    b_g_nm <- c(b_g["E_tm3"], b_g["FE_tm1"]); names(b_g_nm) <- nm_g
    beta_gfe <- c(beta_gfe, b_g_nm)
    dimnames(V_g) <- list(nm_g, nm_g); V_gfe_list[[lbl]] <- V_g
  }
  V_gfe <- matrix(0, 2*N, 2*N, dimnames = list(names(beta_gfe), names(beta_gfe)))
  for (i in splits) { pos <- (2*i-1):(2*i); V_gfe[pos, pos] <- V_gfe_list[[split_labels[i]]] }

  gamma_gfe <- setNames(numeric(N), split_labels)
  se_gfe    <- setNames(numeric(N), split_labels)
  for (i in splits) {
    lbl <- split_labels[i]
    b1  <- beta_gfe[paste0("E_tm3_",  lbl)]
    b2  <- beta_gfe[paste0("FE_tm1_", lbl)]
    gamma_gfe[i] <- as.numeric(b2 / b1)
    grad <- rep(0, 2*N); names(grad) <- names(beta_gfe)
    grad[paste0("E_tm3_",  lbl)] <- -b2 / b1^2
    grad[paste0("FE_tm1_", lbl)] <-   1 / b1
    se_gfe[i] <- as.numeric(sqrt(t(grad) %*% V_gfe %*% grad))
  }
  H_fun_gfe <- function(b) {
    g <- sapply(splits, function(i)
      b[paste0("FE_tm1_", split_labels[i])] / b[paste0("E_tm3_", split_labels[i])])
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_gfe <- wald_test(H_fun_gfe, beta_gfe, V_gfe)


  ##### IFE: AH IV — unchanged (country FE absorbed by FD) #####

  non_cfe_ife <- conduct_rev_att_fe_comp(split, split_labels, data, struct_params = struct_params)

  list(
    gamma_cs  = gamma_cs,                 se_cs  = se_cs,                 p_cs  = p_cs,
    gamma_gfe = gamma_gfe,                se_gfe = se_gfe,                p_gfe = p_gfe,
    gamma_ife = non_cfe_ife$gamma_ife,    se_ife = non_cfe_ife$se_ife,   p_ife = non_cfe_ife$p_ife,
    n = n_obs, individuals = n_ind
  )
}


conduct_self_rep_att <- function(split, split_labels, data = NULL, top_by_ind = NULL) {

  N         <- length(split_labels)
  ref_label <- split_labels[1]
  non_ref   <- split_labels[-1]

  ind_data <- data %>%
    filter(!is.na(wb_wgt)) %>%
    distinct(a0010, wb_wgt, !!sym(paste0(split, "_var")))

  df_ord <- ind_data %>%
    inner_join(top_by_ind, by = "a0010")

  df_ord$att_factor <- factor(df_ord$self_assessed_att, levels = 1:5, ordered = TRUE)
  df_ord$grp <- factor(df_ord[[paste0(split, "_var")]], levels = seq_len(N),
                       labels = split_labels)
  df_ord$grp <- relevel(df_ord$grp, ref = ref_label)
  df_ord$wb_wgt_norm <- df_ord$wb_wgt / mean(df_ord$wb_wgt)

  m <- MASS::polr(att_factor ~ grp, data = df_ord, weights = wb_wgt_norm,
                  Hess = TRUE, method = "logistic")
  V <- sandwich::vcovCL(m, cluster = ~ a0010)

  beta_names <- paste0("grp", non_ref)
  betas <- coef(m)[beta_names]; ses <- sqrt(diag(V)[beta_names])
  names(betas) <- non_ref; names(ses) <- non_ref

  ames_list <- lapply(non_ref, function(lbl) {
    df_ref <- df_ord; df_ref$grp <- factor(ref_label, levels = split_labels)
    df_grp <- df_ord; df_grp$grp <- factor(lbl,       levels = split_labels)
    p_ref  <- predict(m, newdata = df_ref, type = "probs")
    p_grp  <- predict(m, newdata = df_grp, type = "probs")
    apply(p_grp - p_ref, 2, weighted.mean, w = df_ord$wb_wgt_norm)
  })
  names(ames_list) <- non_ref

  n_per_group <- sapply(split_labels, function(lbl) sum(df_ord$grp == lbl, na.rm = TRUE))

  list(ref_label = ref_label, non_ref = non_ref,
       betas = betas, ses = ses, ames = ames_list, n = n_per_group)
}


conduct_rev_att_5y <- function(split, split_labels, data) {
  # 5y-intercept robustness: adds Δ₃exp5y as additional exogenous regressor.
  # Separate per-group IV — equivalent to joint by mutual exclusivity argument.

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Compute Δ₃exp5y and filter #####

  df_est <- data %>%
    filter(!is.na(wb_wgt)) %>%
    mutate(d_exp5y = bring_to_qoq(exp_infl_5y_pf) - bring_to_qoq(exp_infl_5y_pf_tm3)) %>%
    filter(!is.na(d_exp5y))


  ##### Per-group IV with d_exp5y anchor #####

  n_obs    <- setNames(numeric(N), split_labels)
  n_ind    <- setNames(numeric(N), split_labels)
  beta     <- numeric(0)
  V_list   <- list()

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    n_obs[lbl] <- nrow(df_g)
    n_ind[lbl] <- n_distinct(df_g$a0010)

    m_g  <- feols(d_E_t ~ 0 + d_infl_tm1 + d_exp5y | d_E_tm3 ~ 0 + E_tm6,
                  data = df_g, weights = ~wb_wgt, cluster = ~a0010,
                  warn = FALSE, notes = FALSE)
    c1_g <- coef(m_g)["fit_d_E_tm3"]
    c2_g <- coef(m_g)["d_infl_tm1"]
    # d_exp5y coefficient is an anchor; not part of gamma recovery
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"),
                      c("fit_d_E_tm3", "d_infl_tm1")]

    nm_g          <- c(paste0("fit_d_E_tm3_", lbl), paste0("d_infl_tm1_", lbl))
    b_g           <- c(c1_g, c2_g); names(b_g) <- nm_g
    beta          <- c(beta, b_g)
    dimnames(V_g) <- list(nm_g, nm_g)
    V_list[[lbl]] <- V_g
  }

  V <- matrix(0, 2*N, 2*N, dimnames = list(names(beta), names(beta)))
  for (i in splits) { pos <- (2*i-1):(2*i); V[pos, pos] <- V_list[[split_labels[i]]] }


  ##### Attention estimates #####

  gamma    <- setNames(numeric(N), split_labels)
  se_gamma <- setNames(numeric(N), split_labels)

  for (i in splits) {
    lbl <- split_labels[i]
    c1  <- beta[paste0("fit_d_E_tm3_", lbl)]
    c2  <- beta[paste0("d_infl_tm1_",  lbl)]
    gamma[i] <- as.numeric(c2 / (c1 + c2))

    grad <- rep(0, 2*N); names(grad) <- names(beta)
    grad[paste0("fit_d_E_tm3_", lbl)] <- -c2 / (c1 + c2)^2
    grad[paste0("d_infl_tm1_",  lbl)] <-  c1 / (c1 + c2)^2
    se_gamma[i] <- as.numeric(sqrt(t(grad) %*% V %*% grad))
  }

  H_fun <- function(b) {
    g <- sapply(splits, function(i) {
      c2 <- b[paste0("d_infl_tm1_",  split_labels[i])]
      c1 <- b[paste0("fit_d_E_tm3_", split_labels[i])]
      as.numeric(c2 / (c1 + c2))
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_val <- wald_test(H_fun, beta, V)

  list(gamma = gamma, se = se_gamma, p = p_val,
       n = n_obs, individuals = n_ind)
}


conduct_rev_att_9lag <- function(split, split_labels, data) {
  # 9-lag instrument robustness: uses E_{t-9} instead of E_{t-6} as AH instrument.
  # E_{t-9} does not appear in d_E_tm3 = E_{t-3} - E_{t-6}, so measurement error
  # in the instrument cannot contaminate the endogenous regressor — the bias
  # correction (gamma*) is unnecessary here. E_{t-9} is lag 3 in the quarterly
  # grid; first-stage strength is attenuated by rho^3 relative to the clean
  # E_{t-6} channel.

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Filter to observations with E_tm9 and CP weights #####

  df_est <- data %>%
    filter(!is.na(wb_wgt), !is.na(E_tm9))


  ##### Per-group IV with E_tm9 as instrument #####

  n_obs  <- setNames(numeric(N), split_labels)
  n_ind  <- setNames(numeric(N), split_labels)
  beta   <- numeric(0)
  V_list <- list()

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    n_obs[lbl] <- nrow(df_g)
    n_ind[lbl] <- n_distinct(df_g$a0010)

    m_g  <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
                  data = df_g, weights = ~wb_wgt, cluster = ~a0010,
                  warn = FALSE, notes = FALSE)
    c1_g <- coef(m_g)["fit_d_E_tm3"]
    c2_g <- coef(m_g)["d_infl_tm1"]
    V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"),
                      c("fit_d_E_tm3", "d_infl_tm1")]

    nm_g          <- c(paste0("fit_d_E_tm3_", lbl), paste0("d_infl_tm1_", lbl))
    b_g           <- c(c1_g, c2_g); names(b_g) <- nm_g
    beta          <- c(beta, b_g)
    dimnames(V_g) <- list(nm_g, nm_g)
    V_list[[lbl]] <- V_g
  }

  V <- matrix(0, 2*N, 2*N, dimnames = list(names(beta), names(beta)))
  for (i in splits) { pos <- (2*i-1):(2*i); V[pos, pos] <- V_list[[split_labels[i]]] }


  ##### Attention estimates #####

  gamma    <- setNames(numeric(N), split_labels)
  se_gamma <- setNames(numeric(N), split_labels)

  for (i in splits) {
    lbl <- split_labels[i]
    c1  <- beta[paste0("fit_d_E_tm3_", lbl)]
    c2  <- beta[paste0("d_infl_tm1_",  lbl)]
    gamma[i] <- as.numeric(c2 / (c1 + c2))

    grad <- rep(0, 2*N); names(grad) <- names(beta)
    grad[paste0("fit_d_E_tm3_", lbl)] <- -c2 / (c1 + c2)^2
    grad[paste0("d_infl_tm1_",  lbl)] <-  c1 / (c1 + c2)^2
    se_gamma[i] <- as.numeric(sqrt(t(grad) %*% V %*% grad))
  }

  H_fun <- function(b) {
    g <- sapply(splits, function(i) {
      c2 <- b[paste0("d_infl_tm1_",  split_labels[i])]
      c1 <- b[paste0("fit_d_E_tm3_", split_labels[i])]
      as.numeric(c2 / (c1 + c2))
    })
    sapply(2:N, function(i) g[i] - g[1])
  }
  p_val <- wald_test(H_fun, beta, V)

  list(gamma = gamma, se = se_gamma, p = p_val,
       n = n_obs, individuals = n_ind)
}
