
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


#### Estimation ####

conduct_rev_att <- function(split, split_labels, data) {
  # AH-IV estimates for two instruments (E_tm6, E_tm9) on the same CP-reweighted sample.
  # Returns raw betas + VCVs plus derived gamma, rho, and Wald test p-values.
  # lambda_tilde (which also needs sigma_pi_sq from bins) is computed in EA_analysis.R.

  N         <- length(split_labels)
  splits    <- seq_along(split_labels)
  split_var <- paste0(split, "_var")

  # Unified sample: wb_wgt, E_tm3, E_tm6, E_tm9 all non-NA
  df_est <- data %>% filter(!is.na(wb_wgt), !is.na(E_tm3), !is.na(E_tm6), !is.na(E_tm9))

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
    beta   <- numeric(0)
    V_list <- list()

    for (i in splits) {
      lbl  <- split_labels[i]
      df_g <- df_est %>% filter(!!sym(split_var) == i)

      m_g <- feols(
        as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
        data = df_g, weights = ~wb_wgt, cluster = ~a0010, warn = FALSE, notes = FALSE
      )
      c1_g <- coef(m_g)["fit_d_E_tm3"]
      c2_g <- coef(m_g)["d_infl_tm1"]
      V_g  <- vcov(m_g)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]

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

    list(
      gamma    = gamma,   se_gamma = se_gamma,
      rho      = rho,     se_rho   = se_rho,
      p_gamma  = wald_test(H_gamma, beta, V_full),
      p_rho    = wald_test(H_rho,   beta, V_full),
      beta     = beta,    V        = V_full
    )
  }

  iv6 <- run_spec("E_tm6", "iv6")
  iv9 <- run_spec("E_tm9", "iv9")

  list(
    gamma_iv6    = iv6$gamma,   se_iv6       = iv6$se_gamma,
    rho_iv6      = iv6$rho,     se_rho_iv6   = iv6$se_rho,
    p_gamma_iv6  = iv6$p_gamma, p_rho_iv6    = iv6$p_rho,
    beta_iv6     = iv6$beta,    V_iv6        = iv6$V,
    gamma_iv9    = iv9$gamma,   se_iv9       = iv9$se_gamma,
    rho_iv9      = iv9$rho,     se_rho_iv9   = iv9$se_rho,
    p_gamma_iv9  = iv9$p_gamma, p_rho_iv9    = iv9$p_rho,
    beta_iv9     = iv9$beta,    V_iv9        = iv9$V,
    n            = n_obs,       individuals  = n_ind
  )
}
