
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


#### Decomposition plot ####

plot_attention_decomposition <- function(results, splits_list, output_path) {
  # For each split, produce a horizontal stacked bar chart decomposing group-level
  # attention relative to the population into three channels (log-scale, exact):
  #   sigma_pi_sq channel:  +ln(sigma_g^2 / sigma_pop^2)
  #   rho_pi      channel:  +2*ln(rho_g / rho_pop)
  #   lambda      channel:  -ln(lambda_g / lambda_pop)
  #   sum = ln((1-gamma_pop)/(1-gamma_g))  ~=  gamma_g - gamma_pop
  # Diamond marker shows the net (= exact log-ratio, not the approximation).

  pop        <- results[results$split == "population", ]
  ref_rho    <- pop$rho_iv9
  ref_sigma  <- pop$sigma_pi_sq
  ref_lambda <- pop$lambda_iv9

  for (spl in splits_list) {
    grp_rows <- results[results$split == spl, ]

    rows <- lapply(seq_len(nrow(grp_rows)), function(i) {
      r <- grp_rows[i, ]
      if (any(is.na(c(r$rho_iv9, r$sigma_pi_sq, r$lambda_iv9))) ||
          r$rho_iv9 <= 0 || r$sigma_pi_sq <= 0 || r$lambda_iv9 <= 0 ||
          ref_rho   <= 0 || ref_sigma     <= 0 || ref_lambda    <= 0)
        return(NULL)

      data.frame(
        group   = rep(r$label, 3),
        channel = c("sigma_pi_sq", "rho_pi", "lambda"),
        value   = c(
           log(r$sigma_pi_sq / ref_sigma),
           2 * log(r$rho_iv9  / ref_rho),
          -log(r$lambda_iv9   / ref_lambda)
        ),
        stringsAsFactors = FALSE
      )
    })

    plot_df <- do.call(rbind, Filter(Negate(is.null), rows))
    if (is.null(plot_df) || nrow(plot_df) == 0) next

    net_df <- plot_df %>%
      group_by(group) %>%
      summarise(net = sum(value), .groups = "drop")

    grp_order       <- rev(grp_rows$label)
    plot_df$group   <- factor(plot_df$group,   levels = grp_order)
    net_df$group    <- factor(net_df$group,    levels = grp_order)
    plot_df$channel <- factor(plot_df$channel, levels = c("lambda", "rho_pi", "sigma_pi_sq"))

    chan_colors <- c(
      sigma_pi_sq = "#006FB4",
      rho_pi      = "#467A39",
      lambda      = "#DA2131"
    )
    chan_labels <- c(
      sigma_pi_sq = expression(sigma[pi]^2~"(prior uncertainty)"),
      rho_pi      = expression(rho[pi]~"(persistence)"),
      lambda      = expression(tilde(lambda)~"(information cost)")
    )

    p <- ggplot(plot_df, aes(x = value, y = group, fill = channel)) +
      geom_col(position = "stack", width = 0.55) +
      geom_point(
        data        = net_df,
        aes(x = net, y = group),
        inherit.aes = FALSE,
        shape = 23, size = 3.5,
        fill = "white", color = "black", stroke = 1.0
      ) +
      geom_vline(xintercept = 0, linewidth = 0.45, color = "grey20") +
      scale_x_continuous(
        breaks = local({
          x_max <- max(abs(c(plot_df$value, net_df$net)), na.rm = TRUE)
          candidates <- if (x_max < 0.2) {
            c(0.85, 0.90, 0.95, 1.0, 1.05, 1.10, 1.15, 1.20)
          } else if (x_max < 0.5) {
            c(0.70, 0.75, 0.80, 0.90, 1.0, 1.10, 1.20, 1.30, 1.40, 1.50)
          } else {
            c(0.40, 0.50, 0.60, 0.75, 1.0, 1.25, 1.50, 2.00, 2.50)
          }
          log(candidates)
        }),
        labels = local({
          x_max <- max(abs(c(plot_df$value, net_df$net)), na.rm = TRUE)
          if (x_max < 0.2) {
            c("0.85", "0.90", "0.95", "1.0", "1.05", "1.10", "1.15", "1.20")
          } else if (x_max < 0.5) {
            c("0.70", "0.75", "0.80", "0.90", "1.0", "1.10", "1.20", "1.30", "1.40", "1.50")
          } else {
            c("0.40", "0.50", "0.60", "0.75", "1.0", "1.25", "1.50", "2.00", "2.50")
          }
        }),
        expand = expansion(mult = 0.08)
      ) +
      scale_fill_manual(
        values = chan_colors,
        labels = chan_labels,
        breaks = c("sigma_pi_sq", "rho_pi", "lambda")
      ) +
      labs(x = NULL, y = NULL, fill = NULL, title = NULL) +
      theme_minimal(base_family = "LM Roman") +
      theme(
        legend.position    = "none",
        axis.text          = element_text(size = 12),
        panel.grid.major.y = element_blank()
      )

    ggsave(
      filename = file.path(output_path, paste0("decomp_", spl, ".png")),
      plot     = p,
      device   = "png",
      width    = 7,
      height   = 1.4 + 0.75 * nrow(grp_rows),
      dpi      = 300
    )
  }
}


#### Estimation ####

conduct_rev_att <- function(split, split_labels, data, use_weights = TRUE) {
  # AH-IV estimates for two instruments (E_tm6, E_tm9) on the same CP-reweighted sample.
  # use_weights = FALSE skips wb_wgt filtering and runs feols without weights.
  # Returns raw betas + VCVs plus derived gamma, rho, and Wald test p-values.
  # lambda_tilde (which also needs sigma_pi_sq from bins) is computed in EA_analysis.R.

  N         <- length(split_labels)
  splits    <- seq_along(split_labels)
  split_var <- paste0(split, "_var")

  # Unified sample: E_tm3, E_tm6, E_tm9 all non-NA; additionally wb_wgt non-NA if weighted
  df_est <- if (use_weights) {
    data %>% filter(!is.na(wb_wgt), !is.na(E_tm3), !is.na(E_tm6), !is.na(E_tm9))
  } else {
    data %>% filter(!is.na(E_tm3), !is.na(E_tm6), !is.na(E_tm9))
  }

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

      m_g <- if (use_weights) {
        feols(
          as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
          data = df_g, weights = ~wb_wgt, cluster = ~a0010, warn = FALSE, notes = FALSE
        )
      } else {
        feols(
          as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
          data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE
        )
      }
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
