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
    labs(
      y = "respondents",
      x = "tenure",
      fill = NULL
    ) +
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


conduct_rev_att <- function(split, split_labels, data = NULL, struct_params = NULL){

  N <- length(split_labels)
  splits <- 1:length(split_labels)
  
  ##### Build results matrix #####
  
  rn <- c(
    paste0("$\\gamma_\\text{",      split_labels, "}$"),
    paste0("se_$\\gamma_\\text{",   split_labels, "}$"),
    "p: all $\\gamma$ equal",
    "p: linear trend $\\gamma$",
    paste0("$\\gamma^*_\\text{",    split_labels, "}$"),
    paste0("se_$\\gamma^*_\\text{", split_labels, "}$"),
    "p: all $\\gamma^*$ equal",
    "p: linear trend $\\gamma^*$",
    paste0("$n_\\text{",   split_labels, "}$"),
    paste0("$\\text{individuals}_\\text{", split_labels, "}$")
  )
  cn <- c("const")
  
  results <- matrix(NA, length(rn), length(cn), dimnames = list(rn, cn))
  
  
  ##### Helper: joint Wald chi-squared test #####
  
  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }
  
  
  ##### Mutate interaction variables #####

  df_split <- data
  
  for (i in splits) {
    lbl <- split_labels[i]

    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)                     := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("lag_exp_infl_dm_", lbl)       := lag_exp_infl_dm *      !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_dm_", lbl)             := FE_tm1_dm *            !!sym(paste0("d_", lbl))
    )
  }
  
  
  ##### Filter to common support #####

  # Observations with NA wb_wgt are outside the common support (their bin is
  # missing at least one group). Exclude them from estimation.
  df_est <- df_split %>% filter(!is.na(wb_wgt))


  ##### Observation counts #####

  results[paste0("$n_\\text{",   split_labels, "}$"), "const"] <- sapply(split_labels, function(lbl) sum(df_est[[paste0("d_", lbl)]]))
  results[paste0("$\\text{individuals}_\\text{", split_labels, "}$"), "const"] <- sapply(split_labels, function(lbl) length(unique(df_est$a0010[df_est[[paste0("d_", lbl)]] == 1])))

  terms <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"))))

  m    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms, collapse = " + "))), data = df_est, weights = wb_wgt)
  beta <- m$coefficients
  V    <- vcovCL(m, cluster = ~ a0010)
  
  attn    <- numeric(N)
  se_attn <- numeric(N)
  for (i in 1:N) {
    lag_pos <- 2*i - 1; FE_pos <- 2*i
    attn[i]    <- beta[FE_pos] / beta[lag_pos]
    se_attn[i] <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta, V)
  }
  
  H_fun <- function(b) sapply(2:N, function(i) b[2*i] / b[2*i-1] - b[2] / b[1])
  p_val <- wald_test(H_fun, beta, V)
  
  results[paste0("$\\gamma_\\text{",      split_labels, "}$"), "const"] <- attn
  results[paste0("se_$\\gamma_\\text{",   split_labels, "}$"), "const"] <- se_attn
  results["p: all $\\gamma$ equal",                      "const"] <- p_val

  if (N == 2) {
    results["p: linear trend $\\gamma$", "const"] <- p_val
  } else {
    scores    <- seq_along(split_labels)
    wts_trend <- 1 / se_attn^2
    fit_trend <- lm(attn ~ scores, weights = wts_trend)
    results["p: linear trend $\\gamma$", "const"] <- summary(fit_trend)$coefficients["scores", "Pr(>|t|)"]
  }

  if (!is.null(struct_params)) {
    for (i in 1:N) {
      lag_pos <- 2*i - 1; FE_pos <- 2*i
      a_g <- struct_params[[split_labels[i]]]$a
      b_g <- struct_params[[split_labels[i]]]$b
      gamma_true_i <- (beta[FE_pos]*(1 - a_g) - b_g*beta[lag_pos]) /
                      (beta[lag_pos]*(1 - b_g) - a_g*beta[FE_pos])
      se_true_i <- deltamethod(
        as.formula(paste0(
          "~ (x", FE_pos, "*(1-", a_g, ") - ", b_g, "*x", lag_pos, ") / ",
          "(x", lag_pos, "*(1-", b_g, ") - ", a_g, "*x", FE_pos, ")"
        )),
        beta, V
      )
      results[paste0("$\\gamma^*_\\text{", split_labels[i], "}$"), "const"] <- gamma_true_i
      results[paste0("se_$\\gamma^*_\\text{", split_labels[i], "}$"), "const"] <- se_true_i
    }

    H_fun_true <- function(b) {
      a_1 <- struct_params[[split_labels[1]]]$a
      b_1 <- struct_params[[split_labels[1]]]$b
      gamma_1 <- (b[2]*(1 - a_1) - b_1*b[1]) / (b[1]*(1 - b_1) - a_1*b[2])
      sapply(2:N, function(i) {
        lag_pos <- 2*i - 1; FE_pos <- 2*i
        a_i <- struct_params[[split_labels[i]]]$a
        b_i <- struct_params[[split_labels[i]]]$b
        (b[FE_pos]*(1 - a_i) - b_i*b[lag_pos]) / (b[lag_pos]*(1 - b_i) - a_i*b[FE_pos]) - gamma_1
      })
    }
    p_val_true <- wald_test(H_fun_true, beta, V)
    results["p: all $\\gamma^*$ equal", "const"] <- p_val_true

    if (N == 2) {
      results["p: linear trend $\\gamma^*$", "const"] <- p_val_true
    } else {
      gamma_true_vals <- results[paste0("$\\gamma^*_\\text{", split_labels, "}$"), "const"]
      se_true_vals    <- results[paste0("se_$\\gamma^*_\\text{", split_labels, "}$"), "const"]
      wts_true        <- 1 / se_true_vals^2
      fit_trend_true  <- lm(gamma_true_vals ~ scores, weights = wts_true)
      results["p: linear trend $\\gamma^*$", "const"] <- summary(fit_trend_true)$coefficients["scores", "Pr(>|t|)"]
    }
  }


  return(results)
}

conduct_rev_att_fe_comp <- function(split, split_labels, data = NULL) {

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper: joint Wald chi-squared test #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Mutate interaction variables #####

  df_split <- data

  for (i in splits) {
    lbl <- split_labels[i]

    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)               := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("lag_exp_infl_", lbl)    := lag_exp_infl    * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_", lbl)          := FE_tm1          * !!sym(paste0("d_", lbl)),
      !!paste0("lag_exp_infl_dm_", lbl) := lag_exp_infl_dm * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_dm_", lbl)       := FE_tm1_dm       * !!sym(paste0("d_", lbl))
    )
  }


  ##### Filter to common support #####

  df_est <- df_split %>% filter(!is.na(wb_wgt))


  ##### Observation counts #####

  n_obs <- setNames(
    sapply(split_labels, function(lbl) sum(df_est[[paste0("d_", lbl)]])),
    split_labels
  )
  n_ind <- setNames(
    sapply(split_labels, function(lbl) length(unique(df_est$a0010[df_est[[paste0("d_", lbl)]] == 1]))),
    split_labels
  )


  ##### Cross Section (common intercept) #####

  terms_cs <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_", lbl, "`"),
      paste0("`FE_tm1_", lbl, "`"))))

  m_cs    <- lm(as.formula(paste("exp_infl ~", paste(terms_cs, collapse = " + "))),
                data = df_est, weights = wb_wgt)
  beta_cs <- m_cs$coefficients
  V_cs    <- vcovCL(m_cs, cluster = ~ a0010)

  # (Intercept) occupies position 1; for group i: lag at 2i, FE at 2i+1
  gamma_cs <- setNames(numeric(N), split_labels)
  se_cs    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 2*i; FE_pos <- 2*i + 1
    gamma_cs[i] <- beta_cs[FE_pos] / beta_cs[lag_pos]
    se_cs[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_cs, V_cs)
  }

  H_fun_cs <- function(b) sapply(2:N, function(i) b[2*i+1] / b[2*i] - b[3] / b[2])
  p_cs <- wald_test(H_fun_cs, beta_cs, V_cs)


  ##### Group FE (one intercept per group, interleaved: d, lag, FE) #####

  terms_gfe <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`d_", lbl, "`"),
      paste0("`lag_exp_infl_", lbl, "`"),
      paste0("`FE_tm1_", lbl, "`"))))

  m_gfe    <- lm(as.formula(paste("exp_infl ~ 0 +", paste(terms_gfe, collapse = " + "))),
                 data = df_est, weights = wb_wgt)
  beta_gfe <- m_gfe$coefficients
  V_gfe    <- vcovCL(m_gfe, cluster = ~ a0010)

  # For group i: d at 3i-2, lag at 3i-1, FE at 3i
  gamma_gfe <- setNames(numeric(N), split_labels)
  se_gfe    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 3*i - 1; FE_pos <- 3*i
    gamma_gfe[i] <- beta_gfe[FE_pos] / beta_gfe[lag_pos]
    se_gfe[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_gfe, V_gfe)
  }

  H_fun_gfe <- function(b) sapply(2:N, function(i) b[3*i] / b[3*i-1] - b[3] / b[2])
  p_gfe <- wald_test(H_fun_gfe, beta_gfe, V_gfe)


  ##### Individual FE (within-demeaned, no bias correction) #####

  terms_ife <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"))))

  m_ife    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms_ife, collapse = " + "))),
                 data = df_est, weights = wb_wgt)
  beta_ife <- m_ife$coefficients
  V_ife    <- vcovCL(m_ife, cluster = ~ a0010)

  # For group i: lag at 2i-1, FE at 2i
  gamma_ife <- setNames(numeric(N), split_labels)
  se_ife    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 2*i - 1; FE_pos <- 2*i
    gamma_ife[i] <- beta_ife[FE_pos] / beta_ife[lag_pos]
    se_ife[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_ife, V_ife)
  }

  H_fun_ife <- function(b) sapply(2:N, function(i) b[2*i] / b[2*i-1] - b[2] / b[1])
  p_ife <- wald_test(H_fun_ife, beta_ife, V_ife)


  ##### Return #####

  list(
    gamma_cs  = gamma_cs,  se_cs  = se_cs,  p_cs  = p_cs,
    gamma_gfe = gamma_gfe, se_gfe = se_gfe, p_gfe = p_gfe,
    gamma_ife = gamma_ife, se_ife = se_ife, p_ife = p_ife,
    n = n_obs, individuals = n_ind
  )
}


conduct_rev_att_fe_comp_cfe <- function(split, split_labels, data = NULL) {

  N      <- length(split_labels)
  splits <- seq_along(split_labels)


  ##### Helper: joint Wald chi-squared test #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }


  ##### Mutate interaction variables #####

  df_split <- data

  for (i in splits) {
    lbl <- split_labels[i]

    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)               := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("lag_exp_infl_", lbl)    := lag_exp_infl    * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_", lbl)          := FE_tm1          * !!sym(paste0("d_", lbl)),
      !!paste0("lag_exp_infl_dm_", lbl) := lag_exp_infl_dm * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_dm_", lbl)       := FE_tm1_dm       * !!sym(paste0("d_", lbl))
    )
  }


  ##### Filter to common support #####

  df_est <- df_split %>% filter(!is.na(wb_wgt))


  ##### Observation counts #####

  n_obs <- setNames(
    sapply(split_labels, function(lbl) sum(df_est[[paste0("d_", lbl)]])),
    split_labels
  )
  n_ind <- setNames(
    sapply(split_labels, function(lbl) length(unique(df_est$a0010[df_est[[paste0("d_", lbl)]] == 1]))),
    split_labels
  )


  ##### Country info #####

  # Sorted so reference country (first alphabetically) is stable across splits.
  all_countries     <- sort(unique(df_est$a0020))
  K                 <- length(all_countries)
  non_ref_countries <- all_countries[-1]

  # K-1 explicit country dummies needed for the GFE model (see below).
  for (ctry in non_ref_countries) {
    df_est[[paste0("ctry_", ctry)]] <- as.integer(df_est$a0020 == ctry)
  }


  ##### Cross-section + country FE #####
  # ~ 0 + factor(a0020) replaces the single intercept with K country intercepts.
  # No collinearity: the group interaction terms do not individually sum to a constant.

  terms_cs <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_", lbl, "`"),
      paste0("`FE_tm1_", lbl, "`"))))

  m_cs    <- lm(as.formula(paste("exp_infl ~ 0 + factor(a0020) +", paste(terms_cs, collapse = " + "))),
                data = df_est, weights = wb_wgt)
  beta_cs <- m_cs$coefficients
  V_cs    <- vcovCL(m_cs, cluster = ~ a0010)

  # Country dummies at positions 1..K; for group i: lag at K+2i-1, FE at K+2i
  gamma_cs <- setNames(numeric(N), split_labels)
  se_cs    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- K + 2*i - 1; FE_pos <- K + 2*i
    gamma_cs[i] <- beta_cs[FE_pos] / beta_cs[lag_pos]
    se_cs[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_cs, V_cs)
  }

  H_fun_cs <- function(b) sapply(2:N, function(i) b[K+2*i] / b[K+2*i-1] - b[K+2] / b[K+1])
  p_cs <- wald_test(H_fun_cs, beta_cs, V_cs)


  ##### Group FE + country FE #####
  # Group dummies d_lbl1..d_lblN collectively sum to 1, as do all K country dummies,
  # so only K-1 country dummies can be added without perfect collinearity.
  # The reference country (alphabetically first) is absorbed into the group intercepts.

  country_terms_gfe <- paste0("`ctry_", non_ref_countries, "`")

  terms_gfe <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`d_", lbl, "`"),
      paste0("`lag_exp_infl_", lbl, "`"),
      paste0("`FE_tm1_", lbl, "`"))))

  m_gfe    <- lm(as.formula(paste("exp_infl ~ 0 +",
                                  paste(c(terms_gfe, country_terms_gfe), collapse = " + "))),
                 data = df_est, weights = wb_wgt)
  beta_gfe <- m_gfe$coefficients
  V_gfe    <- vcovCL(m_gfe, cluster = ~ a0010)

  # Group terms at positions 1..3N (interleaved d, lag, FE per group);
  # country dummies appended after, so group positions are unchanged.
  gamma_gfe <- setNames(numeric(N), split_labels)
  se_gfe    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 3*i - 1; FE_pos <- 3*i
    gamma_gfe[i] <- beta_gfe[FE_pos] / beta_gfe[lag_pos]
    se_gfe[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_gfe, V_gfe)
  }

  H_fun_gfe <- function(b) sapply(2:N, function(i) b[3*i] / b[3*i-1] - b[3] / b[2])
  p_gfe <- wald_test(H_fun_gfe, beta_gfe, V_gfe)


  ##### Individual FE (unchanged — individual intercepts already absorb country effects) #####

  terms_ife <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"))))

  m_ife    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms_ife, collapse = " + "))),
                 data = df_est, weights = wb_wgt)
  beta_ife <- m_ife$coefficients
  V_ife    <- vcovCL(m_ife, cluster = ~ a0010)

  gamma_ife <- setNames(numeric(N), split_labels)
  se_ife    <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 2*i - 1; FE_pos <- 2*i
    gamma_ife[i] <- beta_ife[FE_pos] / beta_ife[lag_pos]
    se_ife[i]    <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta_ife, V_ife)
  }

  H_fun_ife <- function(b) sapply(2:N, function(i) b[2*i] / b[2*i-1] - b[2] / b[1])
  p_ife <- wald_test(H_fun_ife, beta_ife, V_ife)


  ##### Return #####

  list(
    gamma_cs  = gamma_cs,  se_cs  = se_cs,  p_cs  = p_cs,
    gamma_gfe = gamma_gfe, se_gfe = se_gfe, p_gfe = p_gfe,
    gamma_ife = gamma_ife, se_ife = se_ife, p_ife = p_ife,
    n = n_obs, individuals = n_ind
  )
}


conduct_self_rep_att <- function(split, split_labels, data = NULL) {
  
  N         <- length(split_labels)
  ref_label <- split_labels[1]
  non_ref   <- split_labels[-1]

  df_ord <- data %>%
    filter(a0030 %in% c(44L, 56L, 68L), !is.na(self_assessed_att), !is.na(wb_wgt)) %>%
    group_by(a0010) %>%
    slice_sample(n = 1) %>%
    ungroup()

  df_ord$att_factor <- factor(df_ord$self_assessed_att, levels = 1:5, ordered = TRUE)
  df_ord$grp <- factor(df_ord[[paste0(split, "_var")]], levels = seq_len(N),
                       labels = split_labels)
  df_ord$grp <- relevel(df_ord$grp, ref = ref_label)
  df_ord$wb_wgt_norm <- df_ord$wb_wgt / mean(df_ord$wb_wgt)  # normalize to mean 1 for numerical stability

  m <- MASS::polr(att_factor ~ grp, data = df_ord, weights = wb_wgt_norm, Hess = TRUE, method = "logistic")
  V <- sandwich::vcovCL(m, cluster = ~ a0010)

  beta_names <- paste0("grp", non_ref)
  betas <- coef(m)[beta_names]
  ses   <- sqrt(diag(V)[beta_names])
  names(betas) <- non_ref; names(ses) <- non_ref

  grp_levels <- split_labels

  ames_list <- lapply(non_ref, function(lbl) {
    df_ref <- df_ord; df_ref$grp <- factor(ref_label, levels = grp_levels)
    df_grp <- df_ord; df_grp$grp <- factor(lbl,       levels = grp_levels)
    p_ref <- predict(m, newdata = df_ref, type = "probs")
    p_grp <- predict(m, newdata = df_grp, type = "probs")
    apply(p_grp - p_ref, 2, weighted.mean, w = df_ord$wb_wgt_norm)
  })
  names(ames_list) <- non_ref

  n_per_group <- sapply(split_labels, function(lbl) sum(df_ord$grp == lbl, na.rm = TRUE))

  list(ref_label = ref_label, non_ref = non_ref,
       betas = betas, ses = ses, ames = ames_list, n = n_per_group)
}




conduct_rev_att_tenure <- function(split, split_labels, data, struct_params = NULL) {

  N      <- length(split_labels)
  splits <- seq_along(split_labels)

  ##### Build results matrix #####

  rn <- c(
    paste0("$\\gamma_\\text{",      split_labels, "}$"),
    paste0("se_$\\gamma_\\text{",   split_labels, "}$"),
    "p: all $\\gamma$ equal",
    "p: linear trend $\\gamma$",
    paste0("$\\gamma^*_\\text{",    split_labels, "}$"),
    paste0("se_$\\gamma^*_\\text{", split_labels, "}$"),
    "p: all $\\gamma^*$ equal",
    "p: linear trend $\\gamma^*$",
    paste0("$n_\\text{",   split_labels, "}$"),
    paste0("$\\text{individuals}_\\text{", split_labels, "}$")
  )
  results <- matrix(NA, length(rn), 1L, dimnames = list(rn, "const"))

  ##### Helper #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1L)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }

  ##### Group dummies and main within-demeaned interactions #####

  df_split <- data
  for (i in splits) {
    lbl <- split_labels[i]
    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)               := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("lag_exp_infl_dm_", lbl) := lag_exp_infl_dm * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_dm_", lbl)       := FE_tm1_dm       * !!sym(paste0("d_", lbl))
    )
  }

  ##### Group-specific tenure dummies (within-individual demeaned) #####

  tenure_cats <- 2:24
  df_split    <- df_split %>% mutate(tenure_cat = pmin(tenure, 24L))

  ten_raw <- character(0)
  for (lbl in split_labels) {
    for (k in tenure_cats) {
      vn <- paste0("ten_", lbl, "_", k)
      ten_raw <- c(ten_raw, vn)
      df_split[[vn]] <- df_split[[paste0("d_", lbl)]] * (df_split$tenure_cat == k)
    }
  }

  df_split <- df_split %>%
    group_by(a0010) %>%
    mutate(across(all_of(ten_raw), ~ . - mean(., na.rm = TRUE), .names = "{.col}_dm")) %>%
    ungroup()

  ##### Filter to common support #####

  df_est <- df_split %>% filter(!is.na(wb_wgt))

  ##### Observation counts #####

  results[paste0("$n_\\text{", split_labels, "}$"), "const"] <-
    sapply(split_labels, function(lbl) sum(df_est[[paste0("d_", lbl)]]))
  results[paste0("$\\text{individuals}_\\text{", split_labels, "}$"), "const"] <-
    sapply(split_labels, function(lbl)
      length(unique(df_est$a0010[df_est[[paste0("d_", lbl)]] == 1])))

  ##### Regression formula #####

  main_terms   <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"))))

  tenure_terms <- unlist(lapply(split_labels, function(lbl)
    sapply(tenure_cats, function(k) paste0("`ten_", lbl, "_", k, "_dm`"))))

  m    <- lm(
    as.formula(paste("exp_infl_dm ~ 0 +", paste(c(main_terms, tenure_terms), collapse = " + "))),
    data = df_est, weights = wb_wgt
  )
  beta <- m$coefficients
  V    <- vcovCL(m, cluster = ~a0010)

  ##### Attention estimates #####

  attn    <- numeric(N)
  se_attn <- numeric(N)
  for (i in 1:N) {
    lag_pos <- 2*i - 1; FE_pos <- 2*i
    attn[i]    <- beta[FE_pos] / beta[lag_pos]
    se_attn[i] <- deltamethod(as.formula(paste0("~x", FE_pos, "/x", lag_pos)), beta, V)
  }

  H_fun <- function(b) sapply(2:N, function(i) b[2*i] / b[2*i-1] - b[2] / b[1])
  p_val <- wald_test(H_fun, beta, V)

  results[paste0("$\\gamma_\\text{",    split_labels, "}$"), "const"] <- attn
  results[paste0("se_$\\gamma_\\text{", split_labels, "}$"), "const"] <- se_attn
  results["p: all $\\gamma$ equal", "const"] <- p_val

  if (N == 2) {
    results["p: linear trend $\\gamma$", "const"] <- p_val
  } else {
    scores    <- seq_along(split_labels)
    wts_trend <- 1 / se_attn^2
    fit_trend <- lm(attn ~ scores, weights = wts_trend)
    results["p: linear trend $\\gamma$", "const"] <-
      summary(fit_trend)$coefficients["scores", "Pr(>|t|)"]
  }

  ##### Bias correction #####

  if (!is.null(struct_params)) {
    for (i in 1:N) {
      lag_pos <- 2*i - 1; FE_pos <- 2*i
      a_g <- struct_params[[split_labels[i]]]$a
      b_g <- struct_params[[split_labels[i]]]$b
      gamma_true_i <- (beta[FE_pos] * (1 - a_g) - b_g * beta[lag_pos]) /
                      (beta[lag_pos] * (1 - b_g) - a_g * beta[FE_pos])
      se_true_i    <- deltamethod(
        as.formula(paste0(
          "~(x", FE_pos, "*(1-", a_g, ")-", b_g, "*x", lag_pos, ")/",
          "(x", lag_pos, "*(1-", b_g, ")-", a_g, "*x", FE_pos, ")"
        )),
        beta, V
      )
      results[paste0("$\\gamma^*_\\text{", split_labels[i], "}$"), "const"] <- gamma_true_i
      results[paste0("se_$\\gamma^*_\\text{", split_labels[i], "}$"), "const"] <- se_true_i
    }

    H_fun_true <- function(b) {
      a_1 <- struct_params[[split_labels[1]]]$a
      b_1 <- struct_params[[split_labels[1]]]$b
      g_1 <- (b[2] * (1 - a_1) - b_1 * b[1]) / (b[1] * (1 - b_1) - a_1 * b[2])
      sapply(2:N, function(i) {
        lag_pos <- 2*i - 1; FE_pos <- 2*i
        a_i <- struct_params[[split_labels[i]]]$a
        b_i <- struct_params[[split_labels[i]]]$b
        (b[FE_pos] * (1 - a_i) - b_i * b[lag_pos]) /
          (b[lag_pos] * (1 - b_i) - a_i * b[FE_pos]) - g_1
      })
    }
    p_val_true <- wald_test(H_fun_true, beta, V)
    results["p: all $\\gamma^*$ equal", "const"] <- p_val_true

    if (N == 2) {
      results["p: linear trend $\\gamma^*$", "const"] <- p_val_true
    } else {
      gamma_true_vals <- results[paste0("$\\gamma^*_\\text{", split_labels, "}$"), "const"]
      se_true_vals    <- results[paste0("se_$\\gamma^*_\\text{", split_labels, "}$"), "const"]
      wts_true        <- 1 / se_true_vals^2
      fit_trend_true  <- lm(gamma_true_vals ~ scores, weights = wts_true)
      results["p: linear trend $\\gamma^*$", "const"] <-
        summary(fit_trend_true)$coefficients["scores", "Pr(>|t|)"]
    }
  }

  return(results)
}


conduct_rev_att_5y <- function(split, split_labels, data) {

  N      <- length(split_labels)
  splits <- seq_along(split_labels)

  ##### Helper: joint Wald chi-squared test #####

  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }

  ##### Convert 5y expectation to qoq and build interaction variables #####

  df_split <- data %>% mutate(exp_infl_5y = bring_to_qoq(exp_infl_5y_pf))

  for (i in splits) {
    lbl <- split_labels[i]
    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)            := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("exp_5y_", lbl)       := exp_infl_5y  * !!sym(paste0("d_", lbl)),
      !!paste0("lag_exp_infl_", lbl) := lag_exp_infl * !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_", lbl)       := FE_tm1       * !!sym(paste0("d_", lbl))
    )
  }

  ##### Filter: common support and non-NA 5y #####

  df_est <- df_split %>% filter(!is.na(wb_wgt), !is.na(exp_infl_5y))

  ##### Observation counts #####

  n_obs <- setNames(
    sapply(split_labels, function(lbl) sum(df_est[[paste0("d_", lbl)]])),
    split_labels
  )
  n_ind <- setNames(
    sapply(split_labels, function(lbl) length(unique(df_est$a0010[df_est[[paste0("d_", lbl)]] == 1]))),
    split_labels
  )

  ##### Regression: exp_infl ~ 0 + exp_5y_lbl + lag_exp_infl_lbl + FE_tm1_lbl #####
  # For group i: exp_5y at 3i-2, lag at 3i-1, FE at 3i

  terms <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`exp_5y_", lbl, "`"),
      paste0("`lag_exp_infl_", lbl, "`"),
      paste0("`FE_tm1_", lbl, "`"))))

  m    <- lm(as.formula(paste("exp_infl ~ 0 +", paste(terms, collapse = " + "))),
             data = df_est, weights = wb_wgt)
  beta <- m$coefficients
  V    <- vcovCL(m, cluster = ~ a0010)

  ##### Attention estimates #####

  gamma    <- setNames(numeric(N), split_labels)
  se_gamma <- setNames(numeric(N), split_labels)
  for (i in 1:N) {
    lag_pos <- 3*i - 1; FE_pos <- 3*i
    gamma[i]    <- beta[FE_pos] / beta[lag_pos]
    se_gamma[i] <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta, V)
  }

  H_fun <- function(b) sapply(2:N, function(i) b[3*i] / b[3*i-1] - b[3] / b[2])
  p_val <- wald_test(H_fun, beta, V)

  if (N == 2) {
    p_trend <- p_val
  } else {
    scores    <- seq_along(split_labels)
    wts_trend <- 1 / se_gamma^2
    fit_trend <- lm(gamma ~ scores, weights = wts_trend)
    p_trend   <- summary(fit_trend)$coefficients["scores", "Pr(>|t|)"]
  }

  list(gamma = gamma, se = se_gamma, p = p_val, p_trend = p_trend,
       n = n_obs, individuals = n_ind)
}


att_by_compl_obs_group <- function(data, output_path) {

  bins <- list(
    c(6,  8),
    c(9,  11),
    c(12, 14),
    c(15, 17),
    c(18, 20),
    c(21, Inf)
  )
  bin_labels <- c("6-8", "9-11", "12-14", "15-17", "18-20", "21+")

  results <- data.frame(
    bin_label = character(),
    gamma     = numeric(),
    se_gamma  = numeric(),
    n_obs     = integer(),
    n_ind     = integer()
  )

  for (i in seq_along(bins)) {
    lo <- bins[[i]][1]
    hi <- bins[[i]][2]

    df_iter <- data %>%
      group_by(a0010) %>%
      filter(n() >= lo & n() <= hi) %>%
      mutate(
        exp_infl_dm     = exp_infl     - mean(exp_infl,     na.rm = TRUE),
        lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm = TRUE),
        FE_tm1_dm       = FE_tm1       - mean(FE_tm1,       na.rm = TRUE)
      ) %>%
      ungroup() %>%
      filter(!is.na(exp_infl_dm) & !is.na(lag_exp_infl_dm) & !is.na(FE_tm1_dm))

    n_ind <- length(unique(df_iter$a0010))
    if (nrow(df_iter) < 10 || n_ind < 5) next

    m    <- lm(exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm, data = df_iter)
    V    <- vcovCL(m, cluster = ~a0010)
    beta <- coef(m)

    results <- rbind(results, data.frame(
      bin_label = bin_labels[i],
      gamma     = as.numeric(beta["FE_tm1_dm"] / beta["lag_exp_infl_dm"]),
      se_gamma  = as.numeric(deltamethod(~x2/x1, beta, V)),
      n_obs     = nrow(df_iter),
      n_ind     = n_ind
    ))
  }

  results$bin_label <- factor(results$bin_label, levels = bin_labels)

  p <- results %>%
    ggplot(aes(x = bin_label, y = gamma)) +
    geom_errorbar(aes(ymin = gamma - 1.96 * se_gamma, ymax = gamma + 1.96 * se_gamma),
                  width = 0.2, color = "#006FB4", linewidth = 0.7) +
    geom_point(color = "#006FB4", size = 2.5) +
    coord_cartesian(ylim = c(0, 1.5)) +
    labs(
      x = "complete obs window",
      y = "attention"
    ) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      axis.title = element_text(size = 14),
      axis.text  = element_text(size = 12)
    )

  ggsave(
    filename = file.path(output_path, "att_by_compl_obs_group.png"),
    plot     = p,
    device   = "png",
    width    = 7,
    height   = 4,
    dpi      = 300
  )

  invisible(results)
}


att_by_compl_obs_group_ah <- function(data, output_path) {

  # bins defined in raw-wave terms; AH obs = raw - 6 for monthly-observed individuals
  # (df_fd is built from df_comb directly, so E_tm6 only needs wave t-6 to exist)
  bins <- list(
    c(3,  5),   # raw  9-11
    c(6,  8),   # raw 12-14
    c(9,  11),  # raw 15-17
    c(12, 14),  # raw 18-20
    c(15, 17),  # raw 21-23
    c(18, 18),  # raw 24
    c(19, Inf)  # raw >24
  )
  loop_labels    <- c("9-11", "12-14", "15-17", "18-20", "21-23", "24", ">24")
  bin_labels     <- c("9-11", "12-14", "15-17", "18-20", "21-23", "24", ">24 restr.", ">24")
  bin_labels_raw <- c("9-11\n(3-5)", "12-14\n(6-8)",
                      "15-17\n(9-11)", "18-20\n(12-14)", "21-23\n(15-17)",
                      "24\n(18)", ">24 restr.\n(first 18)", ">24\n(>18)")

  results <- data.frame(
    bin_label = character(),
    gamma     = numeric(),
    se_gamma  = numeric(),
    n_obs     = integer(),
    n_ind     = integer()
  )

  for (i in seq_along(bins)) {
    lo <- bins[[i]][1]
    hi <- bins[[i]][2]

    df_iter <- data %>%
      group_by(a0010) %>%
      filter(n() >= lo & n() <= hi) %>%
      ungroup() %>%
      filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

    n_ind <- length(unique(df_iter$a0010))
    if (nrow(df_iter) < 10 || n_ind < 5) next

    m  <- feols(
      d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
      data    = df_iter,
      cluster = ~a0010,
      warn    = FALSE,
      notes   = FALSE
    )

    c1 <- coef(m)["fit_d_E_tm3"]
    c2 <- coef(m)["d_infl_tm1"]
    gamma <- as.numeric(c2 / (c1 + c2))

    V    <- vcov(m)
    grad <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
    names(grad) <- c("fit_d_E_tm3", "d_infl_tm1")
    se_gamma <- as.numeric(sqrt(t(grad) %*% V[names(grad), names(grad)] %*% grad))

    results <- rbind(results, data.frame(
      bin_label = loop_labels[i],
      gamma     = gamma,
      se_gamma  = se_gamma,
      n_obs     = nrow(df_iter),
      n_ind     = n_ind
    ))
  }

  # ">24 restr.": individuals with >18 AH obs (>24 raw), restricted to first 18 AH obs
  df_restr <- data %>%
    group_by(a0010) %>%
    filter(n() > 18) %>%
    arrange(a0030) %>%
    slice_head(n = 18) %>%
    ungroup() %>%
    filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

  n_ind_restr <- n_distinct(df_restr$a0010)

  if (nrow(df_restr) >= 10 && n_ind_restr >= 5) {
    m_r  <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                  data = df_restr, cluster = ~a0010, warn = FALSE, notes = FALSE)
    c1_r <- coef(m_r)["fit_d_E_tm3"]
    c2_r <- coef(m_r)["d_infl_tm1"]
    gamma_r  <- as.numeric(c2_r / (c1_r + c2_r))
    V_r      <- vcov(m_r)
    grad_r   <- c(-c2_r / (c1_r + c2_r)^2, c1_r / (c1_r + c2_r)^2)
    names(grad_r) <- c("fit_d_E_tm3", "d_infl_tm1")
    se_r <- as.numeric(sqrt(t(grad_r) %*% V_r[names(grad_r), names(grad_r)] %*% grad_r))

    results <- rbind(results, data.frame(
      bin_label = ">24 restr.",
      gamma     = gamma_r,
      se_gamma  = se_r,
      n_obs     = nrow(df_restr),
      n_ind     = n_ind_restr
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
    labs(
      x = "raw waves / AH FD obs",
      y = "attention"
    ) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      axis.title = element_text(size = 14),
      axis.text  = element_text(size = 12)
    )

  ggsave(
    filename = file.path(output_path, "att_by_compl_obs_group_ah.png"),
    plot     = p,
    device   = "png",
    width    = 7,
    height   = 4,
    dpi      = 300
  )

  invisible(results)
}


plot_obs_per_wave <- function(df, output_path) {
  obs_per_wave <- df %>%
    mutate(country_grp = ifelse(a0020 %in% c("DE", "ES", "FR", "IT"), a0020, "Others")) %>%
    count(country_grp, a0030) %>%
    mutate(date = ym("2020-01") + months(a0030 - 1))

  p <- ggplot(obs_per_wave, aes(x = date, y = n, fill = country_grp)) +
    geom_col(width = 20) +
    scale_x_date(breaks = seq(ym("2020-07"), max(obs_per_wave$date), by = "6 months"),
                 date_labels = "%b %Y") +
    labs(x = NULL, y = "used observations", fill = "Country") +
    scale_fill_manual(values = c("DE" = "#006FB4", "ES" = "#F29527", "FR" = "#467A39",
                                 "IT" = "#DA2131", "Others" = "#707070")) +
    theme_minimal(base_family = "LM Roman") +
    theme(axis.text.x  = element_text(angle = 45, hjust = 1, size = 12),
          axis.title   = element_text(size = 14),
          axis.text.y  = element_text(size = 12),
          legend.position = "bottom")

  ggsave(file.path(output_path, "obs_per_wave.png"), plot = p, device = "png",
         width = 7, height = 4, dpi = 300)
}

plot_attrition_by_split <- function(df, df_comb, output_path) {
  split_vars <- c(
    gender_var = "Gender",
    age_var    = "Age",
    quint_var  = "Income",
    educ_var   = "Education"
  )

  label_maps <- list(
    gender_var = setNames(c("male", "female"),
                          as.character(sort(unique(na.omit(as.character(df$gender_var)))))),
    age_var    = setNames(c("18-34", "35-49", "50+"),
                          as.character(sort(unique(na.omit(as.character(df$age_var)))))),
    quint_var  = setNames(c("Q1", "Q2", "Q3", "Q4", "Q5"),
                          as.character(sort(unique(na.omit(as.character(df$quint_var)))))),
    educ_var   = setNames(c("secondary", "higher"),
                          as.character(sort(unique(na.omit(as.character(df$educ_var))))))
  )

  # real survey tenure for all individuals, taken from the unfiltered df_comb
  ind_comb <- df_comb %>%
    arrange(a0010, a0030) %>%
    group_by(a0010) %>%
    summarise(
      max_tenure = n(),
      gender_var = first(gender_var),
      age_var    = first(age_var),
      quint_var  = first(quint_var),
      educ_var   = first(educ_var),
      .groups    = "drop"
    )

  # same tenure measure but restricted to individuals in the estimation sample
  in_sample    <- unique(df$a0010)
  ind_filtered <- ind_comb %>% filter(a0010 %in% in_sample)

  max_t <- max(ind_comb$max_tenure)

  make_curves <- function(idata, sv, lmap) {
    bind_rows(lapply(names(lmap), function(g) {
      mt <- idata$max_tenure[!is.na(idata[[sv]]) & as.character(idata[[sv]]) == g]
      if (length(mt) == 0) return(NULL)
      tibble(
        group  = lmap[[g]],
        tenure = seq_len(max_t),
        pct    = vapply(seq_len(max_t), function(t) mean(mt >= t) * 100, numeric(1))
      )
    }))
  }

  for (sv in names(split_vars)) {
    lmap <- label_maps[[sv]]

    att_filtered <- make_curves(ind_filtered, sv, lmap)
    att_comb     <- make_curves(ind_comb,     sv, lmap)

    p <- ggplot() +
      geom_line(data = att_comb,     aes(x = tenure, y = pct, color = group),
                linetype = "dashed", linewidth = 0.6) +
      geom_line(data = att_filtered, aes(x = tenure, y = pct, color = group),
                linetype = "solid",  linewidth = 0.8) +
      scale_x_continuous(limits = c(1, 24), breaks = seq(0, 24, by = 6),
                         expand = expansion(0)) +
      scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
      labs(
        x     = "Tenure",
        y     = "Attrition",
        color = split_vars[[sv]]
      ) +
      theme_minimal(base_family = "LM Roman") +
      theme(
        legend.position         = c(0.97, 0.97),
        legend.justification    = c("right", "top"),
        legend.background       = element_rect(fill = "white", colour = NA),
        axis.text               = element_text(size = 11),
        axis.title              = element_text(size = 12)
      )

    ggsave(
      filename = file.path(output_path, paste0("attrition_", gsub("_var", "", sv), ".png")),
      plot     = p,
      device   = "png",
      width    = 7,
      height   = 4,
      dpi      = 300
    )
  }
}
