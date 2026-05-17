### test lab ###

# ── Estimator comparison for γ (pooled, no group split) ───────────────────

df_1st_filtered <- df_1st_filtered %>%
  group_by(a0010) %>%
  filter(n() >= 15) %>%
  ungroup()

# Spec 1: within (demeaning) — baseline
m_tl_w  <- lm(exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm, data = df_1st_filtered)
b_tl_w  <- coef(m_tl_w)
V_tl_w  <- vcovCL(m_tl_w, cluster = ~a0010)
g_tl_w  <- b_tl_w["FE_tm1_dm"] / b_tl_w["lag_exp_infl_dm"]
jac     <- c(-b_tl_w["FE_tm1_dm"] / b_tl_w["lag_exp_infl_dm"]^2,
              1 / b_tl_w["lag_exp_infl_dm"])
se_tl_w <- sqrt(as.numeric(jac %*%
  V_tl_w[c("lag_exp_infl_dm", "FE_tm1_dm"), c("lag_exp_infl_dm", "FE_tm1_dm")] %*% jac))

# Spec 2: split-panel jackknife (Dhaene & Jochmans 2015)
# γ_SPJ = 2·γ_full − ½·(γ_h1 + γ_h2) cancels the leading O(1/T) Nickell bias.
# Each half-panel is re-demeaned within the individual × half cell so the within
# estimator is applied correctly on each sub-panel.

df_tl_spj <- df_1st_filtered %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(half = ifelse(row_number() <= floor(n() / 2), 1L, 2L)) %>%
  ungroup() %>%
  group_by(a0010, half) %>%
  mutate(
    exp_infl_dm_h     = exp_infl    - mean(exp_infl),
    lag_exp_infl_dm_h = lag_exp_infl - mean(lag_exp_infl),
    FE_tm1_dm_h       = FE_tm1      - mean(FE_tm1)
  ) %>%
  ungroup()

m_tl_h1  <- lm(exp_infl_dm_h ~ 0 + lag_exp_infl_dm_h + FE_tm1_dm_h,
                data = df_tl_spj[df_tl_spj$half == 1L, ])
b_tl_h1  <- coef(m_tl_h1)
V_tl_h1  <- vcovCL(m_tl_h1, cluster = ~a0010)
g_tl_h1  <- b_tl_h1["FE_tm1_dm_h"] / b_tl_h1["lag_exp_infl_dm_h"]
jac      <- c(-b_tl_h1["FE_tm1_dm_h"] / b_tl_h1["lag_exp_infl_dm_h"]^2,
               1 / b_tl_h1["lag_exp_infl_dm_h"])
se_tl_h1 <- sqrt(as.numeric(jac %*%
  V_tl_h1[c("lag_exp_infl_dm_h", "FE_tm1_dm_h"), c("lag_exp_infl_dm_h", "FE_tm1_dm_h")] %*% jac))

m_tl_h2  <- lm(exp_infl_dm_h ~ 0 + lag_exp_infl_dm_h + FE_tm1_dm_h,
                data = df_tl_spj[df_tl_spj$half == 2L, ])
b_tl_h2  <- coef(m_tl_h2)
V_tl_h2  <- vcovCL(m_tl_h2, cluster = ~a0010)
g_tl_h2  <- b_tl_h2["FE_tm1_dm_h"] / b_tl_h2["lag_exp_infl_dm_h"]
jac      <- c(-b_tl_h2["FE_tm1_dm_h"] / b_tl_h2["lag_exp_infl_dm_h"]^2,
               1 / b_tl_h2["lag_exp_infl_dm_h"])
se_tl_h2 <- sqrt(as.numeric(jac %*%
  V_tl_h2[c("lag_exp_infl_dm_h", "FE_tm1_dm_h"), c("lag_exp_infl_dm_h", "FE_tm1_dm_h")] %*% jac))

g_tl_spj  <- 2 * g_tl_w - 0.5 * (g_tl_h1 + g_tl_h2)
# SE: propagated from linear combination; treats the three estimates as independent
# (positive correlation means this over-estimates, so treat as upper bound)
se_tl_spj <- sqrt(4 * se_tl_w^2 + 0.25 * se_tl_h1^2 + 0.25 * se_tl_h2^2)

cat("\n── Estimator comparison (pooled γ) ──────────────────────────────\n")
cat(sprintf("  Within (demeaning):  γ = %.4f  (SE = %.4f)\n", g_tl_w,   se_tl_w))
cat(sprintf("  SPJ bias-corrected:  γ = %.4f  (SE ≈ %.4f, upper bound)\n", g_tl_spj, se_tl_spj))
cat("─────────────────────────────────────────────────────────────────\n\n")

################



att_by_compl_obs_group_spj <- function(data, output_path) {

  bins <- list(
    # c(6,  8),
    # c(9,  11),
    # c(12, 14),
    c(15, 17),
    c(18, 20),
    c(21, Inf)
  )
  bin_labels <- c("15-17", "18-20", "21+") # "6-8", "9-11", "12-14", 

  results <- data.frame(
    bin_label = character(),
    estimator = character(),
    gamma     = numeric(),
    se_gamma  = numeric(),
    n_obs     = integer(),
    n_ind     = integer()
  )

  for (i in seq_along(bins)) {
    lo <- bins[[i]][1]
    hi <- bins[[i]][2]

    df_bin <- data %>%
      group_by(a0010) %>%
      filter(n() >= lo & n() <= hi) %>%
      ungroup()

    n_ind <- length(unique(df_bin$a0010))
    if (nrow(df_bin) < 10 || n_ind < 5) next

    # within (full-panel demeaning)
    df_full <- df_bin %>%
      group_by(a0010) %>%
      mutate(
        exp_infl_dm     = exp_infl     - mean(exp_infl,     na.rm = TRUE),
        lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm = TRUE),
        FE_tm1_dm       = FE_tm1       - mean(FE_tm1,       na.rm = TRUE)
      ) %>%
      ungroup() %>%
      filter(!is.na(exp_infl_dm) & !is.na(lag_exp_infl_dm) & !is.na(FE_tm1_dm))

    m_full  <- lm(exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm, data = df_full)
    b_full  <- coef(m_full)
    V_full  <- vcovCL(m_full, cluster = ~a0010)
    g_full  <- as.numeric(b_full["FE_tm1_dm"] / b_full["lag_exp_infl_dm"])
    se_full <- as.numeric(deltamethod(~x2/x1, b_full, V_full))

    results <- rbind(results, data.frame(
      bin_label = bin_labels[i], estimator = "within",
      gamma = g_full, se_gamma = se_full,
      n_obs = nrow(df_full), n_ind = n_ind
    ))

    # SPJ (randomised half-assignment, 200 iterations):
    # Each individual's panel is split chronologically into early and late half.
    # In every iteration a coin flip decides which half goes into sample A and
    # which into sample B — independently per individual. This balances inflation
    # regimes across the two samples (fixing the chronological-split problem)
    # while preserving the consecutive structure needed for the Nickell scaling.
    # γ_SPJ = 2·γ_full − ½·(γ_A + γ_B) per iteration.
    # Final estimate: mean across iterations; SE: SD across iterations.

    df_halves <- df_bin %>%
      arrange(a0010, a0030) %>%
      group_by(a0010) %>%
      mutate(half = ifelse(row_number() <= floor(n() / 2), 1L, 2L)) %>%
      ungroup() %>%
      group_by(a0010, half) %>%
      mutate(
        exp_infl_dm_h     = exp_infl     - mean(exp_infl,     na.rm = TRUE),
        lag_exp_infl_dm_h = lag_exp_infl - mean(lag_exp_infl, na.rm = TRUE),
        FE_tm1_dm_h       = FE_tm1       - mean(FE_tm1,       na.rm = TRUE)
      ) %>%
      ungroup() %>%
      filter(!is.na(exp_infl_dm_h) & !is.na(lag_exp_infl_dm_h) & !is.na(FE_tm1_dm_h))

    if (nrow(df_halves) < 10) next

    indivs   <- unique(df_halves$a0010)
    n_iter   <- 200L
    spj_iter <- numeric(n_iter)

    for (k in seq_len(n_iter)) {
      # per-individual coin flip: 0 → early=A/late=B, 1 → early=B/late=A
      flip <- data.frame(
        a0010  = indivs,
        flip_k = sample(0L:1L, length(indivs), replace = TRUE)
      )
      df_iter <- df_halves %>%
        left_join(flip, by = "a0010") %>%
        mutate(sample_k = ifelse(flip_k == 0L, half, 3L - half))

      df_sA <- df_iter %>% filter(sample_k == 1L)
      df_sB <- df_iter %>% filter(sample_k == 2L)
      if (nrow(df_sA) < 5 || nrow(df_sB) < 5) next

      b_A <- coef(lm(exp_infl_dm_h ~ 0 + lag_exp_infl_dm_h + FE_tm1_dm_h, data = df_sA))
      b_B <- coef(lm(exp_infl_dm_h ~ 0 + lag_exp_infl_dm_h + FE_tm1_dm_h, data = df_sB))
      g_A <- b_A["FE_tm1_dm_h"] / b_A["lag_exp_infl_dm_h"]
      g_B <- b_B["FE_tm1_dm_h"] / b_B["lag_exp_infl_dm_h"]

      spj_iter[k] <- 2 * g_full - 0.5 * (g_A + g_B)
    }

    g_spj  <- mean(spj_iter, na.rm = TRUE)
    se_spj <- sd(spj_iter,   na.rm = TRUE)

    results <- rbind(results, data.frame(
      bin_label = bin_labels[i], estimator = "SPJ",
      gamma = g_spj, se_gamma = se_spj,
      n_obs = nrow(df_full), n_ind = n_ind
    ))
  }

  results$bin_label <- factor(results$bin_label, levels = bin_labels)
  results$estimator <- factor(results$estimator, levels = c("within", "SPJ"))

  p <- results %>%
    ggplot(aes(x = bin_label, y = gamma,
               colour = estimator, shape = estimator, group = estimator)) +
    geom_errorbar(
      aes(ymin = gamma - 1.96 * se_gamma, ymax = gamma + 1.96 * se_gamma),
      width = 0.2, linewidth = 0.7,
      position = position_dodge(width = 0.4)
    ) +
    geom_point(size = 2.5, position = position_dodge(width = 0.4)) +
    scale_colour_manual(values = c(within = "#006FB4", SPJ = "#D95F02")) +
    scale_shape_manual(values  = c(within = 16,        SPJ = 17)) +
    coord_cartesian(ylim = c(0, 1.5)) +
    labs(x = "complete obs window", y = "attention", colour = NULL, shape = NULL) +
    theme_minimal(base_family = "LM Roman") +
    theme(
      legend.position      = c(0.97, 0.97),
      legend.justification = c("right", "top"),
      legend.background    = element_rect(fill = "white", colour = NA),
      axis.title = element_text(size = 14),
      axis.text  = element_text(size = 12)
    )

  ggsave(
    filename = file.path(output_path, "att_by_compl_obs_group_spj.png"),
    plot     = p,
    device   = "png",
    width    = 7,
    height   = 4,
    dpi      = 300
  )

  invisible(results)
}