# Integrated threshold testing — removed from main pipeline on 2026-06-14.
# To re-integrate:
#   1. Paste conduct_threshold_att() into hf_Conduct_Analysis.R
#   2. Paste make_threshold_att_tex_table() into hf_Make_Tex_Table.R
#   3. Add the EA_analysis.R snippets (accumulator init, split-loop call, table write)
#      as indicated by the comments below.
#
# Model: 1 threshold on infl_tm1 (qoq), constant attention per regime.
# Estimation: AH-IV with E_tm9 instrument, regime-specific coefficients.
# Threshold selection: SSR-minimising grid search (qoq grid, threshold reported in yoy).
# No Monte Carlo / bootstrap validity tests.


# ==============================================================================
# hf_Conduct_Analysis.R — add this function at the end
# ==============================================================================

conduct_threshold_att <- function(split, split_labels, data,
                                   pi_grid   = seq(-2, 4, by = 0.1),
                                   min_share = 0.2) {
  splits <- seq_along(split_labels)
  N      <- length(split_labels)

  df_est <- data %>%
    filter(!is.na(wb_wgt), !is.na(E_tm9),
           !is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(infl_tm1))

  threshold  <- setNames(rep(NA_real_, N), split_labels)
  gamma_low  <- setNames(rep(NA_real_, N), split_labels)
  se_low     <- setNames(rep(NA_real_, N), split_labels)
  gamma_high <- setNames(rep(NA_real_, N), split_labels)
  se_high    <- setNames(rep(NA_real_, N), split_labels)
  n_obs_vec  <- setNames(rep(0L,       N), split_labels)
  n_ind_vec  <- setNames(rep(0L,       N), split_labels)

  for (i in splits) {
    lbl  <- split_labels[i]
    df_g <- df_est %>% filter(!!sym(paste0(split, "_var")) == i)

    n_obs_vec[lbl] <- nrow(df_g)
    n_ind_vec[lbl] <- n_distinct(df_g$a0010)

    if (nrow(df_g) < 20L) next

    best_ssr <- Inf
    best_pi  <- NA_real_

    for (pi in pi_grid) {
      r1 <- mean(df_g$infl_tm1 <  pi, na.rm = TRUE)
      r2 <- mean(df_g$infl_tm1 >= pi, na.rm = TRUE)
      if (r1 < min_share || r2 < min_share) next

      df_ext <- df_g %>%
        mutate(
          reg1         = as.integer(infl_tm1 <  pi),
          reg2         = as.integer(infl_tm1 >= pi),
          reg1_d_E_tm3 = reg1 * d_E_tm3,
          reg2_d_E_tm3 = reg2 * d_E_tm3,
          reg1_d_infl  = reg1 * d_infl_tm1,
          reg2_d_infl  = reg2 * d_infl_tm1,
          reg1_E_tm9   = reg1 * E_tm9,
          reg2_E_tm9   = reg2 * E_tm9
        )

      m <- tryCatch(
        feols(d_E_t ~ 0 + reg1_d_infl + reg2_d_infl |
                reg1_d_E_tm3 + reg2_d_E_tm3 ~ reg1_E_tm9 + reg2_E_tm9,
              data = df_ext, weights = ~wb_wgt, cluster = ~a0010,
              warn = FALSE, notes = FALSE),
        error = function(e) NULL
      )
      if (is.null(m)) next

      ssr <- sum(residuals(m)^2)
      if (is.finite(ssr) && ssr < best_ssr) {
        best_ssr <- ssr
        best_pi  <- pi
      }
    }

    if (is.na(best_pi)) next

    df_opt <- df_g %>%
      mutate(
        reg1         = as.integer(infl_tm1 <  best_pi),
        reg2         = as.integer(infl_tm1 >= best_pi),
        reg1_d_E_tm3 = reg1 * d_E_tm3,
        reg2_d_E_tm3 = reg2 * d_E_tm3,
        reg1_d_infl  = reg1 * d_infl_tm1,
        reg2_d_infl  = reg2 * d_infl_tm1,
        reg1_E_tm9   = reg1 * E_tm9,
        reg2_E_tm9   = reg2 * E_tm9
      )

    m_opt <- tryCatch(
      feols(d_E_t ~ 0 + reg1_d_infl + reg2_d_infl |
              reg1_d_E_tm3 + reg2_d_E_tm3 ~ reg1_E_tm9 + reg2_E_tm9,
            data = df_opt, weights = ~wb_wgt, cluster = ~a0010,
            warn = FALSE, notes = FALSE),
      error = function(e) NULL
    )
    if (is.null(m_opt)) next

    cn <- c("fit_reg1_d_E_tm3", "reg1_d_infl", "fit_reg2_d_E_tm3", "reg2_d_infl")
    b  <- coef(m_opt)[cn]
    V  <- vcov(m_opt)[cn, cn]

    c1l <- b["fit_reg1_d_E_tm3"]; c2l <- b["reg1_d_infl"]
    c1h <- b["fit_reg2_d_E_tm3"]; c2h <- b["reg2_d_infl"]

    threshold[lbl]  <- ((1 + best_pi / 100)^4 - 1) * 100  # convert qoq -> yoy for reporting
    gamma_low[lbl]  <- as.numeric(c2l / (c1l + c2l))
    gamma_high[lbl] <- as.numeric(c2h / (c1h + c2h))

    gl <- c(-c2l/(c1l+c2l)^2, c1l/(c1l+c2l)^2, 0, 0); names(gl) <- cn
    gh <- c(0, 0, -c2h/(c1h+c2h)^2, c1h/(c1h+c2h)^2); names(gh) <- cn

    se_low[lbl]  <- as.numeric(sqrt(t(gl) %*% V %*% gl))
    se_high[lbl] <- as.numeric(sqrt(t(gh) %*% V %*% gh))
  }

  list(threshold = threshold, gamma_low = gamma_low, se_low = se_low,
       gamma_high = gamma_high, se_high = se_high,
       n_obs = n_obs_vec, n_ind = n_ind_vec)
}


# ==============================================================================
# hf_Make_Tex_Table.R — add this function at the end
# NOTE: do NOT apply column_spec(width) to makecell columns (2-3) — kableExtra
#       strips the closing } when width is set on a makecell column.
# ==============================================================================

make_threshold_att_tex_table <- function(threshold_att, digits_coef = 3,
                                          caption = "Revealed Attention: Threshold Model",
                                          label   = NULL,
                                          file    = NULL) {
  if (is.null(label)) label <- "threshold_attention"

  make_coef <- function(beta, se) {
    if (is.na(beta) || is.na(se)) return("")
    tval  <- abs(beta / se)
    stars <- ifelse(tval > 2.58, "***",
               ifelse(tval > 1.96, "**",
                 ifelse(tval > 1.64, "*", "")))
    paste0(
      "\\makecell{",
      sprintf(paste0("%.", digits_coef, "f"), beta), stars,
      " \\\\ (",
      sprintf(paste0("%.", digits_coef, "f"), se),
      ")}"
    )
  }

  fmt_thresh <- function(x) ifelse(is.na(x), "", sprintf("%.2f", x))
  fmt_int    <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", big.mark = ",", digits = 0))

  tab <- data.frame(
    threshold  = fmt_thresh(threshold_att$threshold),
    gamma_low  = mapply(make_coef, threshold_att$gamma_low,  threshold_att$se_low),
    gamma_high = mapply(make_coef, threshold_att$gamma_high, threshold_att$se_high),
    n_obs      = fmt_int(threshold_att$n_obs),
    n_ind      = fmt_int(threshold_att$n_ind),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- threshold_att$label

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = caption,
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\hat{\\pi}^*$",
      "$\\gamma_{<}$",
      "$\\gamma_{\\geq}$",
      "$n$",
      "Ind."
    ),
    align = c(rep("c", 5))
  ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::column_spec(1,   width = "3cm") |>
    kableExtra::column_spec(4:5, width = "1.2cm") |>
    kableExtra::footnote(
      general = paste0(
        "\\\\textit{Note:} For each demographic group the SSR-minimising",
        " inflation threshold $\\\\hat{\\\\pi}^*$ is found by grid search",
        " over $\\\\pi^* \\\\in [-2\\\\%,\\, 4\\\\%]$ q-o-q (step: 0.1 pp); threshold reported in y-o-y \\\\%.",
        " At the optimal threshold an AH IV regression with regime-specific",
        " coefficients is estimated separately per group",
        " ($E_{t-9}$ instruments $\\\\Delta_3 E_{i,t-3}$ in both regimes).",
        " $\\\\gamma_{<}$ ($\\\\gamma_{\\\\geq}$) is the Kalman-gain attention",
        " estimate in the low (high) inflation regime.",
        " Threshold $\\\\hat{\\\\pi}^*$ reported in y-o-y \\\\%.",
        " Ceteris-paribus reweighting and individual-level clustering apply.",
        " Standard errors via the delta method.",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  splits           <- unique(threshold_att$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(threshold_att$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(threshold_att$split == s)))

  for (i in seq_along(splits)) {
    lbl <- if (splits[i] %in% names(split_labels_map)) split_labels_map[[splits[i]]] else splits[i]
    k <- k |> kableExtra::pack_rows(
      lbl,
      start_row       = first_rows[i],
      end_row         = last_rows[i],
      bold            = TRUE,
      latex_gap_space = "0.4em"
    )
  }

  k <- gsub("(\\\\begin\\{threeparttable\\})", "\\\\begin{adjustbox}{center}\n\\1", k)
  k <- gsub("(\\\\end\\{threeparttable\\})",   "\\1\n\\\\end{adjustbox}",           k)

  if (!is.null(file)) cat(k, file = file)
  invisible(k)
}


# ==============================================================================
# EA_analysis.R snippets — paste at the locations described
# ==============================================================================

# --- (A) Accumulator init: add alongside other data frame inits (~line 329) ---

threshold_att_all = data.frame(
  label=character(), split=character(), is_first=logical(),
  threshold=numeric(), gamma_low=numeric(), se_low=numeric(),
  gamma_high=numeric(), se_high=numeric(),
  n_obs=integer(), n_ind=integer(),
  stringsAsFactors=FALSE
)

# --- (B) Inside the split loop: add after the self_rep_att block (~line 686) ---

  #### Threshold attention (1 threshold, AH-IV with E_tm9, SSR grid search) ####
  threshold_att_res <- conduct_threshold_att(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    new_row <- data.frame(
      label      = lbl,
      split      = split,
      is_first   = (i == 1),
      threshold  = threshold_att_res$threshold[[lbl]],
      gamma_low  = threshold_att_res$gamma_low[[lbl]],
      se_low     = threshold_att_res$se_low[[lbl]],
      gamma_high = threshold_att_res$gamma_high[[lbl]],
      se_high    = threshold_att_res$se_high[[lbl]],
      n_obs      = threshold_att_res$n_obs[[lbl]],
      n_ind      = threshold_att_res$n_ind[[lbl]],
      stringsAsFactors = FALSE
    )
    threshold_att_all <- rbind(threshold_att_all, new_row)
  }

# --- (C) After the split loop: add with the other table writes (~line 805) ---

make_threshold_att_tex_table(
  threshold_att_all,
  file = file.path(base_output_path, "threshold_attention.tex")
)
