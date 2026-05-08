make_moment_ident_tex_table <- function(total_summary_table, rev_att, file = NULL) {

  tab <- total_summary_table
  cn <- colnames(tab)
  tab[cn] <- lapply(tab[cn], function(x) ifelse(is.na(x), "", x))

  # moment_ident has no population row, so exclude it before computing positions
  rev_att_splits   <- rev_att[rev_att$split != "population", ]
  splits           <- unique(rev_att_splits$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(rev_att_splits$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(rev_att_splits$split == s)))

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = "descriptive_stats_for_estimation",
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = "Descriptive Stats for Estimation Bias",
    linesep   = c("", "", "", "", ""),
    col.names = c("",
                  "$\\tilde{\\Sigma}_{11}$", "$\\tilde{\\Sigma}_{22}$",
                  "$\\tilde{\\Sigma}_{12}$", "$\\Delta$",
                  "", "0.5", "1", "2", "2.5", "5", "10", "20",
                  "", "$\\hat{\\sigma}_{\\xi}^2$", "$\\hat{\\sigma}_{\\pi}^2$",
                  "$\\hat{\\sigma}_{FE}^2$", "$\\hat{c}$"),
    align     = c(rep("c", length(cn)))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "Observable Moments" = 4, " " = 1,
        "Corrected Rounding Propensities" = 7, " " = 1,
        "Inferred True Moments" = 4),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::column_spec(1,     width = "3cm") |>
    kableExtra::column_spec(2:5,   width = "0.9cm") |>
    kableExtra::column_spec(15:18, width = "0.9cm") |>
    kableExtra::footnote(
      general          = "\\\\textit{Note:} $\\\\tilde{\\\\Sigma}_{11} = \\\\sigma_{\\\\pi}^2 + \\\\sigma_{\\\\xi}^2$, $\\\\tilde{\\\\Sigma}_{22} = \\\\sigma_{FE}^2 + \\\\sigma_{\\\\xi}^2$, $\\\\tilde{\\\\Sigma}_{12} = c - \\\\sigma_{\\\\xi}^2$.",
      general_title    = "",
      escape           = FALSE,
      threeparttable   = TRUE
    )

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


make_rev_att_tex_table <- function(rev_att, digits_coef = 3, file = NULL,
                                   caption  = "Revealed Attention Estimates by Demographic Group",
                                   label    = NULL,
                                   min_obs  = NULL) {
  if (is.null(label)) {
    label <- paste0("baseline_estimation_results",
                    if (!is.null(min_obs)) paste0("_", min_obs) else "")
  }

  ########################################################
  # helper: combine estimate + SE into \makecell
  ########################################################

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

  fmt_p <- function(x) {
    ifelse(is.na(x), "",
      ifelse(x < 0.001, "$<$0.001", sprintf("%.3f", x)))
  }

  fmt_int <- function(x) {
    ifelse(is.na(x), "",
           formatC(x, format = "f", big.mark = ",", digits = 0))
  }

  ########################################################
  # build display data frame
  ########################################################

  tab <- data.frame(
    gamma_const         = mapply(make_coef, rev_att$gamma_const,      rev_att$se_gamma_const),
    p_gamma_const       = ifelse(rev_att$is_first, fmt_p(rev_att$p_gamma_const), ""),
    p_trend_const       = ifelse(rev_att$is_first & rev_att$split != "gender",
                                  fmt_p(rev_att$p_trend_const), ""),
    gamma_true_const    = mapply(make_coef, rev_att$gamma_true_const, rev_att$se_gamma_true_const),
    p_gamma_true_const  = ifelse(rev_att$is_first, fmt_p(rev_att$p_gamma_true_const), ""),
    p_trend_true_const  = ifelse(rev_att$is_first & rev_att$split != "gender",
                                  fmt_p(rev_att$p_trend_true_const), ""),
    n                   = fmt_int(rev_att$n),
    individuals         = fmt_int(rev_att$individuals),
    stringsAsFactors    = FALSE
  )
  rownames(tab) <- rev_att$label

  ########################################################
  # kable
  ########################################################

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = caption,
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\gamma$",
      "p: all equal",
      "p: not linear",
      "$\\gamma^*$",
      "p: all equal",
      "p: not linear",
      "$n$", "ind."
    ),
    align = c(rep("c", 8))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "baseline" = 3, "bias-corrected" = 3, " " = 2),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::column_spec(1,          width = "3cm") |>
    kableExtra::column_spec(c(3,4,6,7), width = "1.3cm") |>
    kableExtra::footnote(
      general       = paste0(
        "\\\\textit{Note:} Kalman attention parameter $\\\\gamma$ estimated by",
        " individual fixed-effects OLS on ECB CES data",
        if (!is.null(min_obs)) paste0(
          " (outlier-filtered; minimum ", min_obs,
          " complete observations per individual)"
        ) else "",
        ". Each demographic split is estimated separately on a",
        " ceteris-paribus reweighted sample.",
        " $\\\\gamma^*$ corrects for upward measurement error bias from",
        " survey rounding.",
        " Standard errors clustered at the individual level.",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  ########################################################
  # group headers + spacing between split blocks
  ########################################################

  splits           <- unique(rev_att$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  # Population row (if present): add header before sorting out named splits
  pop_rows <- which(rev_att$split == "population")
  if (length(pop_rows) > 0) {
    k <- k |> kableExtra::pack_rows(
      "Population",
      start_row       = min(pop_rows),
      end_row         = max(pop_rows),
      bold            = TRUE,
      latex_gap_space = "0.4em"
    )
  }

  splits <- splits[splits != "population"]
  first_rows <- sapply(splits, function(s) min(which(rev_att$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(rev_att$split == s)))

  for (i in seq_along(splits)) {
    lbl <- if (splits[i] %in% names(split_labels_map)) {
      split_labels_map[[splits[i]]]
    } else {
      splits[i]
    }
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


make_self_rep_att_tex_table <- function(self_rep_att, digits_coef = 3,
                                        file = NULL, label = NULL,
                                        min_obs = NULL) {
  if (is.null(label)) {
    label <- paste0("self_reported_attention",
                    if (!is.null(min_obs)) paste0("_", min_obs) else "")
  }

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

  fmt_ame <- function(x) {
    ifelse(is.na(x), "", sprintf("%.1f", x * 100))
  }

  fmt_int <- function(x) {
    ifelse(is.na(x), "", formatC(x, format = "f", big.mark = ",", digits = 0))
  }

  tab <- data.frame(
    beta  = mapply(make_coef, self_rep_att$beta, self_rep_att$se_beta),
    ame_1 = fmt_ame(self_rep_att$ame_1),
    ame_2 = fmt_ame(self_rep_att$ame_2),
    ame_3 = fmt_ame(self_rep_att$ame_3),
    ame_4 = fmt_ame(self_rep_att$ame_4),
    ame_5 = fmt_ame(self_rep_att$ame_5),
    n     = fmt_int(self_rep_att$n),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- self_rep_att$label

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = "Self-Reported Inflation Attention by Demographic Group (Ordered Logit)",
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\beta$",
      "1", "2", "3", "4", "5",
      "$n$"
    ),
    align = c(rep("c", 7))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "Coeff." = 1, "$\\\\Delta P(Y=y)$ vs. Reference (in \\\\%)" = 5, "Obs." = 1),
      escape = FALSE
    ) |>
    kableExtra::column_spec(1,   width = "3cm") |>
    kableExtra::column_spec(3:7, width = "1.0cm") |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::footnote(
      general       = paste0(
        "\\\\textit{Note:} Ordered logit of self-assessed inflation attention",
        " (ECB CES topical module, scale 1--5, August 2023, 2024, and 2025)",
        " on group indicators.",
        " Average marginal effects are in percentage points relative to the",
        " reference category.",
        " Each demographic split is estimated separately on a",
        " ceteris-paribus reweighted sample.",
        " Standard errors clustered at the individual level.",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  splits           <- unique(self_rep_att$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(self_rep_att$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(self_rep_att$split == s)))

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


make_dropped_bins_tex_table <- function(dropped_bins_list, file = NULL) {

  split_titles <- c(
    gender = "Dropped Bins: Gender Split",
    age    = "Dropped Bins: Age Split",
    quint  = "Dropped Bins: Income Split",
    educ   = "Dropped Bins: Education Split"
  )

  all_output <- character(0)

  for (split in names(dropped_bins_list)) {

    df_split   <- dropped_bins_list[[split]]
    n_cov      <- 3L
    n_all      <- ncol(df_split)
    n_grp      <- n_all - n_cov - 1L  # group count cols (excl. Total)
    n_data_rows <- nrow(df_split)

    # format count columns as integer strings
    tab <- df_split
    tab[, (n_cov + 1L):n_all] <- lapply(
      tab[, (n_cov + 1L):n_all, drop = FALSE],
      function(x) as.character(as.integer(x))
    )

    # total row
    col_totals <- colSums(
      df_split[, (n_cov + 1L):n_all, drop = FALSE], na.rm = TRUE
    )
    total_row <- c(
      rep("", n_cov - 1L), "\\textit{Total}",
      as.character(as.integer(col_totals))
    )
    tab <- rbind(tab, setNames(as.list(total_row), colnames(tab)))

    k <- kableExtra::kbl(
      tab,
      format    = "latex",
      label     = paste0("dropped_bins_", split),
      booktabs  = TRUE,
      escape    = FALSE,
      caption   = split_titles[[split]],
      linesep   = "",
      align     = c(rep("l", n_cov), rep("c", n_grp + 1L)),
      row.names = FALSE
    ) |>
      kableExtra::add_header_above(
        c(" " = n_cov, "Individuals" = n_grp, " " = 1L),
        escape = FALSE
      ) |>
      kableExtra::kable_styling(latex_options = "hold_position") |>
      kableExtra::row_spec(n_data_rows,
                           extra_latex_after = "\\midrule")

    all_output <- c(all_output, k)
  }

  out <- paste(all_output, collapse = "\n\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}


make_rev_att_fe_comp_tex_table <- function(rev_att_fe_comp, digits_coef = 3,
                                            caption    = "Revealed Attention: Fixed Effects Comparison",
                                            label      = NULL,
                                            min_obs    = NULL,
                                            country_fe = FALSE,
                                            file       = NULL) {
  if (is.null(label)) {
    label <- paste0("fe_comparison",
                    if (!is.null(min_obs)) paste0("_", min_obs) else "")
  }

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

  fmt_p <- function(x) {
    ifelse(is.na(x), "",
      ifelse(x < 0.001, "$<$0.001", sprintf("%.3f", x)))
  }

  fmt_int <- function(x) {
    ifelse(is.na(x), "",
           formatC(x, format = "f", big.mark = ",", digits = 0))
  }

  tab <- data.frame(
    gamma_cs    = mapply(make_coef, rev_att_fe_comp$gamma_cs,  rev_att_fe_comp$se_gamma_cs),
    p_cs        = ifelse(rev_att_fe_comp$is_first, fmt_p(rev_att_fe_comp$p_gamma_cs),  ""),
    gamma_gfe   = mapply(make_coef, rev_att_fe_comp$gamma_gfe, rev_att_fe_comp$se_gamma_gfe),
    p_gfe       = ifelse(rev_att_fe_comp$is_first, fmt_p(rev_att_fe_comp$p_gamma_gfe), ""),
    gamma_ife   = mapply(make_coef, rev_att_fe_comp$gamma_ife, rev_att_fe_comp$se_gamma_ife),
    p_ife       = ifelse(rev_att_fe_comp$is_first, fmt_p(rev_att_fe_comp$p_gamma_ife), ""),
    n           = fmt_int(rev_att_fe_comp$n),
    individuals = fmt_int(rev_att_fe_comp$individuals),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- rev_att_fe_comp$label

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = caption,
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\gamma$", "p: all equal",
      "$\\gamma$", "p: all equal",
      "$\\gamma$", "p: all equal",
      "$n$", "ind."
    ),
    align = c(rep("c", 8))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "Cross Section" = 2, "Group FE" = 2, "Individual FE" = 2, " " = 2),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::column_spec(1,        width = "3cm") |>
    kableExtra::column_spec(c(3,5,7), width = "1.2cm") |>
    kableExtra::footnote(
      general       = paste0(
        "\\\\textit{Note:} Kalman attention parameter $\\\\gamma$ estimated",
        " under three fixed-effects specifications on the same ECB CES",
        " estimation sample",
        if (!is.null(min_obs)) paste0(
          " (outlier-filtered; minimum ", min_obs,
          " complete observations per individual)"
        ) else "",
        ".",
        if (country_fe) paste0(
          " The Cross Section and Group FE specifications additionally",
          " control for country fixed effects."
        ) else "",
        " \\\\textit{Cross Section:} pooled OLS (no group or individual",
        " fixed effects).",
        " \\\\textit{Group FE:} group-level fixed effects.",
        " \\\\textit{Individual FE:} individual-level fixed effects.",
        " Each demographic split is estimated separately.",
        " Standard errors clustered at the individual level.",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  splits           <- unique(rev_att_fe_comp$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  pop_rows <- which(rev_att_fe_comp$split == "population")
  if (length(pop_rows) > 0) {
    k <- k |> kableExtra::pack_rows(
      "Population",
      start_row       = min(pop_rows),
      end_row         = max(pop_rows),
      bold            = TRUE,
      latex_gap_space = "0.4em"
    )
  }

  splits <- splits[splits != "population"]
  first_rows <- sapply(splits, function(s) min(which(rev_att_fe_comp$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(rev_att_fe_comp$split == s)))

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


make_rev_att_5y_tex_table <- function(rev_att_5y, digits_coef = 3,
                                       caption = "Revealed Attention: Individual FE vs.\\ 5-Year Expectation as Intercept",
                                       label   = NULL,
                                       min_obs = NULL,
                                       file    = NULL) {
  if (is.null(label)) {
    label <- paste0("intercept_5y_robustness",
                    if (!is.null(min_obs)) paste0("_", min_obs) else "")
  }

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

  fmt_p <- function(x) {
    ifelse(is.na(x), "",
      ifelse(x < 0.001, "$<$0.001", sprintf("%.3f", x)))
  }

  fmt_int <- function(x) {
    ifelse(is.na(x), "",
           formatC(x, format = "f", big.mark = ",", digits = 0))
  }

  tab <- data.frame(
    gamma_ife     = mapply(make_coef, rev_att_5y$gamma_ife,     rev_att_5y$se_ife),
    p_ife         = ifelse(rev_att_5y$is_first, fmt_p(rev_att_5y$p_ife),    ""),
    n_ife         = fmt_int(rev_att_5y$n_ife),
    gamma_5y_fe   = mapply(make_coef, rev_att_5y$gamma_5y_fe,   rev_att_5y$se_5y_fe),
    p_5y_fe       = ifelse(rev_att_5y$is_first, fmt_p(rev_att_5y$p_5y_fe),  ""),
    n_5y_fe       = fmt_int(rev_att_5y$n_5y_fe),
    gamma_5y_full = mapply(make_coef, rev_att_5y$gamma_5y_full, rev_att_5y$se_5y_full),
    p_5y_full     = ifelse(rev_att_5y$is_first, fmt_p(rev_att_5y$p_5y_full),""),
    n_5y_full     = fmt_int(rev_att_5y$n_5y_full),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- rev_att_5y$label

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = caption,
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\gamma$", "p: all equal", "$n$",
      "$\\gamma$", "p: all equal", "$n$",
      "$\\gamma$", "p: all equal", "$n$"
    ),
    align = c(rep("c", 9))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1,
        "Ind.~FE" = 3,
        "5y-Intercept (Ind.~FE sample)" = 3,
        "5y-Intercept (Full sample)" = 3),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::column_spec(1,        width = "3cm") |>
    kableExtra::column_spec(c(3,6,9), width = "1.2cm") |>
    kableExtra::footnote(
      general = paste0(
        "\\\\textit{Note:} Column (i) reports the baseline individual",
        " fixed-effects estimator (non-bias-corrected). Columns (ii) and (iii)",
        " replace individual fixed effects with the respondent's 5-year ahead",
        " inflation expectation (converted to q-o-q) as a ``flexible intercept''.",
        " Column (ii) uses the same restricted sample and weights as column~(i)",
        if (!is.null(min_obs)) paste0(
          " (minimum ", min_obs, " complete observations per individual)"
        ) else "",
        " but has fewer observations as the 5-year ahead inflation expectation",
        " question was only added in August 2022.",
        " Column (iii) uses the full pre-minimum-observations-filter sample and",
        " uses accordingly recomputed weights.",
        " Ceteris-paribus reweighting applies in all columns.",
        " Standard errors clustered at the individual level.",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  splits           <- unique(rev_att_5y$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(rev_att_5y$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(rev_att_5y$split == s)))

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