make_desc_stats_tex_table <- function(total_summary_table, est_stats_table, file = NULL) {

  # Drop the initial NA row — group headers handled by pack_rows
  tab <- total_summary_table[-1, ]
  cn <- colnames(tab)
  tab[cn] <- lapply(tab[cn], function(x) ifelse(is.na(x), "", x))

  splits           <- unique(est_stats_table$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income Quintile", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(est_stats_table$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(est_stats_table$split == s)))

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = "descriptive_stats_for_estimation",
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = "Descriptive Stats for Estimation Bias",
    linesep   = c("", "", "", "", ""),
    col.names = c("",
                  "$\\sigma_{\\pi}^2+\\sigma_{\\xi}^2$", "$\\sigma_{FE}^2+\\sigma_{\\xi}^2$",
                  "$c - \\sigma_{\\xi}^2$", "$\\Delta$",
                  "", "0.5", "1", "2", "2.5", "5", "10", "20",
                  "", "$\\hat{\\sigma}_{\\xi}^2$", "$\\hat{\\sigma}_{\\pi}^2$",
                  "$\\hat{\\sigma}_{FE}^2$", "$\\hat{c}$"),
    align     = c(rep("c", length(cn)))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "Observable Moments" = 4, " " = 1,
        "Rounding Propensities" = 7, " " = 1,
        "Inferred True Moments" = 4),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::footnote(
      general       = "\\\\textit{Note:} ",
      general_title = "",
      escape        = FALSE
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

  k <- gsub("(\\\\begin\\{tabular\\})", "\\\\begin{adjustbox}{center}\n\\1", k)
  k <- gsub("(\\\\end\\{tabular\\})",   "\\1\n\\\\end{adjustbox}",           k)

  if (!is.null(file)) cat(k, file = file)
  invisible(k)
}


make_main_tex_table <- function(est_stats_table, digits_coef = 3, file = NULL) {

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
    gamma_const        = mapply(make_coef, est_stats_table$gamma_const,      est_stats_table$se_gamma_const),
    p_gamma_const      = ifelse(est_stats_table$is_first, fmt_p(est_stats_table$p_gamma_const), ""),
    gamma_true_const   = mapply(make_coef, est_stats_table$gamma_true_const, est_stats_table$se_gamma_true_const),
    p_gamma_true_const = ifelse(est_stats_table$is_first, fmt_p(est_stats_table$p_gamma_true_const), ""),
    gamma_wrch         = mapply(make_coef, est_stats_table$gamma_wrch,       est_stats_table$se_gamma_wrch),
    p_gamma_wrch       = ifelse(est_stats_table$is_first, fmt_p(est_stats_table$p_gamma_wrch),  ""),
    slope_wrch         = mapply(make_coef, est_stats_table$slope_wrch,       est_stats_table$se_slope_wrch),
    p_slope_wrch       = ifelse(est_stats_table$is_first, fmt_p(est_stats_table$p_slope_wrch),  ""),
    n                  = fmt_int(est_stats_table$n),
    individuals        = fmt_int(est_stats_table$individuals),
    stringsAsFactors   = FALSE
  )
  rownames(tab) <- est_stats_table$label

  ########################################################
  # kable
  ########################################################

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = "estimation_results",
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = "Attention Estimates by Demographic Group",
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\gamma$", "p-value", "$\\gamma^*$", "p-value",
      "$\\gamma$", "p-value", "$\\text{slope}$", "p-value",
      "$n$", "ind."
    ),
    align = c(rep("c", 10))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "baseline" = 2, "bias-corrected" = 2, "linear attention" = 4, " " = 2),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::footnote(
      general       = "\\\\textit{Note:} ",
      general_title = "",
      escape        = FALSE
    )

  ########################################################
  # group headers + spacing between split blocks
  ########################################################

  splits           <- unique(est_stats_table$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income Quintile", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(est_stats_table$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(est_stats_table$split == s)))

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

  k <- gsub("(\\\\begin\\{tabular\\})", "\\\\begin{adjustbox}{center}\n\\1", k)
  k <- gsub("(\\\\end\\{tabular\\})",   "\\1\n\\\\end{adjustbox}",           k)

  if (!is.null(file)) cat(k, file = file)

  invisible(k)
}


make_ordinal_tex_table <- function(ord_stats_table, digits_coef = 3, file = NULL) {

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
    ifelse(is.na(x), "", sprintf(paste0("%.", digits_coef, "f"), x))
  }

  fmt_int <- function(x) {
    ifelse(is.na(x), "", formatC(x, format = "f", big.mark = ",", digits = 0))
  }

  tab <- data.frame(
    beta  = mapply(make_coef, ord_stats_table$beta, ord_stats_table$se_beta),
    ame_1 = fmt_ame(ord_stats_table$ame_1),
    ame_2 = fmt_ame(ord_stats_table$ame_2),
    ame_3 = fmt_ame(ord_stats_table$ame_3),
    ame_4 = fmt_ame(ord_stats_table$ame_4),
    ame_5 = fmt_ame(ord_stats_table$ame_5),
    n     = fmt_int(ord_stats_table$n),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- ord_stats_table$label

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = "self_reported_attention",
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = "Self-Reported Inflation Attention by Demographic Group (Ordered Logit)",
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\beta$",
      "$\\Delta P(Y=1)$", "$\\Delta P(Y=2)$", "$\\Delta P(Y=3)$",
      "$\\Delta P(Y=4)$", "$\\Delta P(Y=5)$",
      "$n$"
    ),
    align = c(rep("c", 7))
  ) |>
    kableExtra::add_header_above(
      c(" " = 1, "Coeff." = 1, "Avg. Marginal Effects vs. Reference" = 5, "Obs." = 1),
      escape = FALSE
    ) |>
    kableExtra::kable_styling(latex_options = "hold_position") |>
    kableExtra::footnote(
      general       = "\\\\textit{Note:} ",
      general_title = "",
      escape        = FALSE
    )

  splits           <- unique(ord_stats_table$split)
  split_labels_map <- c(gender = "Gender", age = "Age",
                        quint  = "Income Quintile", educ = "Education")

  first_rows <- sapply(splits, function(s) min(which(ord_stats_table$split == s)))
  last_rows  <- sapply(splits, function(s) max(which(ord_stats_table$split == s)))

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

  k <- gsub("(\\\\begin\\{tabular\\})", "\\\\begin{adjustbox}{center}\n\\1", k)
  k <- gsub("(\\\\end\\{tabular\\})",   "\\1\n\\\\end{adjustbox}",           k)

  if (!is.null(file)) cat(k, file = file)
  invisible(k)
}
