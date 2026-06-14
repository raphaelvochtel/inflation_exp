
make_revealed_attention_tex_table <- function(
  results,
  instrument  = "iv9",
  caption     = NULL,
  label       = NULL,
  file        = NULL,
  digits_coef = 3
) {
  # Produces one table per instrument ("iv6" or "iv9").
  # Columns: gamma, rho, sigma_pi^2, lambda_tilde, n, individuals.
  # Each quantity gets a p-val column (Wald equality test, shown in first row of each split).

  if (is.null(label))   label   <- paste0("revealed_attention_", instrument)
  inst_tex   <- if (instrument == "iv9") "$E_{t-9}$" else "$E_{t-6}$"
  inst_note  <- if (instrument == "iv9") "ME-free (Nickell-consistent)" else "ME-biased"

  make_coef <- function(beta, se) {
    if (is.na(beta) || is.na(se)) return("")
    tval  <- abs(beta / se)
    stars <- ifelse(tval > 2.58, "***",
               ifelse(tval > 1.96, "**",
                 ifelse(tval > 1.64, "*", "")))
    paste0("\\makecell{",
           sprintf(paste0("%.", digits_coef, "f"), beta), stars,
           " \\\\ (", sprintf(paste0("%.", digits_coef, "f"), se), ")}")
  }

  fmt_p   <- function(x) ifelse(is.na(x), "", ifelse(x < 0.001, "$<$0.001", sprintf("%.3f", x)))
  fmt_int <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", big.mark = ",", digits = 0))

  # Column selectors based on instrument
  g_col  <- paste0("gamma_",    instrument)
  sg_col <- paste0("se_",       instrument)
  pg_col <- paste0("p_gamma_",  instrument)
  r_col  <- paste0("rho_",      instrument)
  sr_col <- paste0("se_rho_",   instrument)
  pr_col <- paste0("p_rho_",    instrument)
  l_col  <- paste0("lambda_",   instrument)
  sl_col <- paste0("se_lambda_",instrument)
  pl_col <- paste0("p_lambda_", instrument)

  tab <- data.frame(
    gamma    = mapply(make_coef, results[[g_col]],  results[[sg_col]]),
    p_gamma  = ifelse(results$is_first, fmt_p(results[[pg_col]]),       ""),
    rho      = mapply(make_coef, results[[r_col]],  results[[sr_col]]),
    p_rho    = ifelse(results$is_first, fmt_p(results[[pr_col]]),       ""),
    sigma    = mapply(make_coef, results$sigma_pi_sq, results$se_sigma_pi_sq),
    p_sigma  = ifelse(results$is_first, fmt_p(results$p_sigma_pi_sq),   ""),
    lambda   = mapply(make_coef, results[[l_col]],  results[[sl_col]]),
    p_lambda = ifelse(results$is_first, fmt_p(results[[pl_col]]),       ""),
    n        = fmt_int(results$n),
    ind      = fmt_int(results$individuals),
    stringsAsFactors = FALSE
  )
  rownames(tab) <- results$label

  if (is.null(caption)) {
    caption <- paste0(
      "Revealed Attention, Perceived Persistence, and Information Costs --- AH-IV (",
      inst_tex, " instrument)"
    )
  }

  header_vec        <- c(1L, 8L, 2L)
  names(header_vec) <- c(" ", paste0("AH-IV (", inst_tex, " instrument)"), " ")

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    label     = label,
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = caption,
    linesep   = c("", "", "", "", ""),
    col.names = c(
      "$\\hat{\\gamma}$",         "p-val",
      "$\\hat{\\rho}_\\pi$",      "p-val",
      "$\\hat{\\sigma}_\\pi^2$",  "p-val",
      "$\\hat{\\tilde{\\lambda}}$","p-val",
      "$n$", "ind."
    ),
    align = rep("c", 10)
  ) |>
    kableExtra::add_header_above(header_vec, escape = FALSE) |>
    kableExtra::kable_styling(latex_options = "hold_position", font_size = 8) |>
    kableExtra::column_spec(1, width = "2.2cm") |>
    kableExtra::footnote(
      general = paste0(
        "\\\\textit{Note:} All estimates use the AH-IV estimator with ", inst_tex, " instrument (",
        inst_note, "). Individual fixed effects removed by first-differencing.",
        " $\\\\hat{\\\\gamma} = \\\\hat{c}_2/(\\\\hat{c}_1+\\\\hat{c}_2)$ is the Kalman attention parameter.",
        " $\\\\hat{\\\\rho}_\\\\pi = \\\\hat{c}_1+\\\\hat{c}_2$ is perceived inflation persistence.",
        " $\\\\hat{\\\\sigma}_\\\\pi^2$ is the CP-weighted group-average predictive variance of inflation",
        " estimated from respondents' probabilistic bin distributions (C1150/C1152, converted to qoq scale).",
        " $\\\\hat{\\\\tilde{\\\\lambda}} = 2\\\\hat{c}_1(\\\\hat{c}_1+\\\\hat{c}_2)\\\\hat{\\\\sigma}_\\\\pi^2$",
        " is the implied structural information cost (Pfäuti 2023, Lemma 1).",
        " \\\\textit{p-val}: Wald test of equality across groups within each split",
        " ($H_0$: all groups equal; $\\\\chi^2$, cluster-robust VCV).",
        " For $\\\\hat{\\\\sigma}_\\\\pi^2$: F-test from weighted linear model.",
        " For $\\\\hat{\\\\tilde{\\\\lambda}}$: Wald test treating $\\\\hat{\\\\sigma}_\\\\pi^2$ as a plug-in constant.",
        " CP-reweighted sample. Standard errors clustered at the individual level (delta method for derived quantities).",
        " * $p<0.10$, ** $p<0.05$, *** $p<0.01$."
      ),
      general_title  = "",
      escape         = FALSE,
      threeparttable = TRUE
    )

  # Group rows by split
  splits_all       <- unique(results$split)
  split_labels_map <- c(gender = "Gender", age = "Age", quint = "Income", educ = "Education")

  pop_rows <- which(results$split == "population")
  if (length(pop_rows) > 0) {
    k <- k |> kableExtra::pack_rows("Population", min(pop_rows), max(pop_rows),
                                    bold = TRUE, latex_gap_space = "0.4em")
  }

  dem_splits <- splits_all[splits_all != "population"]
  for (s in dem_splits) {
    rows <- which(results$split == s)
    lbl  <- if (s %in% names(split_labels_map)) split_labels_map[[s]] else s
    k <- k |> kableExtra::pack_rows(lbl, min(rows), max(rows),
                                    bold = TRUE, latex_gap_space = "0.4em")
  }

  # Wrap in adjustbox
  k <- gsub("(\\\\begin\\{threeparttable\\})",
            "\\\\begin{adjustbox}{width=\\\\linewidth,center}\n\\1", k)
  k <- gsub("(\\\\end\\{threeparttable\\})",
            "\\1\n\\\\end{adjustbox}", k)

  if (!is.null(file)) cat(k, file = file)
  invisible(k)
}
