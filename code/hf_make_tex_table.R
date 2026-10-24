
make_desc_stats_tex_table <- function(
  data,
  caption      = NULL,
  label        = NULL,
  file         = NULL,
  splits_order = NULL,   # list(title, split_val) per panel; default = the four EA splits
  note_text    = NULL    # footnote; default = the EA (CES) wording
) {
  # Combined descriptive stats table (annual yoy throughout).
  # data cols: group_label, split,
  #   n_obs, n_ind (shared),
  #   mean_e, sd_e, q25_e, q50_e, q75_e, within_sd_exp  (point forecast),
  #   mean_mu_ann, mean_sd_ann, within_sd_bin             (probabilistic bin)
  # Layout: [label | N | Ind. | <Point Forecast x6> | <Prob. Bin x3>]

  if (is.null(caption)) {
    caption <- "Descriptive Statistics: 1-Year Ahead Inflation Expectations and Beliefs"
  }
  if (is.null(label)) label <- "desc_stats"

  nc    <- 12L
  fmt2  <- function(x) if (is.na(x)) "" else sprintf("%.2f", x)
  fmt_i <- function(x) {
    if (is.na(x)) "" else formatC(as.integer(x), format = "d", big.mark = ",")
  }

  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{2.5cm}",
    paste(rep("c", nc - 1L), collapse = "")
  )

  # N and Ind. intentionally outside both super-headers (cols 2-3 left blank in hdr1)
  hdr1 <- paste0(
    " &  & ",
    " & \\multicolumn{6}{c}{\\textbf{Point Forecast}}",
    " & \\multicolumn{3}{c}{\\textbf{Probabilistic Bin}} \\\\"
  )
  cmidrules <- "\\cmidrule(lr){4-9}\\cmidrule(lr){10-12}"
  hdr2 <- paste0(
    " & $N$ & Ind.",
    " & Mean & Std & Q25 & Q50 & Q75 & w/in-Std",
    " & $\\mu_\\pi$ & $\\sigma_\\pi$ & w/in-Std in $\\sigma_\\pi$ \\\\"
  )

  if (is.null(splits_order)) splits_order <- list(
    list(title = "Gender",    split_val = "Gender"),
    list(title = "Age",       split_val = "Age"),
    list(title = "Income",    split_val = "Income"),
    list(title = "Education", split_val = "Education")
  )

  panel_hdr <- function(title) {
    paste0("\\multicolumn{", nc, "}{l}{\\textit{", title, "}} \\\\[-0.1em]")
  }

  make_data_row <- function(r, indent = FALSE) {
    lbl <- if (indent) paste0("\\quad ", r$group_label) else r$group_label
    paste0(
      lbl,                    " & ",
      fmt_i(r$n_obs),         " & ",
      fmt_i(r$n_ind),         " & ",
      fmt2(r$mean_e),         " & ",
      fmt2(r$sd_e),           " & ",
      fmt2(r$q25_e),          " & ",
      fmt2(r$q50_e),          " & ",
      fmt2(r$q75_e),          " & ",
      fmt2(r$within_sd_exp),  " & ",
      fmt2(r$mean_mu_ann),    " & ",
      fmt2(r$mean_sd_ann),    " & ",
      fmt2(r$within_sd_bin),  " \\\\"
    )
  }

  lines_data <- character(0)

  pop_row <- data[data$split == "population", ]
  if (nrow(pop_row) == 1L) {
    lines_data <- c(lines_data, make_data_row(pop_row, indent = FALSE))
  }

  for (s in splits_order) {
    grp_rows <- data[data$split == s$split_val, ]
    if (nrow(grp_rows) == 0L) next
    lines_data <- c(lines_data, "\\addlinespace[0.5em]", panel_hdr(s$title))
    for (i in seq_len(nrow(grp_rows))) {
      lines_data <- c(lines_data, make_data_row(grp_rows[i, ], indent = TRUE))
    }
  }

  if (is.null(note_text)) note_text <- paste0(
    "\\textit{Note:} Filtered estimation sample.",
    " $N$: individual-wave observations; Ind.: distinct respondents.",
    " \\textit{Point Forecast}: 12-month-ahead inflation expectation (point forecast, C1120).",
    " Mean, Std, Q25, Q50, Q75: cross-sectional moments.",
    " w/in-Std: mean within-individual standard deviation in point forecasts across waves.",
    " \\textit{Probabilistic Bin}: computed from C1150 (waves 1--30) / C1152 (waves 31+).",
    " $\\mu_\\pi$: cross-sectional mean of individual bin-distribution means.",
    " $\\sigma_\\pi$: cross-sectional mean of individual bin-distribution standard deviations.",
    " w/in-Std in $\\sigma_\\pi$: mean of within-individual standard deviations of $\\sigma_\\pi$ across waves."
  )

  lines <- c(
    "\\begin{table}[h!]",
    "\\centering",
    paste0("\\caption{\\label{tab:", label, "}", caption, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{9}{11}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",
    lines_data,
    "\\bottomrule",
    "\\end{tabular}}",
    "\\vspace{0.5ex}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}


make_revealed_attention_tex_table <- function(
  results,
  instrument      = "iv9",
  sample_label    = "2020--2026",
  caption         = NULL,
  label           = NULL,
  file            = NULL,
  digits_coef     = 3,
  corner_label    = "",
  sigma_unchanged = FALSE,
  splits_info     = NULL   # list(name, title, groups) per split; default = the four EA splits
) {
  # Produces a table wrapped in \resizebox so it auto-scales to \linewidth.
  # Wrap the \input{} in \begin{landscape}...\end{landscape} in the main .tex.
  # Row blocks: (1) c1,c2,F,n,ind  (2) gamma,rho  (3) sigma  (4) lambda.

  if (is.null(label))   label   <- paste0("revealed_attention_", instrument)
  inst_tex  <- if (instrument == "iv9") "$\\pi_{i,t-7|t-9}$" else "$\\pi_{i,t-4|t-6}$"
  inst_note <- if (instrument == "iv9") "measurement error and Nickell-Bias robust" else "ME-biased"

  if (is.null(caption)) {
    caption <- paste0("Estimation Results (", sample_label, ")")
  }

  # ── formatting helpers ──────────────────────────────────────────────────────
  make_coef <- function(beta, se) {
    if (!length(beta) || !length(se) || is.na(beta) || is.na(se)) return("")
    paste0("\\makecell{",
           sprintf(paste0("%.", digits_coef, "f"), beta),
           " \\\\ (",
           sprintf(paste0("%.", digits_coef, "f"), se), ")}")
  }
  fmt_p <- function(x) {
    if (!length(x) || is.na(x)) return("")
    if (x < 0.001) "$<$0.001" else sprintf("%.3f", x)
  }
  fmt_int <- function(x) {
    if (!length(x) || is.na(x)) return("")
    formatC(as.integer(x), format = "d", big.mark = ",")
  }
  fmt_f <- function(x) {
    if (!length(x) || is.na(x)) return("")
    sprintf("%.1f", x)
  }

  # ── instrument-specific column selectors ────────────────────────────────────
  c1_col  <- paste0("c1_",        instrument)
  sc1_col <- paste0("se_c1_",     instrument)
  pc1_col <- paste0("p_c1_",      instrument)
  c2_col  <- paste0("c2_",        instrument)
  sc2_col <- paste0("se_c2_",     instrument)
  pc2_col <- paste0("p_c2_",      instrument)
  f_col   <- paste0("f_stat_",    instrument)
  g_col   <- paste0("gamma_",     instrument)
  sg_col  <- paste0("se_",        instrument)
  pg_col  <- paste0("p_gamma_",   instrument)
  r_col   <- paste0("rho_",       instrument)
  sr_col  <- paste0("se_rho_",    instrument)
  pr_col  <- paste0("p_rho_",     instrument)
  l_col   <- paste0("lambda_",    instrument)
  sl_col  <- paste0("se_lambda_", instrument)
  pl_col  <- paste0("p_lambda_",  instrument)

  # ── split definitions ────────────────────────────────────────────────────────
  if (is.null(splits_info)) splits_info <- list(
    list(name = "gender", title = "Gender",    groups = c("male", "female")),
    list(name = "age",    title = "Age",        groups = c("18-34", "35-49", "50-70", "71+")),
    list(name = "quint",  title = "Income",     groups = c("Q1", "Q2", "Q3", "Q4", "Q5")),
    list(name = "educ",   title = "Education",  groups = c("lower sec.", "higher sec.", "higher"))
  )

  spans     <- sapply(splits_info, function(s) length(s$groups) + 1L)
  col_start <- c(3L, 3L + cumsum(head(spans, -1L)))
  col_end   <- col_start + spans - 1L
  total_cols <- 1L + 1L + sum(spans)

  # ── row lookup ───────────────────────────────────────────────────────────────
  get_r <- function(lbl, split_name) {
    results[results$label == lbl & results$split == split_name, , drop = FALSE]
  }

  build_cells <- function(fn_pop, fn_grp, fn_pval) {
    cells <- fn_pop(get_r("combined", "population"))
    for (s in splits_info) {
      for (g in s$groups) cells <- c(cells, fn_grp(get_r(g, s$name)))
      cells <- c(cells, fn_pval(get_r(s$groups[1L], s$name)))
    }
    cells
  }

  make_row <- function(row_label, cells) {
    paste0(row_label, " & ", paste(cells, collapse = " & "), " \\\\")
  }

  # ── data rows ────────────────────────────────────────────────────────────────
  c1_row <- make_row(
    "$\\hat{c}_1$",
    build_cells(
      fn_pop  = function(r) make_coef(r[[c1_col]], r[[sc1_col]]),
      fn_grp  = function(r) make_coef(r[[c1_col]], r[[sc1_col]]),
      fn_pval = function(r) fmt_p(r[[pc1_col]])
    )
  )
  c2_row <- make_row(
    "$\\hat{c}_2$",
    build_cells(
      fn_pop  = function(r) make_coef(r[[c2_col]], r[[sc2_col]]),
      fn_grp  = function(r) make_coef(r[[c2_col]], r[[sc2_col]]),
      fn_pval = function(r) fmt_p(r[[pc2_col]])
    )
  )
  fstat_row <- make_row(
    "First-stage $F$",
    build_cells(
      fn_pop  = function(r) fmt_f(r[[f_col]]),
      fn_grp  = function(r) fmt_f(r[[f_col]]),
      fn_pval = function(r) ""
    )
  )
  n_row <- make_row(
    "$n$",
    build_cells(
      fn_pop  = function(r) fmt_int(r$n),
      fn_grp  = function(r) fmt_int(r$n),
      fn_pval = function(r) ""
    )
  )
  ind_row <- make_row(
    "Individuals",
    build_cells(
      fn_pop  = function(r) fmt_int(r$individuals),
      fn_grp  = function(r) fmt_int(r$individuals),
      fn_pval = function(r) ""
    )
  )
  gamma_row <- make_row(
    "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1{+}\\hat{c}_2)$",
    build_cells(
      fn_pop  = function(r) make_coef(r[[g_col]], r[[sg_col]]),
      fn_grp  = function(r) make_coef(r[[g_col]], r[[sg_col]]),
      fn_pval = function(r) fmt_p(r[[pg_col]])
    )
  )
  rho_row <- make_row(
    "$\\hat{\\rho}_\\pi = \\hat{c}_1{+}\\hat{c}_2$",
    build_cells(
      fn_pop  = function(r) make_coef(r[[r_col]], r[[sr_col]]),
      fn_grp  = function(r) make_coef(r[[r_col]], r[[sr_col]]),
      fn_pval = function(r) fmt_p(r[[pr_col]])
    )
  )
  sigma_row <- make_row(
    if (sigma_unchanged) "$\\hat{\\sigma}_\\pi^2$ (unchanged)" else "$\\hat{\\sigma}_\\pi^2$",
    build_cells(
      fn_pop  = function(r) make_coef(r$sigma_pi_sq, r$se_sigma_pi_sq),
      fn_grp  = function(r) make_coef(r$sigma_pi_sq, r$se_sigma_pi_sq),
      fn_pval = function(r) fmt_p(r$p_sigma_pi_sq)
    )
  )
  lambda_row <- make_row(
    "$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)\\hat{\\sigma}_\\pi^2$",
    build_cells(
      fn_pop  = function(r) make_coef(r[[l_col]], r[[sl_col]]),
      fn_grp  = function(r) make_coef(r[[l_col]], r[[sl_col]]),
      fn_pval = function(r) fmt_p(r[[pl_col]])
    )
  )

  # ── column headers (shared between first-head and continuation head) ─────────
  hdr1 <- paste0(
    corner_label,
    " & \\multicolumn{1}{c}{\\textbf{Population}}",
    paste(sapply(seq_along(splits_info), function(k)
      paste0(" & \\multicolumn{", spans[k], "}{c}{\\textbf{", splits_info[[k]]$title, "}}")
    ), collapse = ""),
    " \\\\"
  )
  cmidrules <- paste0(
    "\\cmidrule(lr){2-2}",
    paste(sapply(seq_along(splits_info), function(k)
      paste0("\\cmidrule(lr){", col_start[k], "-", col_end[k], "}")
    ), collapse = "")
  )
  grp_hdrs <- unlist(lapply(splits_info, function(s) c(s$groups, "p-val")))
  hdr2 <- paste0(" & combined & ", paste(grp_hdrs, collapse = " & "), " \\\\")

  # ── column spec ──────────────────────────────────────────────────────────────
  # Fixed widths so all group/population columns share one width, and all
  # p-val columns share a slightly wider one (final size set by \resizebox).
  col_types <- c(
    "value",
    unlist(lapply(splits_info, function(s) c(rep("value", length(s$groups)), "pval")))
  )
  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{2.5cm}",
    paste(sapply(col_types, function(t)
      if (t == "pval") ">{\\centering\\arraybackslash}p{1.15cm}"
      else            ">{\\centering\\arraybackslash}p{0.95cm}"
    ), collapse = "")
  )

  # ── footnote text ─────────────────────────────────────────────────────────────
  note_text <- paste0(
    "\\textit{Note:} Individual fixed effects removed by first-differencing; ",
    inst_tex, " used as instrument (", inst_note, ").",
    " The model is quarterly, estimated with monthly observations.",
    " $\\hat{c}_1$ and $\\hat{c}_2$ are the structural coefficients.",
    " First-stage $F$ is the $F$ statistic of regressing $\\Delta_q \\pi_{i,t-1|t-3}$ on ", inst_tex, ".",
    " $\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1+\\hat{c}_2)$ is the Kalman attention parameter.",
    " $\\hat{\\rho}_\\pi = \\hat{c}_1+\\hat{c}_2$ is perceived inflation persistence.",
    " $\\hat{\\sigma}_\\pi^2$ is the group-average uncertainty in the inflation prior",
    " estimated from respondents' probabilistic bin distributions.",
    if (sigma_unchanged) paste0(
      " The label ``(unchanged)'' indicates that $\\hat{\\sigma}_\\pi^2$ is bin-based and",
      " estimated independently of the specification used in this table,",
      " so it is identical to the corresponding entry in the main iv9 table",
      " (Table \\ref{tab:revealed_attention_iv9})."
    ) else "",
    " $\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1+\\hat{c}_2)\\hat{\\sigma}_\\pi^2$",
    " is the implied structural information cost.",
    " \\textit{p-val}: Wald test of equality across groups within each split",
    " ($H_0$: all groups equal; $\\chi^2$, cluster-robust VCV).",
    " For $\\hat{\\sigma}_\\pi^2$: F-test from OLS.",
    " For $\\hat{\\tilde{\\lambda}}$: Wald test treating $\\hat{\\sigma}_\\pi^2$ as plug-in.",
    " Standard errors in parentheses, clustered at individual level (delta method for derived quantities).",
    " Significance stars are left away as all estimates are statistically significantly different from zero at all conventional levels."
  )

  # ── assemble table (resizebox auto-scales it to \linewidth) ─────────────────
  lines <- c(
    "\\begin{table}[H]",
    "\\centering",
    paste0("\\caption{\\label{tab:", label, "}", caption, "}"),
    "\\begingroup",
    "\\setlength{\\tabcolsep}{3pt}",
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{7}{9}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",

    # --- data rows ---
    c1_row,
    "\\addlinespace[0.4em]",
    c2_row,
    "\\addlinespace[0.4em]",
    fstat_row,
    "\\addlinespace[0.4em]",
    n_row,
    "\\addlinespace[0.4em]",
    ind_row,
    "\\midrule",
    gamma_row,
    "\\addlinespace[0.4em]",
    rho_row,
    "\\midrule",
    sigma_row,
    "\\midrule",
    lambda_row,

    "\\bottomrule",
    "\\end{tabular}%",
    "}",
    "\\endgroup",
    "\\vspace{0.5em}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}


make_country_robustness_tex_table <- function(
  results_country,
  caption     = "Estimation Results by Country (2020--2026)",
  label       = "revealed_attention_iv9_country",
  file        = NULL,
  digits_coef = 3,
  unit        = "country",   # what the columns are ("country", "region", ...)
  note_tail   = paste0(
    "\\textit{Rest of EA} pools the remaining CES countries: BE and NL, surveyed since the survey's 2020 ",
    "launch alongside DE, ES, FR and IT; and AT, EL, FI, IE and PT, added from January 2022."
  )
) {
  # One column per country, same row block as the main iv9 table
  # (c1, c2, F-stat, n, individuals, gamma, rho, sigma, lambda), but no
  # sub-header split structure and no cross-group Wald p-values -- each
  # column is an independent population-level (non-demographic-split)
  # AH-IV estimate run separately within that country.

  make_coef <- function(beta, se) {
    if (!length(beta) || !length(se) || is.na(beta) || is.na(se)) return("")
    paste0("\\makecell{",
           sprintf(paste0("%.", digits_coef, "f"), beta),
           " \\\\ (",
           sprintf(paste0("%.", digits_coef, "f"), se), ")}")
  }
  fmt_int <- function(x) {
    if (!length(x) || is.na(x)) return("")
    formatC(as.integer(x), format = "d", big.mark = ",")
  }
  fmt_f <- function(x) {
    if (!length(x) || is.na(x)) return("")
    sprintf("%.1f", x)
  }

  countries <- results_country$label
  get_r <- function(cc) results_country[results_country$label == cc, , drop = FALSE]

  make_row <- function(row_label, fn) {
    cells <- sapply(countries, function(cc) fn(get_r(cc)))
    paste0(row_label, " & ", paste(cells, collapse = " & "), " \\\\")
  }

  c1_row     <- make_row("$\\hat{c}_1$",     function(r) make_coef(r$c1_iv9, r$se_c1_iv9))
  c2_row     <- make_row("$\\hat{c}_2$",     function(r) make_coef(r$c2_iv9, r$se_c2_iv9))
  fstat_row  <- make_row("First-stage $F$",  function(r) fmt_f(r$f_stat_iv9))
  n_row      <- make_row("$n$",              function(r) fmt_int(r$n))
  ind_row    <- make_row("Individuals",      function(r) fmt_int(r$individuals))
  gamma_row  <- make_row("$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1{+}\\hat{c}_2)$",
                          function(r) make_coef(r$gamma_iv9, r$se_iv9))
  rho_row    <- make_row("$\\hat{\\rho}_\\pi = \\hat{c}_1{+}\\hat{c}_2$",
                          function(r) make_coef(r$rho_iv9, r$se_rho_iv9))
  sigma_row  <- make_row("$\\hat{\\sigma}_\\pi^2$",
                          function(r) make_coef(r$sigma_pi_sq, r$se_sigma_pi_sq))
  lambda_row <- make_row("$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)\\hat{\\sigma}_\\pi^2$",
                          function(r) make_coef(r$lambda_iv9, r$se_lambda_iv9))

  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{3.2cm}",
    paste(rep(">{\\centering\\arraybackslash}p{1.9cm}", length(countries)), collapse = "")
  )
  hdr <- paste0(" & ", paste(countries, collapse = " & "), " \\\\")

  note_text <- paste0(
    "\\textit{Note:} Population-level (non-demographic-split) AH-IV estimates, ",
    "each column estimated separately within that ", unit, ", on the same specification ",
    "as the main table (Table \\ref{tab:revealed_attention_iv9}); ",
    "$\\pi_{i,t-7|t-9}$ used as instrument (measurement error and Nickell-Bias robust). ",
    "$\\hat{c}_1$ and $\\hat{c}_2$ are the structural coefficients. ",
    "First-stage $F$ is the $F$ statistic of regressing $\\Delta_q \\pi_{i,t-1|t-3}$ on $\\pi_{i,t-7|t-9}$. ",
    "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1+\\hat{c}_2)$ is the Kalman attention parameter. ",
    "$\\hat{\\rho}_\\pi = \\hat{c}_1+\\hat{c}_2$ is perceived inflation persistence. ",
    "$\\hat{\\sigma}_\\pi^2$ is the ", unit, "-average uncertainty in the inflation prior, ",
    "estimated from respondents' probabilistic bin distributions. ",
    "$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1+\\hat{c}_2)\\hat{\\sigma}_\\pi^2$ ",
    "is the implied structural information cost. ",
    "Standard errors in parentheses, clustered at individual level (delta method for derived quantities). ",
    "No Wald equality tests are reported here (single estimate per ", unit, ", not a group split). ",
    note_tail
  )

  lines <- c(
    "\\begin{table}[H]",
    "\\centering",
    paste0("\\caption{\\label{tab:", label, "}", caption, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{9}{11}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr,
    "\\midrule",
    c1_row, "\\addlinespace[0.4em]",
    c2_row, "\\addlinespace[0.4em]",
    fstat_row, "\\addlinespace[0.4em]",
    n_row, "\\addlinespace[0.4em]",
    ind_row,
    "\\midrule",
    gamma_row, "\\addlinespace[0.4em]",
    rho_row,
    "\\midrule",
    sigma_row,
    "\\midrule",
    lambda_row,
    "\\bottomrule",
    "\\end{tabular}}",
    "\\vspace{0.5ex}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}


make_rounding_robustness_tex_table <- function(
  results,
  sample_label = "2020--2026",
  caption      = NULL,
  label        = "revealed_attention_iv9_rounding",
  file         = NULL,
  digits_coef  = 3,
  splits_info  = NULL,    # list(name, title, groups) per split; default = the four EA splits
  pf_name      = "C1120"  # name of the point-forecast question in the footnote
) {
  # Same layout as make_revealed_attention_tex_table(instrument = "iv9"), but
  # the sigma_pi^2 / lambda rows are replaced by the rounding-based stand-in
  # (sigma_round_sq / lambda_round) -- c1, c2, F-stat, gamma, rho are the
  # identical iv9 (ME-free) estimates as the main table.

  if (is.null(caption)) caption <- paste0("Estimation Results -- Rounding-Based Prior Uncertainty $\\sigma_\\pi^2$ (", sample_label, ")")

  make_coef <- function(beta, se) {
    if (!length(beta) || !length(se) || is.na(beta) || is.na(se)) return("")
    paste0("\\makecell{",
           sprintf(paste0("%.", digits_coef, "f"), beta),
           " \\\\ (",
           sprintf(paste0("%.", digits_coef, "f"), se), ")}")
  }
  fmt_p <- function(x) {
    if (!length(x) || is.na(x)) return("")
    if (x < 0.001) "$<$0.001" else sprintf("%.3f", x)
  }
  fmt_int <- function(x) {
    if (!length(x) || is.na(x)) return("")
    formatC(as.integer(x), format = "d", big.mark = ",")
  }
  fmt_f <- function(x) {
    if (!length(x) || is.na(x)) return("")
    sprintf("%.1f", x)
  }

  if (is.null(splits_info)) splits_info <- list(
    list(name = "gender", title = "Gender",    groups = c("male", "female")),
    list(name = "age",    title = "Age",        groups = c("18-34", "35-49", "50-70", "71+")),
    list(name = "quint",  title = "Income",     groups = c("Q1", "Q2", "Q3", "Q4", "Q5")),
    list(name = "educ",   title = "Education",  groups = c("lower sec.", "higher sec.", "higher"))
  )

  spans     <- sapply(splits_info, function(s) length(s$groups) + 1L)
  col_start <- c(3L, 3L + cumsum(head(spans, -1L)))
  col_end   <- col_start + spans - 1L

  get_r <- function(lbl, split_name) {
    results[results$label == lbl & results$split == split_name, , drop = FALSE]
  }

  build_cells <- function(fn_pop, fn_grp, fn_pval) {
    cells <- fn_pop(get_r("combined", "population"))
    for (s in splits_info) {
      for (g in s$groups) cells <- c(cells, fn_grp(get_r(g, s$name)))
      cells <- c(cells, fn_pval(get_r(s$groups[1L], s$name)))
    }
    cells
  }

  make_row <- function(row_label, cells) {
    paste0(row_label, " & ", paste(cells, collapse = " & "), " \\\\")
  }

  c1_row <- make_row(
    "$\\hat{c}_1$",
    build_cells(
      fn_pop  = function(r) make_coef(r$c1_iv9, r$se_c1_iv9),
      fn_grp  = function(r) make_coef(r$c1_iv9, r$se_c1_iv9),
      fn_pval = function(r) fmt_p(r$p_c1_iv9)
    )
  )
  c2_row <- make_row(
    "$\\hat{c}_2$",
    build_cells(
      fn_pop  = function(r) make_coef(r$c2_iv9, r$se_c2_iv9),
      fn_grp  = function(r) make_coef(r$c2_iv9, r$se_c2_iv9),
      fn_pval = function(r) fmt_p(r$p_c2_iv9)
    )
  )
  fstat_row <- make_row(
    "First-stage $F$",
    build_cells(
      fn_pop  = function(r) fmt_f(r$f_stat_iv9),
      fn_grp  = function(r) fmt_f(r$f_stat_iv9),
      fn_pval = function(r) ""
    )
  )
  n_row <- make_row(
    "$n$",
    build_cells(
      fn_pop  = function(r) fmt_int(r$n),
      fn_grp  = function(r) fmt_int(r$n),
      fn_pval = function(r) ""
    )
  )
  ind_row <- make_row(
    "Individuals",
    build_cells(
      fn_pop  = function(r) fmt_int(r$individuals),
      fn_grp  = function(r) fmt_int(r$individuals),
      fn_pval = function(r) ""
    )
  )
  gamma_row <- make_row(
    "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1{+}\\hat{c}_2)$",
    build_cells(
      fn_pop  = function(r) make_coef(r$gamma_iv9, r$se_iv9),
      fn_grp  = function(r) make_coef(r$gamma_iv9, r$se_iv9),
      fn_pval = function(r) fmt_p(r$p_gamma_iv9)
    )
  )
  rho_row <- make_row(
    "$\\hat{\\rho}_\\pi = \\hat{c}_1{+}\\hat{c}_2$",
    build_cells(
      fn_pop  = function(r) make_coef(r$rho_iv9, r$se_rho_iv9),
      fn_grp  = function(r) make_coef(r$rho_iv9, r$se_rho_iv9),
      fn_pval = function(r) fmt_p(r$p_rho_iv9)
    )
  )
  sigma_row <- make_row(
    "$\\hat{\\sigma}^2_{\\text{round}}$",
    build_cells(
      fn_pop  = function(r) make_coef(r$sigma_round_sq, r$se_sigma_round_sq),
      fn_grp  = function(r) make_coef(r$sigma_round_sq, r$se_sigma_round_sq),
      fn_pval = function(r) fmt_p(r$p_sigma_round_sq)
    )
  )
  lambda_row <- make_row(
    "$\\hat{\\tilde{\\lambda}}_{\\text{round}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)\\hat{\\sigma}^2_{\\text{round}}$",
    build_cells(
      fn_pop  = function(r) make_coef(r$lambda_round, r$se_lambda_round),
      fn_grp  = function(r) make_coef(r$lambda_round, r$se_lambda_round),
      fn_pval = function(r) fmt_p(r$p_lambda_round)
    )
  )

  hdr1 <- paste0(
    " & \\multicolumn{1}{c}{\\textbf{Population}}",
    paste(sapply(seq_along(splits_info), function(k)
      paste0(" & \\multicolumn{", spans[k], "}{c}{\\textbf{", splits_info[[k]]$title, "}}")
    ), collapse = ""),
    " \\\\"
  )
  cmidrules <- paste0(
    "\\cmidrule(lr){2-2}",
    paste(sapply(seq_along(splits_info), function(k)
      paste0("\\cmidrule(lr){", col_start[k], "-", col_end[k], "}")
    ), collapse = "")
  )
  grp_hdrs <- unlist(lapply(splits_info, function(s) c(s$groups, "p-val")))
  hdr2 <- paste0(" & combined & ", paste(grp_hdrs, collapse = " & "), " \\\\")

  col_types <- c(
    "value",
    unlist(lapply(splits_info, function(s) c(rep("value", length(s$groups)), "pval")))
  )
  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{2.5cm}",
    paste(sapply(col_types, function(t)
      if (t == "pval") ">{\\centering\\arraybackslash}p{1.15cm}"
      else            ">{\\centering\\arraybackslash}p{0.95cm}"
    ), collapse = "")
  )

  note_text <- paste0(
    "\\textit{Note:} Individual fixed effects removed by first-differencing; ",
    "$\\pi_{i,t-7|t-9}$ used as instrument (measurement error and Nickell-Bias robust). ",
    "$\\hat{c}_1$, $\\hat{c}_2$, $\\hat{\\gamma}$, $\\hat{\\rho}_\\pi$, First-stage $F$, $n$ and Individuals ",
    "are identical to the main iv9 table (Table \\ref{tab:revealed_attention_iv9}); only the uncertainty ",
    "measure and the resulting information cost differ. ",
    "$\\hat{\\sigma}^2_{\\text{round}}$ is a rounding-based stand-in for $\\hat{\\sigma}_\\pi^2$: the ",
    "group-average implied variance of a uniform distribution over each respondent's typical rounding ",
    "interval in the 12-month-ahead point forecast (", pf_name, "), following the digit-preference logic of ",
    "\\textcite{binder_measuring_2017}. ",
    "$\\hat{\\tilde{\\lambda}}_{\\text{round}} = 2\\hat{c}_1(\\hat{c}_1+\\hat{c}_2)\\hat{\\sigma}^2_{\\text{round}}$ ",
    "is the resulting stand-in structural information cost. ",
    "\\textit{p-val}: Wald test of equality across groups within each split ",
    "($H_0$: all groups equal; $\\chi^2$, cluster-robust VCV). ",
    "For $\\hat{\\sigma}^2_{\\text{round}}$: F-test from OLS. ",
    "For $\\hat{\\tilde{\\lambda}}_{\\text{round}}$: Wald test treating $\\hat{\\sigma}^2_{\\text{round}}$ as plug-in. ",
    "Standard errors in parentheses, clustered at individual level (delta method for derived quantities). ",
    "No within-bin or survey weighting is applied."
  )

  lines <- c(
    "\\begin{table}[H]",
    "\\centering",
    paste0("\\caption{\\label{tab:", label, "}", caption, "}"),
    "\\begingroup",
    "\\setlength{\\tabcolsep}{3pt}",
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{7}{9}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",
    c1_row, "\\addlinespace[0.4em]",
    c2_row, "\\addlinespace[0.4em]",
    fstat_row, "\\addlinespace[0.4em]",
    n_row, "\\addlinespace[0.4em]",
    ind_row,
    "\\midrule",
    gamma_row, "\\addlinespace[0.4em]",
    rho_row,
    "\\midrule",
    sigma_row,
    "\\midrule",
    lambda_row,
    "\\bottomrule",
    "\\end{tabular}%",
    "}",
    "\\endgroup",
    "\\vspace{0.5em}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}


make_rounding_prop_tex_table <- function(
  data,
  caption = "Raw and Corrected Rounding Propensities by Group",
  label   = "rounding_propensities",
  file    = NULL,
  splits_order = NULL,    # list(title, split_val) per panel; default = the four EA splits
  pf_name      = "C1120"  # name of the point-forecast question in the footnote
) {
  # data cols: label, split (population/gender/age/quint/educ),
  #   raw_0_5..raw_20 (7), corr_0_5..corr_20 (7), sigma_round_sq, se_sigma_round_sq,
  #   sigma_round_ratio, n_ind

  nc   <- 17L
  fmt3 <- function(x) if (is.na(x)) "" else sprintf("%.3f", x)

  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{2.3cm}",
    paste(rep(">{\\centering\\arraybackslash}p{0.85cm}", 14), collapse = ""),
    ">{\\centering\\arraybackslash}p{1.6cm}",
    ">{\\centering\\arraybackslash}p{1.6cm}"
  )

  hdr1 <- paste0(
    " & \\multicolumn{7}{c}{\\textbf{Raw Rounding Propensities}}",
    " & \\multicolumn{7}{c}{\\textbf{Corrected Rounding Propensities}}",
    " & & \\\\"
  )
  cmidrules <- "\\cmidrule(lr){2-8}\\cmidrule(lr){9-15}"
  hdr2 <- paste0(
    " & 0.5 & 1 & 2 & 2.5 & 5 & 10 & 20",
    " & 0.5 & 1 & 2 & 2.5 & 5 & 10 & 20",
    " & $\\hat{\\sigma}^2_{\\text{round}}$",
    " & $\\hat{\\sigma}^2_{\\text{round}}/\\hat{\\sigma}_\\pi^2$ \\\\"
  )

  make_data_row <- function(r, indent = FALSE) {
    lbl <- if (indent) paste0("\\quad ", r$label) else r$label
    paste0(
      lbl, " & ",
      fmt3(r$raw_0_5),  " & ", fmt3(r$raw_1),  " & ", fmt3(r$raw_2),  " & ", fmt3(r$raw_2_5), " & ",
      fmt3(r$raw_5),    " & ", fmt3(r$raw_10), " & ", fmt3(r$raw_20), " & ",
      fmt3(r$corr_0_5), " & ", fmt3(r$corr_1), " & ", fmt3(r$corr_2), " & ", fmt3(r$corr_2_5), " & ",
      fmt3(r$corr_5),   " & ", fmt3(r$corr_10), " & ", fmt3(r$corr_20), " & ",
      fmt3(r$sigma_round_sq), " & ", fmt3(r$sigma_round_ratio), " \\\\"
    )
  }

  if (is.null(splits_order)) splits_order <- list(
    list(title = "Gender",    split_val = "gender"),
    list(title = "Age",       split_val = "age"),
    list(title = "Income",    split_val = "quint"),
    list(title = "Education", split_val = "educ")
  )

  panel_hdr <- function(title) paste0("\\multicolumn{", nc, "}{l}{\\textit{", title, "}} \\\\[-0.1em]")

  lines_data <- character(0)
  pop_row <- data[data$split == "population", ]
  if (nrow(pop_row) == 1L) lines_data <- c(lines_data, make_data_row(pop_row, indent = FALSE))

  for (s in splits_order) {
    grp_rows <- data[data$split == s$split_val, ]
    if (nrow(grp_rows) == 0L) next
    lines_data <- c(lines_data, "\\addlinespace[0.5em]", panel_hdr(s$title))
    for (i in seq_len(nrow(grp_rows))) {
      lines_data <- c(lines_data, make_data_row(grp_rows[i, ], indent = TRUE))
    }
  }

  note_text <- paste0(
    "\\textit{Note:} Raw rounding propensities are the share of non-zero 12-month-ahead point-forecast ",
    "responses (", pf_name, ") divisible by the given grid value. Corrected propensities remove double-counting ",
    "across grid levels, e.g.\\ a response divisible by 10 is trivially also divisible by 5, 2, 1 and 0.5 ",
    "(see \\textcite{binder_measuring_2017}). ",
    "$\\hat{\\sigma}^2_{\\text{round}} = \\sum_k \\tilde{p}_{k} \\cdot k^2/12$ is the group-average implied ",
    "variance of a uniform distribution over each respondent's typical rounding interval -- the ",
    "rounding-based stand-in for $\\hat{\\sigma}_\\pi^2$ used in Table \\ref{tab:revealed_attention_iv9_rounding}. ",
    "$\\hat{\\sigma}^2_{\\text{round}}/\\hat{\\sigma}_\\pi^2$ is the ratio of the rounding-based stand-in to the ",
    "bin-based $\\hat{\\sigma}_\\pi^2$ from Table \\ref{tab:revealed_attention_iv9} for the same group, i.e.\\ the ",
    "implied scaling factor between the two variance proxies. ",
    "No within-bin or survey weighting is applied; all moments are simple (unweighted) group means over ",
    "AH-sample individuals."
  )

  lines <- c(
    "\\begin{table}[h!]",
    "\\centering",
    paste0("\\caption{\\label{tab:", label, "}", caption, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{9}{11}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",
    lines_data,
    "\\bottomrule",
    "\\end{tabular}}",
    "\\vspace{0.5ex}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}
