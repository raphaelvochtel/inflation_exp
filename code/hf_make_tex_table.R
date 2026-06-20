
make_desc_stats_tex_table <- function(
  data,
  caption = NULL,
  label   = NULL,
  file    = NULL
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

  splits_order <- list(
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

  note_text <- paste0(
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
  instrument  = "iv9",
  weighted    = TRUE,
  caption     = NULL,
  label       = NULL,
  file        = NULL,
  digits_coef = 3
) {
  # Produces a longtable (multi-page capable) with natural column widths.
  # Wrap the \input{} in \begin{landscape}...\end{landscape} in the main .tex.
  # Row blocks: (1) c1,c2,F,n,ind  (2) gamma,rho  (3) sigma  (4) lambda.

  if (is.null(label))   label   <- paste0("revealed_attention_", instrument)
  inst_tex  <- if (instrument == "iv9") "$\\pi_{i,t-7|t-9}$" else "$\\pi_{i,t-4|t-6}$"
  inst_note <- if (instrument == "iv9") "measurement error and Nickell-Bias robust" else "ME-biased"
  wgt_note  <- if (weighted) "CP-weighted" else "unweighted"

  if (is.null(caption)) {
    me_note <- if (instrument == "iv9") "ME robust" else "ME-biased"
    caption <- paste0(
      "Revealed Attention, Perceived Persistence, Prior Variance and Information Cost",
      " --- AH-IV (", me_note, ", ", wgt_note, ")"
    )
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
  splits_info <- list(
    list(name = "gender", title = "Gender",    groups = c("male", "female")),
    list(name = "age",    title = "Age",        groups = c("18-34", "35-49", "50+")),
    list(name = "quint",  title = "Income",     groups = c("Q1", "Q2", "Q3", "Q4", "Q5")),
    list(name = "educ",   title = "Education",  groups = c("secondary", "higher"))
  )

  spans     <- sapply(splits_info, function(s) length(s$groups) + 1L)
  col_start <- c(3L, 3L + cumsum(head(spans, -1L)))
  col_end   <- col_start + spans - 1L
  total_cols <- 1L + 1L + sum(spans)   # 18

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
    "$\\hat{\\sigma}_\\pi^2$",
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
  col_spec <- paste0(
    ">{\\raggedright\\arraybackslash}p{2.5cm}",
    paste(rep("c", total_cols - 1L), collapse = "")
  )

  # ── footnote text ─────────────────────────────────────────────────────────────
  note_text <- paste0(
    "\\textit{Note:} All estimates use the AH-IV estimator with ", inst_tex, " instrument (",
    inst_note, ").",
    if (weighted) " CP-reweighted sample." else " Unweighted sample.",
    " Individual fixed effects removed by first-differencing.",
    " The model is quarterly, estimated with monthly observations.",
    " $\\hat{c}_1$ and $\\hat{c}_2$ are the structural coefficients.",
    " First-stage $F$ is the $F$ statistic of regressing $\\Delta_q \\pi_{i,t-1|t-3}$ on ", inst_tex, ".",
    " $\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1+\\hat{c}_2)$ is the Kalman attention parameter.",
    " $\\hat{\\rho}_\\pi = \\hat{c}_1+\\hat{c}_2$ is perceived inflation persistence.",
    if (weighted)
      " $\\hat{\\sigma}_\\pi^2$ is the CP-weighted group-average uncertainty in the inflation prior"
    else
      " $\\hat{\\sigma}_\\pi^2$ is the unweighted group-average uncertainty in the inflation prior",
    " estimated from respondents' probabilistic bin distributions.",
    " $\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1+\\hat{c}_2)\\hat{\\sigma}_\\pi^2$",
    " is the implied structural information cost.",
    " \\textit{p-val}: Wald test of equality across groups within each split",
    " ($H_0$: all groups equal; $\\chi^2$, cluster-robust VCV).",
    if (weighted)
      " For $\\hat{\\sigma}_\\pi^2$: F-test from weighted linear model."
    else
      " For $\\hat{\\sigma}_\\pi^2$: F-test from OLS.",
    " For $\\hat{\\tilde{\\lambda}}$: Wald test treating $\\hat{\\sigma}_\\pi^2$ as plug-in.",
    " Standard errors in parentheses, clustered at individual level (delta method for derived quantities).",
    " Significance stars are left away as all estimates are statistically significantly different from zero at all conventional levels."
  )

  nc <- total_cols  # shorthand for \multicolumn spans

  me_label     <- if (instrument == "iv9") "ME \\& Nickell-bias robust" else "ME-biased"
  subtitle_row <- paste0(
    "\\multicolumn{", nc, "}{l}{\\small\\textit{Instrument: ", inst_tex,
    " (", me_label, ") $\\cdot$ ", wgt_note, "}} \\\\[0.2em]"
  )

  # ── assemble longtable ───────────────────────────────────────────────────────
  lines <- c(
    paste0("\\setlength{\\tabcolsep}{3pt}"),
    paste0("\\fontsize{7}{9}\\selectfont"),
    paste0("\\begin{longtable}[l]{", col_spec, "}"),

    # --- first-page header ---
    paste0("\\caption{\\label{tab:", label, "}", caption, "} \\\\"),
    "\\toprule",
    subtitle_row,
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",
    "\\endfirsthead",

    # --- continuation header ---
    paste0("\\multicolumn{", nc, "}{l}{\\small Table~\\thetable{} \\textit{(continued)}} \\\\[0.3em]"),
    "\\toprule",
    subtitle_row,
    hdr1,
    cmidrules,
    hdr2,
    "\\midrule",
    "\\endhead",

    # --- non-last-page footer (empty: table just continues) ---
    "\\endfoot",

    # --- last-page footer (bottomrule + note) ---
    "\\bottomrule",
    paste0("\\multicolumn{", nc, "}{p{0.97\\linewidth}}{\\footnotesize ", note_text, "} \\\\"),
    "\\endlastfoot",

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

    "\\end{longtable}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}
