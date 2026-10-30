# LaTeX table of the descriptive statistics (annual yoy throughout).
#   data: output of compute_desc_stats() (group_label, split, n_obs, n_ind, mean_e ... within_sd_bin)
# Layout: [label | N | Ind. | <Point Forecast x6> | <Prob. Bin x3>]; panels = the splits of `splits_order`.
make_desc_stats_tex_table <- function(
  data,
  caption      = NULL,
  label        = NULL,
  file         = NULL,
  splits_order = NULL,   # list(title, split_val) per panel; default = the four binary splits
  note_text    = NULL    # footnote; default = the EA (CES) wording
) {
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
    " & $\\mu_{it}$ & $\\sigma_{it}$ & \\makecell{w/in-Std \\\\ in $\\sigma_{it}$} \\\\"
  )

  if (is.null(splits_order)) splits_order <- lapply(unname(cov_labels_map), function(tt)
    list(title = tt, split_val = tt))

  panel_hdr <- function(title) {
    paste0("\\multicolumn{", nc, "}{l}{\\textit{", title, "}} \\\\[-0.1em]")
  }

  make_data_row <- function(r, indent = FALSE) {
    lbl <- if (indent) paste0("\\quad ", tex_label(r$group_label)) else tex_label(r$group_label)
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

  # one section per data set: `data` may be a named list of data sets (e.g. EA and US), each shown as its own block
  sections <- if (is.data.frame(data)) list(data) else data

  lines_data <- character(0)
  for (k in seq_along(sections)) {
    d <- sections[[k]]
    if (!is.data.frame(data)) {
      lines_data <- c(lines_data, if (k > 1L) "\\midrule",
                      paste0("\\multicolumn{", nc, "}{l}{\\textbf{", names(sections)[k], "}} \\\\"))
    }
    pop_row <- d[d$split == "population", ]
    if (nrow(pop_row) == 1L) {
      lines_data <- c(lines_data, make_data_row(pop_row, indent = FALSE))
    }
    for (s in splits_order) {
      grp_rows <- d[d$split == s$split_val, ]
      if (nrow(grp_rows) == 0L) next
      lines_data <- c(lines_data, "\\addlinespace[0.5em]", panel_hdr(s$title))
      for (i in seq_len(nrow(grp_rows))) {
        lines_data <- c(lines_data, make_data_row(grp_rows[i, ], indent = TRUE))
      }
    }
  }

  if (is.null(note_text)) note_text <- paste0(
    "\\textit{Note:} Filtered estimation sample.",
    " $N$: individual-wave observations; Ind.: distinct respondents.",
    " \\textit{Point Forecast}: 12-month-ahead inflation expectation (point forecast, C1120).",
    " Mean, Std, Q25, Q50, Q75: cross-sectional moments.",
    " w/in-Std: mean within-individual standard deviation in point forecasts across waves.",
    " \\textit{Probabilistic Bin}: computed from C1150 (waves 1--30) / C1152 (waves 31+).",
    " $\\mu_{it}$, $\\sigma_{it}$: mean and standard deviation ($\\sigma_{it}=\\sqrt{\\hat\\sigma^2_{it}}$) of respondent $i$'s bin",
    " distribution in wave $t$, computed as in Section \\ref{sec:pred_variance_est} (annual scale); the columns show the mean",
    " over all respondent-waves. w/in-Std in $\\sigma_{it}$: mean of within-individual standard deviations of $\\sigma_{it}$ across waves."
  )

  lines <- c(
    "\\begin{table}[tp]",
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
