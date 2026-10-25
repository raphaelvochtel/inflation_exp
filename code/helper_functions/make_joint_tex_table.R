# LaTeX table with EA and US estimates side by side (no p-value columns).
#   cols: list of columns, each list(top, header, row, period):
#         top = survey label above the column ("EA", "US", ...), header = group label, row = one-row data frame of
#         estimates (columns of estimate_spec()$est), period = sample period text ("Jan. 2021--Sep. 2026").
#         If all `top` labels differ, a single header row (the tops) is written; otherwise tops are spanned over
#         their consecutive columns and the group labels form a second header row.
#   rows (top to bottom): c1, c2, first-stage F, n, individuals | gamma, rho | sigma | lambda | sample period.
#   sigma_label: LaTeX for the uncertainty measure (the rounding robustness replaces sigma_pi^2).
make_joint_tex_table <- function(cols, file, caption, label, note = NULL,
                                 sigma_label = "\\hat{\\sigma}_\\pi^2", resize = FALSE) {
  nc <- length(cols)

  fmt_num <- function(x, d) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(x, format = "f", digits = d)
  fmt_int <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(as.integer(x), format = "d", big.mark = ",")
  est_se  <- function(r, est, se) {
    if (is.na(r[[est]])) "" else paste0("\\makecell{", fmt_num(r[[est]], 3), " \\\\ (", fmt_num(r[[se]], 3), ")}")
  }
  fmt_period <- function(p) {
    if (is.na(p) || !nzchar(p)) return("")
    parts <- strsplit(p, "--", fixed = TRUE)[[1L]]
    if (length(parts) != 2L) return(p)
    paste0("\\makecell{", parts[1L], "-- \\\\ ", parts[2L], "}")
  }

  body <- list(
    list(lab = "$\\hat{c}_1$",              f = function(c) est_se(c$row, "c1", "se_c1")),
    list(lab = "$\\hat{c}_2$",              f = function(c) est_se(c$row, "c2", "se_c2")),
    list(lab = "First-stage $F$",           f = function(c) fmt_num(c$row$f_stat, 1)),
    list(lab = "$n$",                       f = function(c) fmt_int(c$row$n)),
    list(lab = "Individuals",               f = function(c) fmt_int(c$row$individuals)),
    "midrule",
    list(lab = "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1{+}\\hat{c}_2)$", f = function(c) est_se(c$row, "gamma", "se_gamma")),
    list(lab = "$\\hat{\\rho}_\\pi = \\hat{c}_1{+}\\hat{c}_2$",             f = function(c) est_se(c$row, "rho", "se_rho")),
    "midrule",
    list(lab = paste0("$", sigma_label, "$"), f = function(c) est_se(c$row, "sigma", "se_sigma")),
    "midrule",
    list(lab = paste0("$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)", sigma_label, "$"),
         f = function(c) est_se(c$row, "lambda", "se_lambda")),
    "midrule",
    list(lab = "Sample period",             f = function(c) fmt_period(c$period))
  )

  tops    <- vapply(cols, function(c) tex_label(c$top), character(1))
  headers <- vapply(cols, function(c) tex_label(c$header), character(1))

  if (!anyDuplicated(tops)) {
    hdr <- paste0(" & ", paste0("\\textbf{", tops, "}", collapse = " & "), " \\\\")
  } else {
    runs  <- rle(tops)
    ends  <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
    h1    <- paste0(" & ", paste0("\\multicolumn{", runs$lengths, "}{c}{\\textbf{", runs$values, "}}", collapse = " & "), " \\\\")
    cmid  <- paste0("\\cmidrule(lr){", starts + 1L, "-", ends + 1L, "}", collapse = "")
    hdr   <- c(h1, cmid, paste0(" & ", paste(headers, collapse = " & "), " \\\\"))
  }

  lines_body <- character(0)
  for (i in seq_along(body)) {
    b <- body[[i]]
    if (identical(b, "midrule")) {
      lines_body <- c(lines_body, "\\midrule")
    } else {
      lines_body <- c(lines_body, paste0(b$lab, " & ", paste(vapply(cols, b$f, character(1)), collapse = " & "), " \\\\"))
      nxt <- if (i < length(body)) body[[i + 1L]] else "midrule"
      if (!identical(nxt, "midrule")) lines_body <- c(lines_body, "\\addlinespace[0.4em]")
    }
  }

  col_spec <- paste0("l", paste(rep("c", nc), collapse = ""))
  lines <- c(
    "\\begin{table}[H]",
    "\\centering",
    paste0("\\caption{\\label{", label, "}", caption, "}"),
    "\\begingroup",
    "\\setlength{\\tabcolsep}{5pt}",
    if (resize) c("\\resizebox{\\linewidth}{!}{%", "\\fontsize{8}{10}\\selectfont") else "\\small",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr,
    "\\midrule",
    lines_body,
    "\\bottomrule",
    if (resize) "\\end{tabular}%" else "\\end{tabular}",
    if (resize) "}",
    "\\endgroup",
    if (!is.null(note)) c("\\vspace{0.5em}", paste0("\\parbox{\\linewidth}{\\footnotesize \\textit{Note:} ", note, "}")),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}
