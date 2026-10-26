# LaTeX table with EA and US estimates side by side (no p-value columns).
#   cols: list of columns, each list(top, header, row, period):
#         top = survey label above the column ("EA", "US", ...), header = group label, row = one-row data frame of
#         estimates (columns of estimate_spec()$est), period = sample period text ("2020--2026").
#         If all `top` labels differ, a single header row (the tops) is written; otherwise tops are spanned over
#         their consecutive columns and the group labels form a second header row.
#   rows (top to bottom): c1, c2, first-stage F, n, individuals | gamma, rho | sigma | lambda | sample period.
#   sigma_label: LaTeX for the uncertainty measure (the rounding robustness replaces sigma_pi^2).
#   direction: adds a last column "Direction agreement" (needs 4 columns: EA group 1, EA group 2, US group 1, US group 2);
#         a "Y" in the rows gamma, rho, sigma, lambda if EA and US rank the two groups in the same direction
#         (identical sign of group 1 - group 2, unrounded point estimates), else empty.
make_joint_tex_table <- function(cols, file, caption, label, note = NULL,
                                 sigma_label = "\\hat{\\sigma}_\\pi^2", resize = FALSE, direction = FALSE) {
  nc <- length(cols)
  stopifnot(!direction || nc == 4L)

  fmt_num <- function(x, d) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(x, format = "f", digits = d)
  fmt_int <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(as.integer(x), format = "d", big.mark = ",")
  est_se  <- function(r, est, se) {
    if (is.na(r[[est]])) "" else paste0("\\makecell{", fmt_num(r[[est]], 3), " \\\\ (", fmt_num(r[[se]], 3), ")}")
  }
  fmt_period <- function(p) if (is.na(p) || !nzchar(p)) "" else p
  # "Y" if the two groups are ranked in the same direction in the EA (columns 1, 2) and the US (columns 3, 4)
  agree_of <- function(key) {
    if (is.null(key)) return("")
    v <- vapply(cols, function(c) as.numeric(c$row[[key]]), numeric(1))
    d <- c(v[1L] - v[2L], v[3L] - v[4L])
    if (anyNA(d) || any(d == 0)) "" else if (sign(d[1L]) == sign(d[2L])) "Y" else ""
  }

  body <- list(
    list(lab = "$\\hat{c}_1$",              f = function(c) est_se(c$row, "c1", "se_c1")),
    list(lab = "$\\hat{c}_2$",              f = function(c) est_se(c$row, "c2", "se_c2")),
    list(lab = "First-stage $F$",           f = function(c) fmt_num(c$row$f_stat, 1)),
    list(lab = "$n$",                       f = function(c) fmt_int(c$row$n)),
    list(lab = "Individuals",               f = function(c) fmt_int(c$row$individuals)),
    "midrule",
    list(lab = "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1{+}\\hat{c}_2)$", f = function(c) est_se(c$row, "gamma", "se_gamma"), key = "gamma"),
    list(lab = "$\\hat{\\rho}_\\pi = \\hat{c}_1{+}\\hat{c}_2$",             f = function(c) est_se(c$row, "rho", "se_rho"), key = "rho"),
    "midrule",
    list(lab = paste0("$", sigma_label, "$"), f = function(c) est_se(c$row, "sigma", "se_sigma"), key = "sigma"),
    "midrule",
    list(lab = paste0("$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)", sigma_label, "$"),
         f = function(c) est_se(c$row, "lambda", "se_lambda"), key = "lambda"),
    "midrule",
    list(lab = "Sample period",             f = function(c) fmt_period(c$period))
  )

  tops    <- vapply(cols, function(c) tex_label(c$top), character(1))
  headers <- vapply(cols, function(c) tex_label(c$header), character(1))

  if (!anyDuplicated(tops)) {
    hdr <- paste0(" & ", paste0("\\textbf{", tops, "}", collapse = " & "),
                  if (direction) " & \\textbf{Direction agreement}", " \\\\")
  } else {
    runs  <- rle(tops)
    ends  <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
    h1    <- paste0(" & ", paste0("\\multicolumn{", runs$lengths, "}{c}{\\textbf{", runs$values, "}}", collapse = " & "),
                    if (direction) " & \\textbf{Direction}", " \\\\")
    cmid  <- paste0("\\cmidrule(lr){", starts + 1L, "-", ends + 1L, "}", collapse = "")
    hdr   <- c(h1, cmid, paste0(" & ", paste(headers, collapse = " & "),
                                if (direction) " & \\textbf{agreement}", " \\\\"))
  }

  lines_body <- character(0)
  for (i in seq_along(body)) {
    b <- body[[i]]
    if (identical(b, "midrule")) {
      lines_body <- c(lines_body, "\\midrule")
    } else {
      lines_body <- c(lines_body, paste0(b$lab, " & ", paste(vapply(cols, b$f, character(1)), collapse = " & "),
                                              if (direction) paste0(" & ", agree_of(b$key)), " \\\\"))
      nxt <- if (i < length(body)) body[[i + 1L]] else "midrule"
      if (!identical(nxt, "midrule")) lines_body <- c(lines_body, "\\addlinespace[0.4em]")
    }
  }

  col_spec <- paste0("l", paste(rep("c", nc + direction), collapse = ""))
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
