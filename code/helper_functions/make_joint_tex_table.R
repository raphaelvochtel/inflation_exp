# LaTeX table with EA and US estimates side by side.
#   cols: list of columns, each list(top, header, row, period):
#         top = survey label above the column ("EA", "US", ...), header = group label, row = one-row data frame of
#         estimates (columns of estimate_spec()$est), period = sample period text ("2020--2026").
#         If all `top` labels differ, a single header row (the tops) is written; otherwise tops are spanned over
#         their consecutive columns and the group labels form a second header row.
#   rows (top to bottom): c1, c2, first-stage F, n, individuals | gamma, rho | sigma, [nu, eps] | lambda | sample period.
#   sigma_label: LaTeX for the uncertainty measure (the rounding robustness replaces sigma_pi^2).
#   direction: adds a last column "Direction agreement" (needs 4 columns: EA group 1, EA group 2, US group 1, US group 2);
#         a "Y" in the rows gamma, rho, sigma, lambda if EA and US rank the two groups in the same direction
#         (identical sign of group 1 - group 2, unrounded point estimates), else empty.
#   stars: significance stars ($^{*}p<0.1$, $^{**}p<0.05$, $^{***}p<0.01$) after every estimate (c1, c2, gamma, rho, sigma^2,
#         lambda); two-sided test of estimate / reported SE against the standard normal (also for sigma^2, although it is
#         positive by construction: two-sided is the standard, user decision 2026-10-29); a legend sentence is appended
#         to the note.
#   placement: float placement specifier of the table environment: "tp" = top of a page or a page of floats (the text flows
#         around it), "H" = exactly here (needed on landscape pages, where a floating table could be pushed to a portrait page).
#   pvals: adds a p-value column after the two EA columns and after the two US columns of a block of 4 columns; list(ea = , us = ),
#         each a one-row data frame of estimate_spec()$tests (columns p_gamma, p_rho, p_sigma, p_lambda): p-value of the test that
#         the two groups' estimates are equal, shown in the rows gamma, rho, sigma, lambda. A block of two columns of a single
#         survey is list(one = ) (one p-value column after them). A list of such lists = several blocks next to each other,
#         separated by an empty column.
#   nu_row, eps_row: extra rows below sigma_pi^2 and above lambda (they need the steady state only, lambda also optimality): sigma_nu^2 = sigma_pi^2 (1 - c1 (c1 + c2)) (perceived innovation variance) and
#         sigma_eps^2 = sigma_pi^2 c1 / c2 (implied signal-noise variance); default = the master switches `show_sigma_nu` /
#         `show_sigma_eps`; a row is only drawn if the estimates carry the columns nu / eps.
#   The sample-period row is omitted if every column has an empty `period`.
#   resize: FALSE = natural size; TRUE = shrink to the line width if the table is wider, never enlarge; "fill" = scale to
#         the line width in both directions (wide split tables on landscape pages).
make_joint_tex_table <- function(cols, file, caption, label, note = NULL,
                                 sigma_label = "\\hat{\\sigma}_\\pi^2", resize = FALSE, direction = FALSE, pvals = NULL,
                                 stars = TRUE, placement = "tp",
                                 nu_row = isTRUE(get0("show_sigma_nu")), eps_row = isTRUE(get0("show_sigma_eps"))) {
  nc <- length(cols)
  has_col <- function(x) all(vapply(cols, function(c) x %in% names(c$row), logical(1)))
  nu_row  <- nu_row && has_col("nu")
  eps_row <- eps_row && has_col("eps")
  # pvals: one list(ea = , us = ) per block of four group columns (EA 1, EA 2, US 1, US 2), or one list(one = ) per block of
  # two group columns of a single survey; a single such list is one block. With several blocks (e.g. gender | age) they
  # stand next to each other, separated by a wider gap.
  if (!is.null(pvals) && any(c("ea", "us", "one") %in% names(pvals))) pvals <- list(pvals)
  nb <- if (is.null(pvals)) 1L else length(pvals)
  pv_sub <- lapply(pvals, function(b) intersect(c("ea", "us", "one"), names(b)))   # survey parts of each block, in column order
  stopifnot(is.null(pvals) || nc == 2L * sum(lengths(pv_sub)), !direction || (nc == 4L && nb == 1L))

  fmt_num <- function(x, d) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(x, format = "f", digits = d)
  fmt_int <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) "" else formatC(as.integer(x), format = "d", big.mark = ",")
  # significance stars: two-sided test (normal approximation, as for the group-difference tests) of estimate = 0
  star_of <- function(est, se) {
    if (!stars || is.na(est) || is.na(se) || se <= 0) return("")
    p <- 2 * pnorm(-abs(est / se))
    if (p < 0.01) "$^{***}$" else if (p < 0.05) "$^{**}$" else if (p < 0.1) "$^{*}$" else ""
  }
  est_se  <- function(r, est, se) {
    if (is.na(r[[est]])) "" else paste0("\\makecell{", fmt_num(r[[est]], 3), star_of(r[[est]], r[[se]]),
                                        " \\\\ (", fmt_num(r[[se]], 3), ")}")
  }
  fmt_period <- function(p) if (is.na(p) || !nzchar(p)) "" else p
  # "Y" if the two groups are ranked in the same direction in the EA (columns 1, 2) and the US (columns 3, 4)
  agree_of <- function(key) {
    if (is.null(key)) return("")
    v <- vapply(cols, function(c) as.numeric(c$row[[key]]), numeric(1))
    d <- c(v[1L] - v[2L], v[3L] - v[4L])
    if (anyNA(d) || any(d == 0)) "" else if (sign(d[1L]) == sign(d[2L])) "Y" else ""
  }
  fmt_p <- function(p) if (is.null(p) || length(p) == 0L || is.na(p)) "" else if (p < 0.001) "$<$0.001" else formatC(p, format = "f", digits = 3)
  # displayed columns: data columns (integer index into cols) and, with pvals, a p-value column ("ea<k>" / "us<k>" /
  # "one<k>" for block k) after the two group columns of each survey
  # an empty column "gap" separates every further block from the block before it
  disp <- list(); last_col <- integer(0)   # last_col: the data column left of each p-value column
  if (is.null(pvals)) disp <- as.list(seq_len(nc)) else {
    o <- 0L
    for (k in seq_len(nb)) {
      if (k > 1L) disp <- c(disp, list("gap"))
      for (s in pv_sub[[k]]) {
        nm <- paste0(s, k)
        disp <- c(disp, list(o + 1L, o + 2L, nm))
        last_col[nm] <- o + 2L
        o <- o + 2L
      }
    }
  }
  is_gap <- vapply(disp, identical, logical(1), "gap")
  cell_of <- function(b, dc) {
    if (is.numeric(dc)) b$f(cols[[dc]]) else if (identical(dc, "gap") || is.null(b$key)) "" else
      fmt_p(pvals[[as.integer(sub("^[a-z]+", "", dc))]][[sub("[0-9]+$", "", dc)]][[paste0("p_", b$key)]])
  }
  # data column whose survey label a displayed column carries (a p-value column takes the one of the group column before it)
  col_of_disp <- function(dc) if (is.numeric(dc)) dc else last_col[[dc]]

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
    list(lab = paste0("$", sigma_label, "$"), f = function(c) est_se(c$row, "sigma", "se_sigma"), key = "sigma")
  )
  # the quantities backed out from the steady state alone (no optimality) follow sigma_pi^2, set off by a rule;
  # lambda, which needs optimality, closes the table
  if (nu_row || eps_row)
    body <- c(body, list("midrule"))
  if (nu_row)
    body <- c(body, list(list(
      lab = paste0("$\\hat{\\sigma}_\\nu^2 = ", sigma_label, "(1{-}\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2))$"),
      f = function(c) est_se(c$row, "nu", "se_nu"), key = "nu")))
  if (eps_row)
    body <- c(body, list(list(
      lab = paste0("$\\hat{\\sigma}_\\varepsilon^2 = ", sigma_label, "\\hat{c}_1/\\hat{c}_2$"),
      f = function(c) est_se(c$row, "eps", "se_eps"), key = "eps")))
  body <- c(body, list(
    "midrule",
    list(lab = paste0("$\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1{+}\\hat{c}_2)", sigma_label, "$"),
         f = function(c) est_se(c$row, "lambda", "se_lambda"), key = "lambda")))
  # the sample-period row is left out if no column carries a period (then the caption states it)
  if (any(nzchar(vapply(cols, function(c) fmt_period(c$period), character(1)))))
    body <- c(body, list("midrule", list(lab = "Sample period", f = function(c) fmt_period(c$period), merge = TRUE)))

  tops    <- vapply(disp, function(dc) if (identical(dc, "gap")) "" else tex_label(cols[[col_of_disp(dc)]]$top), character(1))
  # two-word group labels ("low income", "no college") are broken into two lines so that the columns stay narrow
  break_label <- function(x) {
    w <- strsplit(x, " ", fixed = TRUE)[[1L]]
    if (length(w) == 2L) paste0("\\makecell{", paste(w, collapse = " \\\\ "), "}") else x
  }
  headers <- vapply(disp, function(dc) if (is.numeric(dc)) break_label(tex_label(cols[[dc]]$header)) else
    if (identical(dc, "gap")) "" else "$p$-value", character(1))

  # cells of a row that is shown once per survey: if all data columns of a survey (same `top`) carry the same text, the
  # text is centred over the survey's columns (\multicolumn), otherwise the cells are shown separately
  merged_cells <- function(b) {
    runs   <- rle(tops)
    ends   <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
    unlist(lapply(seq_along(ends), function(r) {
      idx  <- starts[r]:ends[r]
      vals <- vapply(disp[idx], function(dc) if (is.numeric(dc)) b$f(cols[[dc]]) else "", character(1))
      uq   <- unique(vals[nzchar(vals)])
      if (length(uq) == 1L && length(idx) > 1L) paste0("\\multicolumn{", length(idx), "}{c}{", uq, "}") else vals
    }))
  }

  if (!anyDuplicated(tops)) {
    hdr <- paste0(" & ", paste0("\\textbf{", tops, "}", collapse = " & "),
                  if (direction) " & \\textbf{Direction agreement}", " \\\\")
  } else {
    runs  <- rle(tops)
    ends  <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
    h1    <- paste0(" & ", paste0("\\multicolumn{", runs$lengths, "}{c}{", ifelse(nzchar(runs$values), paste0("\\textbf{", runs$values, "}"), ""), "}", collapse = " & "),
                    if (direction) " & \\textbf{Direction}", " \\\\")
    keep  <- nzchar(runs$values)   # no rule under the empty gap columns
    cmid  <- paste0("\\cmidrule(lr){", starts[keep] + 1L, "-", ends[keep] + 1L, "}", collapse = "")
    hdr   <- c(h1, cmid, paste0(" & ", paste(headers, collapse = " & "),
                                if (direction) " & \\textbf{agreement}", " \\\\"))
  }

  lines_body <- character(0)
  for (i in seq_along(body)) {
    b <- body[[i]]
    if (identical(b, "midrule")) {
      lines_body <- c(lines_body, "\\midrule")
    } else {
      cells <- if (isTRUE(b$merge)) merged_cells(b) else vapply(disp, function(dc) cell_of(b, dc), character(1))
      lines_body <- c(lines_body, paste0(b$lab, " & ", paste(cells, collapse = " & "),
                                              if (direction) paste0(" & ", agree_of(b$key)), " \\\\"))
      nxt <- if (i < length(body)) body[[i + 1L]] else "midrule"
      if (!identical(nxt, "midrule")) lines_body <- c(lines_body, "\\addlinespace[0.4em]")
    }
  }

  note_text <- paste(c(note, if (stars) paste0(
    "$^{*}p<0.1$, $^{**}p<0.05$, $^{***}p<0.01$ (two-sided test against zero).")),
    collapse = " ")

  cspec <- rep("c", length(disp) + direction)
  cspec[which(is_gap)] <- "@{}p{3em}@{}"   # empty column between two blocks
  col_spec <- paste0("l", paste(cspec, collapse = ""))
  lines <- c(
    paste0("\\begin{table}[", placement, "]"),
    "\\centering",
    paste0("\\caption{\\label{", label, "}", caption, "}"),
    "\\begingroup",
    paste0("\\setlength{\\tabcolsep}{", if (is.null(pvals)) "5pt" else "3pt", "}"),   # tables with p-value columns are wider
    if (!isFALSE(resize)) c(
      if (identical(resize, "fill")) "\\resizebox{\\linewidth}{!}{%"   # scale to the line width, enlarging if needed
      else "\\resizebox{\\ifdim\\width>\\linewidth\\linewidth\\else\\width\\fi}{!}{%",   # shrink to the line width, never enlarge
      "\\fontsize{8}{10}\\selectfont")
    else if (is.null(pvals)) "\\small" else "\\footnotesize",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr,
    "\\midrule",
    lines_body,
    "\\bottomrule",
    if (!isFALSE(resize)) "\\end{tabular}%" else "\\end{tabular}",
    if (!isFALSE(resize)) "}",
    "\\endgroup",
    if (!is.null(note) || stars) c("\\vspace{0.5em}", paste0("\\parbox{\\linewidth}{\\footnotesize \\textit{Note:} ", note_text, "}")),
    "\\end{table}"
  )

  out <- paste(lines, collapse = "\n")
  if (!is.null(file)) cat(out, file = file)
  invisible(out)
}
