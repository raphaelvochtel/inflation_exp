# LaTeX table of the raw and corrected rounding propensities and of the rounding-based sigma^2 stand-in by group, in the
# layout of the descriptive-statistics table: Euro area block above US block, one panel per split, groups indented.
#   props_ea, props_us: rounding_props_by_group() output (res_*$robust$rounding$props), one row per (split, label)
#   note_text:          LaTeX of the table note (without the surrounding parbox)
write_rounding_props_table <- function(props_ea, props_us, file,
                                       caption = "Raw and Corrected Rounding Propensities by Group",
                                       label = "tab:rounding_propensities", note_text,
                                       splits = binary_splits) {
  nc   <- 17L
  fmt3 <- function(x) if (is.na(x)) "" else sprintf("%.3f", x)
  fmt_i <- function(x) if (is.na(x)) "" else formatC(as.integer(x), format = "d", big.mark = ",")
  split_titles <- c(gender = "Gender", age = "Age", quint = "Income", educ = "Education")

  col_spec <- paste0(">{\\raggedright\\arraybackslash}p{2.5cm}", paste(rep("c", nc - 1L), collapse = ""))

  # Ind. and the sigma^2 column stand outside both super-headers
  hdr1 <- paste0(
    " & & \\multicolumn{7}{c}{\\textbf{Raw Rounding Propensities}}",
    " & \\multicolumn{7}{c}{\\textbf{Corrected Rounding Propensities}} & \\\\"
  )
  cmidrules <- "\\cmidrule(lr){3-9}\\cmidrule(lr){10-16}"
  grid <- "0.5 & 1 & 2 & 2.5 & 5 & 10 & 20"
  hdr2 <- paste0(" & Ind. & ", grid, " & ", grid, " & $\\hat{\\sigma}^2_{\\text{round}}$ \\\\")

  data_row <- function(r, lbl) {
    paste0(
      lbl, " & ", fmt_i(r$n_ind), " & ",
      fmt3(r$raw_0_5),  " & ", fmt3(r$raw_1),  " & ", fmt3(r$raw_2),  " & ", fmt3(r$raw_2_5), " & ",
      fmt3(r$raw_5),    " & ", fmt3(r$raw_10), " & ", fmt3(r$raw_20), " & ",
      fmt3(r$corr_0_5), " & ", fmt3(r$corr_1), " & ", fmt3(r$corr_2), " & ", fmt3(r$corr_2_5), " & ",
      fmt3(r$corr_5),   " & ", fmt3(r$corr_10), " & ", fmt3(r$corr_20), " & ",
      fmt3(r$sigma_round_sq), " \\\\"
    )
  }
  block <- function(title, props) {
    out <- paste0("\\multicolumn{", nc, "}{l}{\\textbf{", title, "}} \\\\")
    pop <- props[props$split == "population", ]
    if (nrow(pop) == 1L) out <- c(out, data_row(pop, "Population"))
    for (s in splits) {
      g <- props[props$split == s, ]
      if (nrow(g) == 0L) next
      out <- c(out, "\\addlinespace[0.5em]", paste0("\\multicolumn{", nc, "}{l}{\\textit{", split_titles[[s]], "}} \\\\[-0.1em]"))
      for (i in seq_len(nrow(g))) out <- c(out, data_row(g[i, ], paste0("\\quad ", tex_label(g$label[i]))))
    }
    out
  }

  lines <- c(
    "\\begin{table}[H]",
    "\\centering",
    paste0("\\caption{\\label{", label, "}", caption, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    "\\fontsize{9}{11}\\selectfont",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    hdr1, cmidrules, hdr2,
    "\\midrule",
    block("Euro area (CES)", props_ea),
    "\\midrule",
    block("United States (SCE)", props_us),
    "\\bottomrule",
    "\\end{tabular}}",
    "\\vspace{0.5ex}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )
  cat(paste(lines, collapse = "\n"), file = file)
  invisible(file)
}
