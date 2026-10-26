# LaTeX table of the raw and corrected rounding propensities and of the rounding-based sigma^2 stand-in by group, EA panel
# above US panel. Adapted from make_rounding_prop_tex_table() of the previous pipeline (git history, commit 624d3e3,
# code/old_code/before_restructure_2026-10/hf_Make_Tex_Table.R).
#   props_ea, props_us: rounding_props_by_group() output (res_*$robust$rounding$props), one row per (split, label)
#   main_ea, main_us:   iv9 estimates (columns split, label, sigma): bin-based sigma_pi^2 for the ratio column
#   note_text:          LaTeX of the table note (without the surrounding parbox)
write_rounding_props_table <- function(props_ea, props_us, main_ea, main_us, file,
                                       caption = "Raw and Corrected Rounding Propensities by Group",
                                       label = "tab:rounding_propensities", note_text,
                                       splits = binary_splits) {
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

  # ratio of the stand-in to the bin-based sigma_pi^2 of the same group
  add_ratio <- function(props, main) {
    key <- paste(props$split, props$label)
    props$sigma_round_ratio <- props$sigma_round_sq / main$sigma[match(key, paste(main$split, main$label))]
    props
  }
  data_row <- function(r, lbl) {
    paste0(
      lbl, " & ",
      fmt3(r$raw_0_5),  " & ", fmt3(r$raw_1),  " & ", fmt3(r$raw_2),  " & ", fmt3(r$raw_2_5), " & ",
      fmt3(r$raw_5),    " & ", fmt3(r$raw_10), " & ", fmt3(r$raw_20), " & ",
      fmt3(r$corr_0_5), " & ", fmt3(r$corr_1), " & ", fmt3(r$corr_2), " & ", fmt3(r$corr_2_5), " & ",
      fmt3(r$corr_5),   " & ", fmt3(r$corr_10), " & ", fmt3(r$corr_20), " & ",
      fmt3(r$sigma_round_sq), " & ", fmt3(r$sigma_round_ratio), " \\\\"
    )
  }
  panel <- function(title, props, main) {
    props <- add_ratio(props, main)
    out <- c(paste0("\\multicolumn{", nc, "}{l}{\\textbf{", title, "}} \\\\[0.2em]"))
    pop <- props[props$split == "population", ]
    if (nrow(pop) == 1L) out <- c(out, data_row(pop, "Population"))
    for (s in splits) {
      g <- props[props$split == s, ]
      if (nrow(g) == 0L) next
      out <- c(out, "\\addlinespace[0.4em]")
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
    panel("Euro area (CES)", props_ea, main_ea),
    "\\midrule",
    panel("United States (SCE)", props_us, main_us),
    "\\bottomrule",
    "\\end{tabular}}",
    "\\vspace{0.5ex}",
    paste0("\\parbox{\\linewidth}{\\footnotesize ", note_text, "}"),
    "\\end{table}"
  )
  cat(paste(lines, collapse = "\n"), file = file)
  invisible(file)
}
