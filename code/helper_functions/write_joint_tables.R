# Writes the five joint EA / US tables of one specification: population, gender, age, income, education.
#   est_ea, est_us   long estimates (estimate_spec()$est, already restricted to one spec, e.g. spec == "iv9")
#   est_us_ea        US estimates on the EA sample period; NULL = no third column in the population table
#   period_*         sample-period texts ("Jan. 2021--Sep. 2026")
#   kind             file / label stem: tab_<kind>_<population|gender|age|quint|educ>.tex
#   caption_stub     caption start ("Estimation Results"); the split name is appended
#   tests_ea, tests_us  group-difference tests (estimate_spec()$tests, already restricted to the same spec / window as the
#                    estimates); NULL = no p-value columns in the split tables
# Population table: one EA column, one US column (full US sample), optionally "US (EA period)"; no sub-headers.
# Split tables: EA | US, two group columns and a p-value column each.
write_joint_tables <- function(est_ea, est_us, est_us_ea = NULL, period_ea, period_us, period_us_ea = NULL,
                               kind, caption_stub, note = NULL, sigma_label = "\\hat{\\sigma}_\\pi^2", out_dir,
                               tests_ea = NULL, tests_us = NULL) {
  col_of <- function(est, split, label, top, header, period) {
    r <- est[est$split == split & est$label == label, ][1L, ]
    list(top = top, header = header, row = r, period = period)
  }

  pop_cols <- list(
    col_of(est_ea, "population", "combined", "EA", "EA", period_ea),
    col_of(est_us, "population", "combined", "US", "US", period_us)
  )
  if (!is.null(est_us_ea))
    pop_cols[[3L]] <- col_of(est_us_ea, "population", "combined", "US (EA period)", "US (EA period)", period_us_ea)

  make_joint_tex_table(pop_cols, file = file.path(out_dir, paste0("tab_", kind, "_population.tex")),
                       caption = paste0(caption_stub, ": Population"),
                       label = paste0("tab:", kind, "_population"), note = note, sigma_label = sigma_label)

  split_titles <- c(gender = "Gender", age = "Age", quint = "Income", educ = "Education")
  with_p <- !is.null(tests_ea) && !is.null(tests_us)
  note_split <- if (is.null(note)) NULL else paste0(
    note, " Direction agreement: Y if the EA and the US rank the two groups in the same direction (identical sign of ",
    "the difference between the two group estimates).",
    if (with_p) paste0(" $p$-value: test of equal estimates in the two groups (stacked IV regression with the joint ",
                       "clustered covariance matrix; for $\\hat{\\sigma}^2_\\pi$ and $\\hat{\\tilde{\\lambda}}$ with the bootstrap ",
                       "covariance of the group means)."))
  for (s in binary_splits) {
    labs <- unname(binary_labels[[paste0(s, "_var")]])
    cols <- c(lapply(labs, function(l) col_of(est_ea, s, l, "EA", l, period_ea)),
              lapply(labs, function(l) col_of(est_us, s, l, "US", l, period_us)))
    pv <- if (with_p) list(ea = tests_ea[tests_ea$split == s, ][1L, ], us = tests_us[tests_us$split == s, ][1L, ])
    make_joint_tex_table(cols, file = file.path(out_dir, paste0("tab_", kind, "_", s, ".tex")),
                         caption = paste0(caption_stub, ": ", split_titles[[s]]),
                         label = paste0("tab:", kind, "_", s), note = note_split, sigma_label = sigma_label,
                         direction = TRUE, pvals = pv)
  }
  invisible(NULL)
}
