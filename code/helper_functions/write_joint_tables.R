# Writes the three joint EA / US tables of one specification: population, gender + age, income + education.
#   est_ea, est_us   long estimates (estimate_spec()$est, already restricted to one spec, e.g. spec == "iv9")
#   us_windows       named list of additional US columns of the population table, one element per time window:
#                    list(est = long estimates of the window, period = sample-period text, shown in the last row).
#                    NULL = a single US column with the full-sample estimates (est_us)
#   period_*         sample-period texts ("Jan. 2021--Sep. 2026")
#   kind             file / label stem: tab_<kind>_<population|gender_age|quint_educ>.tex
#   caption_stub     caption start ("Estimation Results"); the split name is appended
#   tests_ea, tests_us  group-difference tests (estimate_spec()$tests, already restricted to the same spec / window as the
#                    estimates); NULL = no p-value columns in the split tables
# Population table: one EA column and, for the US, the full-sample column and (us_windows) one column per time window
# (e.g. "2013--2019" and "2020--2025"). With several US columns the header has two rows: EA | US spanning the
# column numbers (1) EA, (2) to (4) US; the periods are in the "Sample period" row.
# Split tables (one per pair, tab_<kind>_gender_age.tex and tab_<kind>_quint_educ.tex): for each split EA | US (full
# sample) with two group columns and a p-value column each; the two splits stand next to each other with a gap between them
# (wide: put it on a landscape page, it is scaled to the line width; fixed placement "H"). The population table floats
# (placement "tp"; `placement = "!ht"` = here if there is room, used for the appendix tables).
write_joint_tables <- function(est_ea, est_us, us_windows = NULL, period_ea, period_us,
                               kind, caption_stub, note = NULL, sigma_label = "\\hat{\\sigma}_\\pi^2", out_dir,
                               tests_ea = NULL, tests_us = NULL, placement = "tp") {
  col_of <- function(est, split, label, top, header, period) {
    r <- est[est$split == split & est$label == label, ][1L, ]
    list(top = top, header = header, row = r, period = period)
  }

  # with several US columns all columns are numbered (1), (2), ...: EA = (1), US = (2) onwards
  pop_cols <- list(col_of(est_ea, "population", "combined", "EA", if (is.null(us_windows)) "" else "(1)", period_ea))
  if (is.null(us_windows)) {
    pop_cols[[2L]] <- col_of(est_us, "population", "combined", "US", "", period_us)
  } else {
    pop_cols[[2L]] <- col_of(est_us, "population", "combined", "US", "(2)", period_us)
    for (nm in names(us_windows))
      pop_cols[[length(pop_cols) + 1L]] <-
        col_of(us_windows[[nm]]$est, "population", "combined", "US", paste0("(", length(pop_cols) + 1L, ")"),
               us_windows[[nm]]$period)
  }

  make_joint_tex_table(pop_cols, file = file.path(out_dir, paste0("tab_", kind, "_population.tex")),
                       caption = paste0(caption_stub, ": Population"),
                       label = paste0("tab:", kind, "_population"), note = note, sigma_label = sigma_label,
                       placement = placement)

  split_titles <- c(gender = "Gender", age = "Age", quint = "Income", educ = "Education")
  with_p <- !is.null(tests_ea) && !is.null(tests_us)
  note_split <- if (is.null(note)) NULL else paste0(
    note, if (with_p) " $p$-value: test of equal estimates across the two groups.")
  # two splits per table, the first on the left, the second on the right of a gap
  pairs <- list(gender_age = c("gender", "age"), quint_educ = c("quint", "educ"))
  stopifnot(setequal(unlist(pairs), binary_splits))
  for (nm in names(pairs)) {
    cols <- list(); pv <- list()
    for (s in pairs[[nm]]) {
      labs <- unname(binary_labels[[paste0(s, "_var")]])
      cols <- c(cols, lapply(labs, function(l) col_of(est_ea, s, l, "EA", l, period_ea)),
                lapply(labs, function(l) col_of(est_us, s, l, "US", l, period_us)))
      if (with_p) pv[[length(pv) + 1L]] <- list(ea = tests_ea[tests_ea$split == s, ][1L, ],
                                                us = tests_us[tests_us$split == s, ][1L, ])
    }
    make_joint_tex_table(cols, file = file.path(out_dir, paste0("tab_", kind, "_", nm, ".tex")),
                         caption = paste0(caption_stub, ": ", paste(split_titles[pairs[[nm]]], collapse = " and ")),
                         label = paste0("tab:", kind, "_", nm), note = note_split, sigma_label = sigma_label,
                         resize = "fill", pvals = if (with_p) pv, placement = "H")   # wide tables: own landscape page, scaled to the line width
  }
  invisible(NULL)
}
