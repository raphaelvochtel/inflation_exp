#### 03_assemble.R: joint EA / US result tables and plots ####
# Needs res_EA and res_US (and the helpers) in the session; writes everything into out_dir.
#   tab_<kind>_<population|gender|age|quint|educ>.tex   five joint tables per specification (EA | US columns, sample
#                                                        period in the last row; population table: the US shown for the
#                                                        full sample and for the two disjoint windows of tw_us)
#   gamma_differences_<kind>.png                        decomposition of "high - low" differences, EA above US
#   tab_us_groups_w1.tex                                US 2013--2019 only: the four group comparisons (iv9) with p-values in one table
#   tab_unit.tex                                       country (EA) / region (US) robustness
#   desc_stats.tex                                      descriptive statistics, EA and US blocks
# kinds: main (iv9), iv6 ("false" iv6, same sample), tenure, rounding, indiv (iv9, SEs clustered by individual only),
#        core, foodenergy (iv9 with core / food + energy inflation as the regressor; only if run_alt_infl; the US windows of the population table: population row only).

stopifnot(exists("res_EA"), exists("res_US"))

period_ea    <- res_EA$meta$sample_label
period_us    <- res_US$meta$sample_label

only <- function(est, sp) est[est$spec == sp, ]

# US estimates per time window for the population table (after the full-sample column): name = sub-header = calendar
# years of the window's observations, get = function of one element of res_US$bywindow returning the long estimates
us_by_window <- function(get) {
  bw <- res_US$bywindow
  setNames(lapply(bw, function(b) list(est = get(b), period = b$label)), vapply(bw, function(b) b$label, character(1)))
}


#### Notes ####

note_defs <- paste0("$\\hat{\\rho}_\\pi$, $\\hat{\\sigma}^2_\\pi$, $\\hat{\\tilde{\\lambda}}$",
                    if (show_sigma_nu)  ", $\\hat{\\sigma}^2_\\nu$",
                    if (show_sigma_eps) ", $\\hat{\\sigma}^2_\\varepsilon$")
note_defs <- sub(", ([^,]*)$", " and \\1", note_defs)   # "a, b, c" -> "a, b and c"
note_common <- paste0(
  "Standard errors in parentheses, clustered two-way by individual and country-wave. Estimator, instrument and the ",
  "definitions of ", note_defs, ": Section \\ref{sec:estimation}. ",
  "Sample and group definitions: Section \\ref{sec:data}."
)

note_iv9 <- note_common
note_iv6 <- paste0("Instrument $E_{t-6}$ instead of $E_{t-9}$ (contaminated by measurement error). ", note_common)
note_tenure <- paste0("Adds the change in log survey tenure as a control. ", note_common)
note_rounding <- paste0(
  "$\\hat{\\sigma}^2_{\\mathrm{round}}$ (rounding-based proxy) replaces the bin-based uncertainty; ",
  "$\\hat{\\tilde{\\lambda}}$ is recomputed. ", note_common
)

note_indiv <- paste0(
  "Standard errors in parentheses, clustered by individual only (the main tables cluster two-way by individual and ",
  "country-wave / wave); the standard errors of $\\hat{\\sigma}^2_\\pi$ treat respondents as independent. ",
  "Estimator, instrument and definitions: Section \\ref{sec:estimation}. Sample and group definitions: Section \\ref{sec:data}."
)

note_se_alt <- "Standard errors in parentheses, clustered two-way by individual and country-wave."
note_core <- paste0(
  "Core inflation (EA: HICP excluding energy, food, alcohol and tobacco; US: CPI-U excluding food and energy) replaces ",
  "headline inflation in the regressor. ", note_se_alt
)
note_foodenergy <- paste0(
  "Weighted average of food and energy inflation (weights ", sprintf("%.2f and %.2f", w_food[["EA"]], 1 - w_food[["EA"]]),
  " in the EA, ", sprintf("%.2f and %.2f", w_food[["US"]], 1 - w_food[["US"]]),
  " in the US) replaces headline inflation in the regressor. ", note_se_alt
)

sigma_std   <- "\\hat{\\sigma}_\\pi^2"
sigma_round <- "\\hat{\\sigma}^2_{\\mathrm{round}}"


#### Tables and plots per specification ####

kinds <- list(
  main = list(
    ea = only(res_EA$main$est, "iv9"), us = only(res_US$main$est, "iv9"),
    tea = only(res_EA$main$tests, "iv9"), tus = only(res_US$main$tests, "iv9"),
    us_w = us_by_window(function(b) only(b$main$est, "iv9")),
    caption = "Estimation Results", note = note_iv9, sigma_label = sigma_std
  ),
  iv6 = list(
    ea = only(res_EA$main$est, "iv6"), us = only(res_US$main$est, "iv6"),
    tea = only(res_EA$main$tests, "iv6"), tus = only(res_US$main$tests, "iv6"),
    us_w = us_by_window(function(b) only(b$main$est, "iv6")),
    caption = "Estimation Results with $E_{t-6}$ as Instrument (Same Sample, Measurement-Error-Biased)",
    note = note_iv6, sigma_label = sigma_std
  ),
  tenure = list(
    ea = res_EA$robust$tenure$est, us = res_US$robust$tenure$est,
    tea = res_EA$robust$tenure$tests, tus = res_US$robust$tenure$tests,
    us_w = us_by_window(function(b) b$tenure$est),
    caption = "Estimation Results Controlling for Survey Tenure", note = note_tenure, sigma_label = sigma_std
  ),
  rounding = list(
    ea = res_EA$robust$rounding$est, us = res_US$robust$rounding$est,
    tea = res_EA$robust$rounding$tests, tus = res_US$robust$rounding$tests,
    us_w = us_by_window(function(b) b$rounding$est),
    caption = "Estimation Results with Rounding-Based Uncertainty", note = note_rounding, sigma_label = sigma_round
  ),
  indiv = list(
    ea = res_EA$robust$indiv$est, us = res_US$robust$indiv$est,
    tea = res_EA$robust$indiv$tests, tus = res_US$robust$indiv$tests,
    us_w = NULL,   # single US column (full sample) in the population table
    caption = "Estimation Results with Standard Errors Clustered by Individual Only", note = note_indiv,
    sigma_label = sigma_std
  )
)

if (!is.null(res_EA$robust$infl) && !is.null(res_US$robust$infl)) {   # inflation robustness (run_alt_infl)
  alt_kinds <- list(
    core       = list(caption = "Estimation Results with Core Inflation", note = note_core),
    foodenergy = list(caption = "Estimation Results with Food and Energy Inflation", note = note_foodenergy)
  )
  for (k in names(alt_kinds))
    kinds[[k]] <- list(
      ea = res_EA$robust$infl[[k]]$est, us = res_US$robust$infl[[k]]$est,
      tea = res_EA$robust$infl[[k]]$tests, tus = res_US$robust$infl[[k]]$tests,
      us_w = us_by_window(function(b) b$infl[[k]]$est),
      caption = alt_kinds[[k]]$caption, note = alt_kinds[[k]]$note, sigma_label = sigma_std
    )
}

for (k in names(kinds)) {
  kk <- kinds[[k]]
  write_joint_tables(kk$ea, kk$us, kk$us_w, period_ea, period_us,
                     kind = k, caption_stub = kk$caption, note = kk$note, sigma_label = kk$sigma_label,
                     out_dir = out_dir, tests_ea = kk$tea, tests_us = kk$tus,
                     placement = if (k == "main") "tp" else "!ht")   # robustness tables (appendix): here if there is room, else top of the next page
  if (k != "indiv")   # no decomposition plot for the individual-clustering table (only the tables are wanted)
    plot_gamma_differences_joint(kk$ea, kk$us, file.path(out_dir, paste0("gamma_differences_", k, ".png")))
}

#### US 2013--2019: all four group comparisons in one table ####

# first US window (tw_us$w1), main specification, with the group-difference tests; wide: landscape page, fixed placement
w1_us     <- res_US$bywindow$w1
est_w1    <- only(w1_us$main$est, "iv9")
tests_w1  <- only(w1_us$main$tests, "iv9")
split_top <- c(gender = "Gender", age = "Age", quint = "Income", educ = "Education")
cols_w1 <- list(); pv_w1 <- list()
for (s in names(split_top)) {
  for (l in unname(binary_labels[[paste0(s, "_var")]]))
    cols_w1[[length(cols_w1) + 1L]] <- list(top = split_top[[s]], header = l, period = "",
                                            row = est_w1[est_w1$split == s & est_w1$label == l, ][1L, ])
  pv_w1[[length(pv_w1) + 1L]] <- list(one = tests_w1[tests_w1$split == s, ][1L, ])
}
make_joint_tex_table(
  cols_w1, file = file.path(out_dir, "tab_us_groups_w1.tex"),
  caption = paste0("Estimation Results by Group: US, ", w1_us$label), label = "tab:us_groups_w1",
  note = paste0("Standard errors in parentheses, clustered two-way by individual and wave. $p$-value: test of equal ",
                "estimates across the two groups."),
  resize = "fill", pvals = pv_w1, placement = "H"
)


#### Rounding propensities ####

write_rounding_props_table(
  props_ea = res_EA$robust$rounding$props, props_us = res_US$robust$rounding$props,
  file = file.path(out_dir, "rounding_propensities.tex"),
  note_text = paste0(
    "\\textit{Note:} Share of a respondent's non-zero 12-month-ahead point forecasts that are divisible by the grid value ",
    "(raw) and net of double counting across grid levels (corrected), averaged over respondents (Ind.), see ",
    "\\textcite{binder_measuring_2017}. $\\hat{\\sigma}^2_{\\text{round}} = \\sum_k \\tilde{p}_{k}\\,\\text{qoq}(k)^2/12$ with the ",
    "corrected propensities $\\tilde{p}_{k}$, the grid values $k$ converted to the quarter-on-quarter scale, averaged over respondents."
  )
)


#### Country robustness (EA countries, US as last column) ####

write_unit_table(
  unit_ea = res_EA$robust$unit, est_us = only(res_US$eaperiod$main$est, "iv9"),
  period_ea = period_ea, period_us = res_US$eaperiod$label,
  file = file.path(out_dir, "tab_unit.tex"),
  caption = "Estimation Results by Country", label = "tab:unit",
  note = paste0("Main specification estimated separately within each country (Rest of EA = all other countries); ",
                "the US column is the national estimate for the EA sample period (up to the end of the SCE data). ", note_common)
)


#### Descriptive statistics, EA and US blocks ####

make_desc_stats_tex_table(
  list("Euro area (CES)" = res_EA$desc, "United States (SCE)" = res_US$desc),
  caption = "Descriptive Statistics: 1-Year Ahead Inflation Expectations and Beliefs",
  file = file.path(out_dir, "desc_stats.tex"),
  note_text = paste0(
    "\\textit{Note:} Respondent-waves entering the regressions with a valid bin answer. $N$: respondent-waves; ",
    "Ind.: respondents. Point forecast: 12-month-ahead expectation in \\% (EA: C1120, US: Q8v2part2); w/in-Std: mean ",
    "within-individual standard deviation. $\\mu_{it}$, $\\sigma_{it}$: mean and standard deviation of the bin distribution ",
    "(EA: C1150/C1152, US: Q9), computed as in Section \\ref{sec:pred_variance_est} on the annual scale, averaged over all ",
    "respondent-waves; w/in-Std: mean within-individual standard deviation of $\\sigma_{it}$."
  )
)

cat("Joint tables and plots written to", out_dir, "\n")
cat(length(list.files(out_dir, pattern = "^tab_.*\\.tex$")), "tables,",
    length(list.files(out_dir, pattern = "^gamma_differences_.*\\.png$")), "gamma-difference plots\n")
