#### 03_assemble.R: joint EA / US result tables and plots ####
# Needs res_EA and res_US (and the helpers) in the session; writes everything into out_dir.
#   tab_<kind>_<population|gender|age|quint|educ>.tex   five joint tables per specification (EA | US columns, sample
#                                                        period in the last row; population table with an extra
#                                                        "US (EA period)" column where available)
#   gamma_differences_<kind>.png                        decomposition of "high - low" differences, EA above US
#   tab_unit.tex                                        country (EA) / region (US) robustness
#   desc_stats.tex                                      descriptive statistics, EA and US blocks
# kinds: main (iv9), iv6 ("false" iv6, same sample), tenure, rounding, window_<name> (tables only; plots not defined
# for windows).

stopifnot(exists("res_EA"), exists("res_US"))

period_ea    <- res_EA$meta$sample_label
period_us    <- res_US$meta$sample_label
period_us_ea <- res_US$eaperiod$label

only <- function(est, sp) est[est$spec == sp, ]


#### Notes ####

note_common <- paste0(
  "The model is quarterly, estimated with monthly observations. $\\hat{c}_1$, $\\hat{c}_2$: coefficients of the ",
  "first-differenced equation; cluster-robust first-stage $F$ of the instrument; $n$: observations; Individuals: distinct respondents. ",
  "$\\hat{\\gamma} = \\hat{c}_2/(\\hat{c}_1+\\hat{c}_2)$ is the Kalman attention parameter, $\\hat{\\rho}_\\pi = \\hat{c}_1+\\hat{c}_2$ ",
  "the perceived persistence of inflation. $\\hat{\\tilde{\\lambda}} = 2\\hat{c}_1(\\hat{c}_1+\\hat{c}_2)\\hat{\\sigma}^2$ is the implied ",
  "structural information cost. The uncertainty $\\hat{\\sigma}^2_\\pi$ is the group average of individual prior variances from ",
  "the probabilistic bin questions (EA: C1150/C1152, US: Q9). Standard errors in parentheses, clustered two-way by ",
  "individual and survey wave (EA: country-wave cell, US: wave; delta method for derived quantities). Income: below/above the median (EA: the middle quintile is assigned to ",
  "the two halves at random, US: the bracket at the median); age: below/above 50; education: college = tertiary education ",
  "(EA) / bachelor's degree or more (US). Sample period: calendar years covered by the sample; the first year enters ",
  "only through the lagged expectations. US (EA period): US sample restricted to the EA sample period."
)

note_iv9 <- paste0(
  "Individual fixed effects removed by first-differencing; $E_{t-9}$ is the instrument for $\\Delta_3 E_{t-3}$ ",
  "(robust to measurement error and Nickell bias). ", note_common
)
note_iv6 <- paste0(
  "Same sample and specification as the main table, but $E_{t-6}$ is the instrument. It is contaminated by ",
  "measurement error ($\\hat{c}_1$ biased downward, $\\hat{\\gamma}$ upward). ", note_common
)
note_tenure <- paste0(
  "Main specification with the change in log survey tenure, $\\log(\\text{tenure}_t)-\\log(\\text{tenure}_{t-3})$, as ",
  "additional regressor; instrument $E_{t-9}$. ", note_common
)
note_rounding <- paste0(
  "Main specification (identical $\\hat{c}_1$, $\\hat{c}_2$), but $\\hat{\\sigma}^2_{\\mathrm{round}}$ replaces the bin-based ",
  "uncertainty: individual share of rounded 12-month point forecasts (following Binder, 2017) mapped into a uniform-interval ",
  "variance; $\\hat{\\tilde{\\lambda}}$ is recomputed with it. ", note_common
)
note_window <- paste0(
  "Main specification estimated on one sample window (waves of the dependent observation); instrument $E_{t-9}$. ",
  note_common
)

sigma_std   <- "\\hat{\\sigma}_\\pi^2"
sigma_round <- "\\hat{\\sigma}^2_{\\mathrm{round}}"


#### Tables and plots per specification ####

kinds <- list(
  main = list(
    ea = only(res_EA$main$est, "iv9"), us = only(res_US$main$est, "iv9"),
    tea = only(res_EA$main$tests, "iv9"), tus = only(res_US$main$tests, "iv9"),
    us_ea = only(res_US$eaperiod$main$est, "iv9"),
    caption = "Estimation Results", note = note_iv9, sigma_label = sigma_std
  ),
  iv6 = list(
    ea = only(res_EA$main$est, "iv6"), us = only(res_US$main$est, "iv6"),
    tea = only(res_EA$main$tests, "iv6"), tus = only(res_US$main$tests, "iv6"),
    us_ea = only(res_US$eaperiod$main$est, "iv6"),
    caption = "Estimation Results with $E_{t-6}$ as Instrument (Same Sample, Measurement-Error-Biased)",
    note = note_iv6, sigma_label = sigma_std
  ),
  tenure = list(
    ea = res_EA$robust$tenure$est, us = res_US$robust$tenure$est,
    tea = res_EA$robust$tenure$tests, tus = res_US$robust$tenure$tests,
    us_ea = res_US$eaperiod$tenure$est,
    caption = "Estimation Results Controlling for Survey Tenure", note = note_tenure, sigma_label = sigma_std
  ),
  rounding = list(
    ea = res_EA$robust$rounding$est, us = res_US$robust$rounding$est,
    tea = res_EA$robust$rounding$tests, tus = res_US$robust$rounding$tests,
    us_ea = res_US$eaperiod$rounding$est,
    caption = "Estimation Results with Rounding-Based Uncertainty", note = note_rounding, sigma_label = sigma_round
  )
)

for (k in names(kinds)) {
  kk <- kinds[[k]]
  write_joint_tables(kk$ea, kk$us, kk$us_ea, period_ea, period_us, period_us_ea,
                     kind = k, caption_stub = kk$caption, note = kk$note, sigma_label = kk$sigma_label,
                     out_dir = out_dir, tests_ea = kk$tea, tests_us = kk$tus)
  plot_gamma_differences_joint(kk$ea, kk$us, file.path(out_dir, paste0("gamma_differences_", k, ".png")))
}

# Sample windows: tables only (the EA and US windows cover different calendar periods)
win_names <- intersect(unique(res_EA$robust$windows$est$window), unique(res_US$robust$windows$est$window))
for (w in win_names) {
  write_joint_tables(
    est_ea = res_EA$robust$windows$est[res_EA$robust$windows$est$window == w, ],
    est_us = res_US$robust$windows$est[res_US$robust$windows$est$window == w, ],
    period_ea = res_EA$robust$windows$windows$label[res_EA$robust$windows$windows$window == w],
    period_us = res_US$robust$windows$windows$label[res_US$robust$windows$windows$window == w],
    kind = paste0("window_", w), caption_stub = paste0("Estimation Results, Sample Window ", w),
    note = note_window, sigma_label = sigma_std, out_dir = out_dir,
    tests_ea = res_EA$robust$windows$tests[res_EA$robust$windows$tests$window == w, ],
    tests_us = res_US$robust$windows$tests[res_US$robust$windows$tests$window == w, ]
  )
}


#### Rounding propensities ####

write_rounding_props_table(
  props_ea = res_EA$robust$rounding$props, props_us = res_US$robust$rounding$props,
  main_ea = only(res_EA$main$est, "iv9"), main_us = only(res_US$main$est, "iv9"),
  file = file.path(out_dir, "rounding_propensities.tex"),
  note_text = paste0(
    "\\textit{Note:} Raw rounding propensities are the share of non-zero 12-month-ahead point-forecast responses ",
    "(EA: C1120, US: Q8v2part2) divisible by the given grid value. Corrected propensities remove double-counting ",
    "across grid levels, e.g.\\ a response divisible by 10 is trivially also divisible by 5, 2, 1 and 0.5 ",
    "(see \\textcite{binder_measuring_2017}). ",
    "$\\hat{\\sigma}^2_{\\text{round}} = \\sum_k \\tilde{p}_{k} \\cdot k^2/12$ is the group-average implied ",
    "variance of a uniform distribution over each respondent's typical rounding interval -- the ",
    "rounding-based stand-in for $\\hat{\\sigma}_\\pi^2$ used in Tables \\ref{tab:rounding_population}--\\ref{tab:rounding_educ}. ",
    "$\\hat{\\sigma}^2_{\\text{round}}/\\hat{\\sigma}_\\pi^2$ is the ratio of the rounding-based stand-in to the ",
    "bin-based $\\hat{\\sigma}_\\pi^2$ of the main results (Tables \\ref{tab:main_population}--\\ref{tab:main_educ}) for the ",
    "same group, i.e.\\ the implied scaling factor between the two variance proxies. ",
    "All moments are simple (unweighted) group means over AH-sample individuals."
  )
)


#### Country (EA) / region (US) robustness ####

write_unit_table(
  unit_ea = res_EA$robust$unit, unit_us = res_US$robust$unit,
  period_ea = period_ea, period_us = period_us,
  file = file.path(out_dir, "tab_unit.tex"),
  caption = "Estimation Results by Country (EA) and Census Region (US)", label = "tab:unit",
  note = paste0("Main specification (instrument $E_{t-9}$) estimated separately within each country (EA; Rest of EA = all ",
                "other countries) and each Census region (US). ", note_common)
)


#### Descriptive statistics, EA and US blocks ####

make_desc_stats_tex_table(
  list("Euro area (CES)" = res_EA$desc, "United States (SCE)" = res_US$desc),
  caption = "Descriptive Statistics: 1-Year Ahead Inflation Expectations and Beliefs",
  file = file.path(out_dir, "desc_stats.tex"),
  note_text = paste0(
    "\\textit{Note:} Filtered estimation samples, not the raw surveys (EA: 1,374,302 respondent-waves of 168,388 respondents; ",
    "US: 186,660 respondent-waves of 24,592 respondents): respondents with at least one valid Anderson-Hsiao observation, ",
    "and the respondent-waves entering the regressions (waves $t$, $t-3$, $t-6$, $t-9$ of the retained observations) with a ",
    "valid bin answer and a point forecast between $-40\\%$ and $60\\%$. $N$: respondent-waves; Ind.: distinct respondents. ",
    "\\textit{Point Forecast}: 12-month-ahead inflation expectation (EA: C1120, US: Q8v2part2). Mean, Std, Q25, Q50, Q75: ",
    "cross-sectional moments; w/in-Std: mean within-individual standard deviation across waves. ",
    "\\textit{Probabilistic Bin}: EA: C1150 (waves 1--30) / C1152 (waves 31+), US: Q9. $\\mu_\\pi$: cross-sectional mean of the ",
    "individual bin-distribution means; $\\sigma_\\pi$: cross-sectional mean of the individual bin-distribution standard ",
    "deviations; w/in-Std in $\\sigma_\\pi$: mean within-individual standard deviation of $\\sigma_\\pi$."
  )
)

cat("Joint tables and plots written to", out_dir, "\n")
cat(length(list.files(out_dir, pattern = "^tab_.*\\.tex$")), "tables,",
    length(list.files(out_dir, pattern = "^gamma_differences_.*\\.png$")), "gamma-difference plots\n")
