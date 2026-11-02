#### 02_US.R: FRBNY Survey of Consumer Expectations (United States) ####
# Needs the objects / functions of 00_master.R. Same flow as 01_EA.R:
#   1 data and panel -> 2 sample and groups -> 3 sigma_pi^2 -> 4 diagnostics and descriptive stats
#   -> 5 main estimation (iv9, "false" iv6) -> 6 robustness -> 7 results object `res_US`
# No result tables are written here; estimates are collected in `res_US` (schema: code/PLAN.md, section 4).
# US specifics: respondents stay at most 12 months (at most 3 AH observations under iv9); demographics are asked once at
# entry; price index = national CPI-U; groups of the robustness check = Census regions.

origin_us <- "2013-06"   # calendar month of wave 1 (a0030 == 1)


#### 1. Data and panel ####

# Raw SCE microdata, four non-overlapping files stacked (Jun 2013 -- Oct 2025). Column names are mapped to the CES names
# (a0010 = respondent id, a0030 = wave index, exp_infl_1y_pf = 12m-ahead point forecast, signed: deflation is negative).
if (!exists("core_us") || !all(c("Q9_bin1", "inc_raw", "educ_q36") %in% names(core_us))) {
  sce_files <- c("FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx",
                 "FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx",
                 "frbny-sce-public-microdata-20-24.xlsx",
                 "frbny-sce-public-microdata-latest.xlsx")
  sce_vars  <- c("userid", "date", "Q8v2part2", "Q32", "Q33", "Q36", "_REGION_CAT", "Q47",
                 paste0("Q9_bin", 1:10))
  core_list <- list()
  for (f in sce_files) {
    fp  <- file.path(input_us, f)
    nms <- names(read_excel(fp, skip = 1, n_max = 0, col_types = "text"))
    core_list[[f]] <- read_excel(fp, skip = 1, col_types = ifelse(nms %in% sce_vars, "text", "skip"))
  }
  core_us <- bind_rows(core_list) %>%
    transmute(
      a0010          = as.numeric(userid),
      a0030          = interval(ym(origin_us), ym(date)) %/% months(1) + 1,
      exp_infl_1y_pf = as.numeric(Q8v2part2),
      age            = as.numeric(Q32),
      gender_raw     = as.numeric(Q33),
      educ_q36       = as.numeric(Q36),   # highest degree, 1-9 (asked once, at entry)
      region_raw     = trimws(`_REGION_CAT`),
      inc_raw        = as.numeric(Q47),   # household income bracket 1-11 (asked once, at entry)
      across(all_of(paste0("Q9_bin", 1:10)), as.numeric)   # density question, probabilities in %
    ) %>%
    arrange(a0010, a0030)
  rm(core_list, sce_files, sce_vars, f, fp, nms)
}
stopifnot(!anyDuplicated(core_us[c("a0010", "a0030")]))

# Background characteristics: age (Q32), gender (Q33), education (Q36 -> _EDU_CAT) are asked only at entry, so they sit in
# one row per respondent and are carried over to all waves.
#  - Age: exact age at entry; implausible values (< 18, > 110) become NA. Groups as in the CES: 18-34, 35-49, 50-70, 71+.
#  - Gender: Q33 coding (1 = female, 2 = male) is inferred from the gender gap in inflation expectations (not from the
#    codebook); recoded to the CES convention 1 = male, 2 = female.
#  - Education: Q36 (highest degree) in three groups, the third being "college" = associate degree or more (Q36 4-8). This
#    matches the CES group 3 = ISCED 5-8 (short-cycle tertiary and above; the associate degree is the US short-cycle
#    tertiary degree). Group 1 = high school or less (Q36 1-2), group 2 = some college without a degree (Q36 3); "other"
#    (Q36 9) is missing and drops out of the sample. The NY Fed's _EDU_CAT puts associate degrees with "some college".
rec_backg <- core_us %>%
  group_by(a0010) %>%
  summarise(
    age        = first(age[!is.na(age)]),
    gender_raw = first(gender_raw[!is.na(gender_raw)]),
    educ_q36   = first(educ_q36[!is.na(educ_q36)]),
    .groups    = "drop"
  ) %>%
  mutate(
    gender_var = factor(case_when(gender_raw == 2 ~ 1L, gender_raw == 1 ~ 2L)),
    age_var    = factor(cut(age, c(18, 35, 50, 71, 111), right = FALSE, labels = FALSE)),
    educ_var   = case_when(educ_q36 %in% 1:2 ~ 1L, educ_q36 == 3 ~ 2L, educ_q36 %in% 4:8 ~ 3L)
  ) %>%
  select(a0010, gender_var, age_var, educ_var)

# Household region (a0020, analogue of the country): the _REGION_CAT a respondent reports in all waves. Respondents who
# report more than one region (movers) or none are dropped from the US sample altogether.
region_cnt <- core_us %>%
  filter(!is.na(region_raw)) %>%
  distinct(a0010, region_raw)

region_assign <- region_cnt %>%
  group_by(a0010) %>%
  filter(n() == 1L) %>%
  ungroup() %>%
  transmute(a0010, a0020 = region_raw)

n_reg_all  <- n_distinct(core_us$a0010)
n_reg_none <- n_reg_all - n_distinct(region_cnt$a0010)
n_reg_move <- n_distinct(region_cnt$a0010) - nrow(region_assign)
cat(sprintf("Respondents dropped for their region: %d without region, %d reporting more than one region (%.2f%% of %d)\n",
            n_reg_none, n_reg_move, 100 * (n_reg_none + n_reg_move) / n_reg_all, n_reg_all))

# Monthly national CPI-U, all items (FRED CPIAUCSL, seasonally adjusted by BLS); qoq-style 3-month inflation.
# Oct 2025 is missing at the source: the 3-month changes ending Oct 2025 / Jan 2026 are NA (nothing in the sample uses them).
cpi_data <- build_us_infl(file.path(input_us, "cpi_data_US.csv"), origin_us)

# Respondent-wave panel
df_comb <- core_us %>%
  filter(a0010 %in% region_assign$a0010) %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(tenure = row_number()) %>%
  filter(tenure <= max_raw_us) %>%   # keep only the first max_raw_us raw observations of each respondent
  ungroup() %>%
  select(a0010, a0030, exp_infl_1y_pf, tenure) %>%
  left_join(rec_backg,     by = "a0010") %>%
  left_join(region_assign, by = "a0010") %>%
  left_join(cpi_data,      by = "a0030")

rm(rec_backg)


#### 2. Sample and binary groups ####

ah_lookup <- make_ah_lookup(df_comb)

# One row per respondent (first observation): region, raw group variables
ind_demog <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, a0020, gender_var, age_var, educ_var)

income_half   <- assign_income_halves_brackets(core_us)
ind_demog_bin <- make_binary_demog(ind_demog, income_half)

smp <- build_ah_sample(ah_lookup, ind_demog_bin, instrument = "E_tm9")
df  <- smp$ah %>% mutate(cl_wave = a0030)   # estimation sample (iv9); the "false" iv6 uses the same observations; cl_wave = wave (national CPI, no cross-country dimension)
cat("AH obs per individual:\n")
print(table(df %>% count(a0010) %>% pull(n)))

sample_label_us <- sample_year_label(min(df$a0030), max(df$a0030), origin_us)


#### 3. Predictive variance sigma_pi^2 from the density question Q9 ####

sig_us <- compute_sigma_ind(
  df_ah    = df,
  pf_all   = df_comb %>% select(a0010, a0030, x = exp_infl_1y_pf),
  bins_all = core_us %>% select(a0010, a0030, all_of(bin_spec_us$b10$cols)),
  spec     = bin_spec_us
)
sig_us$raw <- sig_us$raw %>% mutate(cl_wave = a0030)   # wave of every raw observation (second resampling dimension of the sigma bootstrap)


#### 4. Diagnostic plots and descriptive statistics (binary groups) ####

# capped panel (first max_raw_us rows per respondent, movers dropped): longer panels are counted at the cap; no legend
# (same colours as in the EA plot)
plot_panel_depth(df_comb, smp$fd, out_dir, prefix = "US_", legend = FALSE)

# common y-axis across the obs-per-wave plots (30% headroom for the legend)
y_max_obs <- ceiling(max(count(df, a0030)$n) * 1.3 / 100) * 100

# panel with the binary group variables (for the attrition curves)
panel_bin <- df_comb %>%
  select(-any_of(c("gender_var", "age_var", "quint_var", "educ_var"))) %>%
  left_join(ind_demog_bin %>% select(a0010, gender_var, age_var, quint_var, educ_var), by = "a0010")

for (s in binary_splits) {
  sv <- paste0(s, "_var")
  plot_obs_per_wave(df, sv, binary_labels[[sv]], s, out_dir, origin = origin_us, y_max = y_max_obs,
                    prefix = "US_")
  # attrition axis cut at tenure 12, the rotation horizon of the SCE
  plot_attrition_by_split(panel_bin, sv, binary_labels[[sv]], s, out_dir, ah_ids = unique(df$a0010),
                          x_max = 12, legend_pos = c(0.03, 0.03), legend_just = c("left", "bottom"),
                          prefix = "US_")
}
rm(panel_bin, s, sv)

# raw responses behind the descriptive statistics: AH-sample observations with a valid bin answer
df_desc <- df_comb %>%
  select(a0010, a0030, exp_infl_1y_pf) %>%
  inner_join(sig_us$raw %>% select(a0010, a0030, mu_pi_ann, sd_pi_ann), by = c("a0010", "a0030")) %>%
  filter(!is.na(exp_infl_1y_pf), exp_infl_1y_pf >= lob, exp_infl_1y_pf <= upb) %>%
  left_join(ind_demog_bin %>% select(a0010, gender_var, age_var, quint_var, educ_var), by = "a0010")

desc_us <- compute_desc_stats(df_desc)
rm(df_desc)   # descriptive statistics stay in res_US$desc; the joint table is built in 03_assemble.R
cat("US diagnostic plots written to", out_dir, "\n")


#### 5. Main estimation: iv9 (main) and E_{t-6} on the same sample ("false" iv6) ####

main_us <- estimate_spec(df, sig_us$ind, sigma_raw = sig_us$raw)


#### 6. Robustness ####

# (a) region: population-level estimates within each Census region
unit_us <- estimate_by_unit(df, sig_us$ind, "a0020", c("Northeast", "Midwest", "South", "West"))

# (b) survey-tenure control
tenure_us <- estimate_tenure(df, sig_us$ind, sigma_raw = sig_us$raw)

# (c) rounding-based stand-in for sigma_pi^2 (raw point forecasts of the sample's respondents, within the raw-observation cap)
round_pf_us  <- df_comb %>% filter(a0010 %in% unique(df$a0010)) %>% transmute(a0010, a0030, x = exp_infl_1y_pf)
round_ind_us <- compute_rounding_sigma(round_pf_us)
# answer-level stand-in with the wave of every answer: SEs of its group means from the two-way pigeonhole bootstrap (as the
# bin-based sigma; respondent value = mean instead of median over the answers)
round_raw_us <- rounding_sigma_obs(round_pf_us) %>% mutate(cl_wave = a0030)
rounding_us <- estimate_spec(df, round_ind_us, instruments = c(iv9 = "E_tm9"),
                             sigma_raw = round_raw_us, sigma_value = "sigma_round_obs", sigma_stat = "mean")
rounding_us$props <- rounding_props_by_group(round_ind_us, ind_demog_bin)

# (d) main, tenure and rounding estimates within each time window (definitions: tw_us in the master; dependent observation
# and lags inside the window, window_sample()). Used for the two window columns of the US population tables, next to the
# full-sample column. `label` = calendar years the window's observations span ("2013--2019", "2020--2025").
win_waves   <- windows_to_waves(tw_us, origin_us)
bywindow_us <- lapply(names(win_waves), function(nm) {
  ws <- window_sample(df, sig_us$raw, win_waves[[nm]][1L], win_waves[[nm]][2L])
  d  <- ws$d
  cat(sprintf("US window %s, all specifications: %d obs, %d individuals\n", nm, nrow(d), n_distinct(d$a0010)))
  list(
    label    = sample_year_label(min(d$a0030), max(d$a0030), origin_us),
    n_obs    = nrow(d), n_ind = n_distinct(d$a0010),
    main     = estimate_spec(d, ws$sigma, sigma_raw = ws$raw),
    tenure   = estimate_tenure(d, ws$sigma, sigma_raw = ws$raw),
    rounding = estimate_spec(d, round_ind_us, instruments = c(iv9 = "E_tm9"),
                             sigma_raw = round_raw_us, sigma_value = "sigma_round_obs", sigma_stat = "mean")
  )
})
names(bywindow_us) <- names(win_waves)

# (e) national main estimate for the EA sample period (US column of the country table): from the earliest month the EA sample
# uses (its first lag, i.e. nine months before its first dependent observation) to the end of the SCE data
ea_first_lag <- if (exists("res_EA")) format(ym(res_EA$meta$period[1L]) - months(9L), "%Y-%m") else "2020-04"
ea_win       <- windows_to_waves(list(ea = c(ea_first_lag, NA)), origin_us)$ea
ws_ea        <- window_sample(df, sig_us$raw, ea_win[1L], ea_win[2L])
eaperiod_us  <- list(
  label = sample_year_label(min(ws_ea$d$a0030), max(ws_ea$d$a0030), origin_us),
  n_obs = nrow(ws_ea$d), n_ind = n_distinct(ws_ea$d$a0010),
  main  = estimate_spec(ws_ea$d, ws_ea$sigma, sigma_raw = ws_ea$raw)
)
cat(sprintf("US, EA sample period (from %s): %d obs, %d individuals (%s)\n", ea_first_lag,
            eaperiod_us$n_obs, eaperiod_us$n_ind, eaperiod_us$label))
rm(ws_ea, ea_win)


# (f) SEs clustered by individual only (no wave dimension); the SEs of sigma^2 are the naive ones (respondents independent)
indiv_us <- estimate_spec(df, sig_us$ind, instruments = c(iv9 = "E_tm9"), cluster = ~a0010)

# (g) other inflation series in the regressor (baseline specification iv9 only, same sample and sigma_pi^2): core (CPI-U less
# food and energy) and food + energy (w_food * food + (1 - w_food) * energy). Full sample (population and splits) and, for the
# population tables, the time windows of (d) (population row only, windows cut from the same sample as the main windows):
# stored in bywindow_us[[window]]$infl.
infl_us <- NULL
if (run_alt_infl) {
  alt_us <- list(
    core       = build_us_infl(file.path(input_us, "cpi_data_core_US.csv"), origin_us),
    foodenergy = mix_infl(build_us_infl(file.path(input_us, "cpi_data_food_US.csv"), origin_us),
                          build_us_infl(file.path(input_us, "cpi_data_energy.csv"), origin_us), w_food[["US"]], by = "a0030")
  )
  alt_df_us <- lapply(alt_us, alt_infl_sample, df_comb = df_comb, by = "a0030", demog = ind_demog_bin, df_main = df)
  infl_us   <- lapply(alt_df_us, estimate_spec, sigma_ind = sig_us$ind, instruments = c(iv9 = "E_tm9"), sigma_raw = sig_us$raw)
  for (nm in names(win_waves))
    bywindow_us[[nm]]$infl <- lapply(alt_df_us, function(a) {
      ws <- window_sample(a, sig_us$raw, win_waves[[nm]][1L], win_waves[[nm]][2L])
      estimate_spec(ws$d, ws$sigma, splits = character(0), instruments = c(iv9 = "E_tm9"), sigma_raw = ws$raw)
    })
  rm(alt_us, alt_df_us)
}


#### 7. Results object ####

res_US <- list(
  meta = list(
    survey = "US", origin = origin_us, sample_label = sample_label_us,
    n_obs = nrow(df), n_ind = n_distinct(df$a0010),
    binary_labels = binary_labels, splits = binary_splits, windows = tw_us, w_food = w_food[["US"]]
  ),
  main   = main_us,
  desc   = desc_us,
  sigma  = sig_us$ind,
  bywindow = bywindow_us,
  eaperiod = eaperiod_us,
  robust = list(unit = unit_us, tenure = tenure_us, rounding = rounding_us, indiv = indiv_us,
                infl = infl_us)   # infl: list(core, foodenergy), each list(est, tests) of iv9 only; NULL if run_alt_infl is FALSE
)

if (isTRUE(save_results)) saveRDS(res_US, file.path(out_dir, "res_US.rds"))

cat(sprintf("\nUS done: %d obs, %d individuals (%s). Results in `res_US`.\n",
            res_US$meta$n_obs, res_US$meta$n_ind, sample_label_us))
