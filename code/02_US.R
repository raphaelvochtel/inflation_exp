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
if (!exists("core_us") || !all(c("Q9_bin1", "inc_raw") %in% names(core_us))) {
  sce_files <- c("FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx",
                 "FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx",
                 "frbny-sce-public-microdata-20-24.xlsx",
                 "frbny-sce-public-microdata-latest.xlsx")
  sce_vars  <- c("userid", "date", "Q8v2part2", "Q32", "Q33", "_EDU_CAT", "_REGION_CAT", "Q47",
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
      educ_raw       = trimws(`_EDU_CAT`),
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
#  - Education: NY Fed grouping _EDU_CAT: HS or less / some college / college (the third group is "college").
rec_backg <- core_us %>%
  group_by(a0010) %>%
  summarise(
    age        = first(age[!is.na(age)]),
    gender_raw = first(gender_raw[!is.na(gender_raw)]),
    educ_raw   = first(educ_raw[!is.na(educ_raw)]),
    .groups    = "drop"
  ) %>%
  mutate(
    gender_var = factor(case_when(gender_raw == 2 ~ 1L, gender_raw == 1 ~ 2L)),
    age_var    = factor(cut(age, c(18, 35, 50, 71, 111), right = FALSE, labels = FALSE)),
    educ_var   = match(educ_raw, c("High School", "Some College", "College"))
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
z_cpi    <- read.csv(file.path(input_us, "cpi_data_US.csv"))
cpi_data <- data.frame(date = ymd(z_cpi[[1]]), cpi_sa = suppressWarnings(as.numeric(z_cpi[[2]]))) %>%
  filter(date >= ymd("1996-01-01")) %>%
  arrange(date) %>%
  mutate(
    a0030    = interval(ym(origin_us), date) %/% months(1) + 1,
    infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
    infl_tm1 = dplyr::lag(infl_t, 1L)
  ) %>%
  filter(a0030 >= 1) %>%
  select(a0030, infl_t, infl_tm1)
rm(z_cpi)

# Respondent-wave panel
df_comb <- core_us %>%
  filter(a0010 %in% region_assign$a0010) %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(tenure = row_number()) %>%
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

income_half   <- assign_income_halves_brackets(core_us, inc_seed)
ind_demog_bin <- make_binary_demog(ind_demog, income_half)

smp <- build_ah_sample(ah_lookup, ind_demog_bin, instrument = "E_tm9")
df  <- smp$ah   # estimation sample (iv9); the "false" iv6 uses the same observations
cat("AH obs per individual:\n")
print(table(df %>% count(a0010) %>% pull(n)))

sample_label_us <- paste0(wave_to_label(min(df$a0030), origin_us), "--", wave_to_label(max(df$a0030), origin_us))


#### 3. Predictive variance sigma_pi^2 from the density question Q9 ####

sig_us <- compute_sigma_ind(
  df_ah    = df,
  pf_all   = df_comb %>% select(a0010, a0030, x = exp_infl_1y_pf),
  bins_all = core_us %>% select(a0010, a0030, all_of(bin_spec_us$b10$cols)),
  spec     = bin_spec_us
)


#### 4. Diagnostic plots and descriptive statistics (binary groups) ####

plot_panel_depth(core_us %>% filter(a0010 %in% region_assign$a0010), smp$fd, out_dir, prefix = "US_")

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
make_desc_stats_tex_table(
  desc_us, file = file.path(out_dir, "US_desc_stats.tex"),
  note_text = paste0(
    "\\textit{Note:} Filtered estimation sample.",
    " $N$: individual-wave observations; Ind.: distinct respondents.",
    " \\textit{Point Forecast}: 12-month-ahead inflation expectation (point forecast, Q8v2part2).",
    " Mean, Std, Q25, Q50, Q75: cross-sectional moments.",
    " w/in-Std: mean within-individual standard deviation in point forecasts across waves.",
    " \\textit{Probabilistic Bin}: computed from the ten probability bins of question Q9.",
    " $\\mu_\\pi$: cross-sectional mean of individual bin-distribution means.",
    " $\\sigma_\\pi$: cross-sectional mean of individual bin-distribution standard deviations.",
    " w/in-Std in $\\sigma_\\pi$: mean of within-individual standard deviations of $\\sigma_\\pi$ across waves."
  )
)
rm(df_desc)
cat("US diagnostics and descriptive statistics written to", out_dir, "\n")


#### 5. Main estimation: iv9 (main) and E_{t-6} on the same sample ("false" iv6) ####

main_us <- estimate_spec(df, sig_us$ind)


#### 6. Robustness ####

# (a) region: population-level estimates within each Census region
unit_us <- estimate_by_unit(df, sig_us$ind, "a0020", c("Northeast", "Midwest", "South", "West"))

# (b) survey-tenure control
tenure_us <- estimate_tenure(df, sig_us$ind)

# (c) rounding-based stand-in for sigma_pi^2 (raw point forecasts of all waves of the sample's respondents)
round_ind_us <- compute_rounding_sigma(
  core_us %>% filter(a0010 %in% unique(df$a0010)) %>% transmute(a0010, x = exp_infl_1y_pf)
)
rounding_us <- estimate_spec(df, round_ind_us, instruments = c(iv9 = "E_tm9"))
rounding_us$props <- rounding_props_by_group(round_ind_us, ind_demog_bin)

# (d) time windows (definitions: tw_us in the master)
cat("US time windows:\n")
windows_us <- estimate_windows(df, sig_us$raw, windows_to_waves(tw_us, origin_us), origin_us)

# (e) EA period: main, tenure and rounding estimates on the part of the US sample that lies in the EA sample period
# (dependent observations from the EA's first month on; sigma_pi^2 from the raw waves inside the period). Used for the
# "US, EA period" column of the joint population tables.
ea_period <- if (exists("res_EA")) res_EA$meta$period else c("2021-01", NA)
w_ea      <- windows_to_waves(list(ea = ea_period), origin_us)$ea
df_ea     <- df %>% filter(a0030 >= w_ea[1L], a0030 <= w_ea[2L])
sig_ea    <- sigma_ind_window(sig_us$raw, unique(df_ea$a0010), w_ea[1L], w_ea[2L])
cat(sprintf("US restricted to the EA period (%s): %d obs, %d individuals\n",
            paste(ea_period, collapse = " to "), nrow(df_ea), n_distinct(df_ea$a0010)))
eaperiod_us <- list(
  period   = ea_period,
  label    = paste0(wave_to_label(min(df_ea$a0030), origin_us), "--", wave_to_label(max(df_ea$a0030), origin_us)),
  n_obs    = nrow(df_ea), n_ind = n_distinct(df_ea$a0010),
  main     = estimate_spec(df_ea, sig_ea),
  tenure   = estimate_tenure(df_ea, sig_ea),
  rounding = estimate_spec(df_ea, round_ind_us, instruments = c(iv9 = "E_tm9"))
)


#### 7. Results object ####

res_US <- list(
  meta = list(
    survey = "US", origin = origin_us, sample_label = sample_label_us,
    n_obs = nrow(df), n_ind = n_distinct(df$a0010),
    binary_labels = binary_labels, splits = binary_splits, windows = tw_us
  ),
  main   = main_us,
  desc   = desc_us,
  sigma  = sig_us$ind,
  eaperiod = eaperiod_us,
  robust = list(unit = unit_us, tenure = tenure_us, rounding = rounding_us, windows = windows_us)
)

if (isTRUE(save_results)) saveRDS(res_US, file.path(out_dir, "res_US.rds"))

cat(sprintf("\nUS done: %d obs, %d individuals (%s). Results in `res_US`.\n",
            res_US$meta$n_obs, res_US$meta$n_ind, sample_label_us))
