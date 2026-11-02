#### 01_EA.R: ECB Consumer Expectations Survey (euro area) ####
# Needs the objects / functions of 00_master.R. Flow:
#   1 data and panel -> 2 sample and groups -> 3 sigma_pi^2 -> 4 diagnostics and descriptive stats
#   -> 5 main estimation (iv9, "false" iv6) -> 6 robustness -> 7 results object `res_EA`
# No result tables are written here; estimates are collected in `res_EA` (schema: code/PLAN.md, section 4).

origin_ea <- "2020-01"   # calendar month of wave 1 (a0030 == 1)


#### 1. Data and panel ####

if (!exists("core")) {
  core_list <- list()
  for (y in 2020:2026) {
    core_list[[as.character(y)]] <- read.csv(file.path(input_ea, paste0("ecb.CES_data_", y, "_monthly.en.csv")))
  }
  core <- do.call(rbind, core_list)
  rm(core_list, y)
}

# Background module (gender, education)
rec_backg <- read.csv(file.path(input_ea, "ecb.CES_data_background.en.csv")) %>%
  mutate(
    gender_var = factor(a1020_prec),
    educ_var   = b2100_prec
  ) %>%
  select(a0010, gender_var, educ_var)

# Monthly HICP (Eurostat; headline "TOTAL" plus core, food and energy for the inflation robustness), seasonally adjusted with
# X-13ARIMA-SEATS; qoq-style 3-month inflation. The main specification uses the headline index.
hicp_ea  <- read.csv(file.path(input_ea, "prc_hicp_minr_page_linear_2_0.csv"))
cpi_data <- build_ea_infl(hicp_ea, "TOTAL", origin_ea)

# Respondent-wave panel; time-varying characteristics (age group, income quintile) = modal value per respondent
df_comb <- core %>%
  arrange(a0020) %>%
  mutate(age_var = factor(a1010_age_prec)) %>%
  rename(
    quint_var      = b7040_quintile,
    exp_infl_1y_pf = c1120
  ) %>%
  select(a0010, a0020, a0030, age_var, quint_var, exp_infl_1y_pf) %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(tenure = row_number()) %>%
  filter(tenure <= max_raw_ea) %>%   # keep only the first max_raw_ea raw observations of each respondent
  mutate(
    quint_var = as.numeric(names(which.max(table(quint_var)))),
    age_var   = factor(names(which.max(table(age_var))), levels = levels(age_var))
  ) %>%
  ungroup() %>%
  left_join(rec_backg, by = "a0010") %>%
  left_join(cpi_data,  by = c("a0020", "a0030"))

rm(rec_backg)


#### 2. Sample and binary groups ####

ah_lookup <- make_ah_lookup(df_comb)

# One row per respondent (first observation): country, raw group variables
ind_demog <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, a0020, gender_var, age_var, quint_var, educ_var)

income_half   <- assign_income_halves_quintiles(ind_demog)
ind_demog_bin <- make_binary_demog(ind_demog, income_half)

smp <- build_ah_sample(ah_lookup, ind_demog_bin, instrument = "E_tm9")
df  <- smp$ah %>% mutate(cl_wave = paste(a0020, a0030))   # estimation sample (iv9); the "false" iv6 uses the same observations; cl_wave = country-wave cell (wave dimension of the clustering)

sample_label_ea <- sample_year_label(min(df$a0030), max(df$a0030), origin_ea)


#### 3. Predictive variance sigma_pi^2 from the probabilistic bins (C1150 / C1152) ####

bin_cols_ea <- unname(unlist(lapply(bin_spec_ea, `[[`, "cols")))
sig_ea <- compute_sigma_ind(
  df_ah    = df,
  pf_all   = df_comb %>% select(a0010, a0030, x = exp_infl_1y_pf),
  bins_all = core %>% select(a0010, a0030, all_of(bin_cols_ea)),
  spec     = bin_spec_ea
)
# country-wave cell of every raw observation (second resampling dimension of the sigma bootstrap, as in the clustering)
sig_ea$raw <- sig_ea$raw %>%
  left_join(df %>% distinct(a0010, a0020), by = "a0010") %>%
  mutate(cl_wave = paste(a0020, a0030))


#### 4. Diagnostic plots and descriptive statistics (binary groups) ####

# capped panel (first max_raw_ea rows per respondent): longer panels are counted at the cap
plot_panel_depth(df_comb, smp$fd, out_dir, prefix = "EA_")

# panel with the binary group variables (for the attrition curves)
panel_bin <- df_comb %>%
  select(-any_of(c("gender_var", "age_var", "quint_var", "educ_var"))) %>%
  left_join(ind_demog_bin %>% select(a0010, gender_var, age_var, quint_var, educ_var), by = "a0010")

for (s in binary_splits) {
  sv <- paste0(s, "_var")
  plot_obs_per_wave(df, sv, binary_labels[[sv]], s, out_dir, origin = origin_ea, prefix = "EA_")
  plot_attrition_by_split(panel_bin, sv, binary_labels[[sv]], s, out_dir, ah_ids = unique(df$a0010),
                          prefix = "EA_")
}
rm(panel_bin, s, sv)

# raw responses behind the descriptive statistics: AH-sample observations with a valid bin answer
df_desc <- df_comb %>%
  select(a0010, a0030, exp_infl_1y_pf) %>%
  inner_join(sig_ea$raw %>% select(a0010, a0030, mu_pi_ann, sd_pi_ann), by = c("a0010", "a0030")) %>%
  filter(!is.na(exp_infl_1y_pf), exp_infl_1y_pf >= lob, exp_infl_1y_pf <= upb) %>%
  left_join(ind_demog_bin %>% select(a0010, gender_var, age_var, quint_var, educ_var), by = "a0010")

desc_ea <- compute_desc_stats(df_desc)
rm(df_desc)   # descriptive statistics stay in res_EA$desc; the joint table is built in 03_assemble.R
cat("EA diagnostic plots written to", out_dir, "\n")


#### 5. Main estimation: iv9 (main) and E_{t-6} on the same sample ("false" iv6) ####

main_ea <- estimate_spec(df, sig_ea$ind, sigma_raw = sig_ea$raw)


#### 6. Robustness ####

# (a) country: population-level estimates within DE, IT, FR, ES and the rest of the euro area
unit_ea <- estimate_by_unit(df, sig_ea$ind, "a0020", c("DE", "IT", "FR", "ES"), rest = "Rest of EA")

# (b) survey-tenure control
tenure_ea <- estimate_tenure(df, sig_ea$ind, sigma_raw = sig_ea$raw)

# (c) rounding-based stand-in for sigma_pi^2 (raw point forecasts of the sample's respondents, within the raw-observation cap)
round_pf_ea  <- df_comb %>% filter(a0010 %in% unique(df$a0010)) %>% transmute(a0010, a0030, x = exp_infl_1y_pf)
round_ind_ea <- compute_rounding_sigma(round_pf_ea)
# answer-level stand-in with the country-wave cell of every answer: the SEs of its group means come from the same two-way
# pigeonhole bootstrap as for the bin-based sigma (respondent value = mean instead of median over the answers)
round_raw_ea <- rounding_sigma_obs(round_pf_ea) %>%
  left_join(df %>% distinct(a0010, a0020), by = "a0010") %>%
  mutate(cl_wave = paste(a0020, a0030))
rounding_ea <- estimate_spec(df, round_ind_ea, instruments = c(iv9 = "E_tm9"),
                             sigma_raw = round_raw_ea, sigma_value = "sigma_round_obs", sigma_stat = "mean")
rounding_ea$props <- rounding_props_by_group(round_ind_ea, ind_demog_bin)

# (d) SEs clustered by individual only (no country-wave dimension); the SEs of sigma^2 are the naive ones (respondents independent)
indiv_ea <- estimate_spec(df, sig_ea$ind, instruments = c(iv9 = "E_tm9"), cluster = ~a0010)

# (e) other inflation series in the regressor (baseline specification iv9 only, same sample and sigma_pi^2): core (HICP excluding
# energy, food, alcohol and tobacco) and food + energy (food incl. alcohol and tobacco; w_food * food + (1 - w_food) * energy)
infl_ea <- NULL
if (run_alt_infl) {
  by_ea   <- c("a0020", "a0030")
  alt_ea  <- list(
    core       = build_ea_infl(hicp_ea, "TOT_X_NRG_FOOD", origin_ea),
    foodenergy = mix_infl(build_ea_infl(hicp_ea, "FOOD", origin_ea), build_ea_infl(hicp_ea, "NRG", origin_ea),
                          w_food[["EA"]], by = by_ea)
  )
  infl_ea <- lapply(alt_ea, estimate_alt_infl, df_comb = df_comb, by = by_ea, demog = ind_demog_bin,
                    df_main = df, sigma_ind = sig_ea$ind, sigma_raw = sig_ea$raw)
  rm(by_ea, alt_ea)
}


#### 7. Results object ####

res_EA <- list(
  meta = list(
    survey = "EA", origin = origin_ea, sample_label = sample_label_ea,
    # first / last calendar month ("YYYY-MM") of the estimation sample; the US script restricts its sample to this period
    period = format(ym(origin_ea) + months(range(df$a0030) - 1L), "%Y-%m"),
    n_obs = nrow(df), n_ind = n_distinct(df$a0010),
    binary_labels = binary_labels, splits = binary_splits, w_food = w_food[["EA"]]
  ),
  main   = main_ea,
  desc   = desc_ea,
  sigma  = sig_ea$ind,
  robust = list(unit = unit_ea, tenure = tenure_ea, rounding = rounding_ea, indiv = indiv_ea,
                infl = infl_ea)   # infl: list(core, foodenergy), each list(est, tests) of iv9 only; NULL if run_alt_infl is FALSE
)

if (isTRUE(save_results)) saveRDS(res_EA, file.path(out_dir, "res_EA.rds"))

cat(sprintf("\nEA done: %d obs, %d individuals (%s). Results in `res_EA`.\n",
            res_EA$meta$n_obs, res_EA$meta$n_ind, sample_label_ea))
