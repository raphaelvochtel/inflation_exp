#### Helper ####

bring_to_qoq <- function(x) {
  ((1 + x / 100)^(1 / 4) - 1) * 100
}

sce_origin <- "2013-06"   # calendar month of wave 1 (a0030 == 1)

wave_to_label <- function(w) {
  d <- ym(sce_origin) + months(as.integer(w) - 1L)
  paste0(format(d, "%b"), ". ", format(d, "%Y"))
}


#### Load Data ####

# Raw SCE microdata, four non-overlapping files stacked (Jun 2013 -- Oct 2025). Column names are
# mapped to the CES names used in EA_analysis.R (a0010 = respondent id, a0030 = wave index,
# exp_infl_1y_pf = 12m-ahead inflation point forecast; signed, deflation answers are negative).
if (!("core_us" %in% ls()) || !all(c("Q9_bin1", "inc_raw") %in% names(core_us))) {
  sce_files <- c("FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx",
                 "FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx",
                 "frbny-sce-public-microdata-20-24.xlsx",
                 "frbny-sce-public-microdata-latest.xlsx")
  sce_vars  <- c("userid", "date", "Q8v2part2", "Q32", "Q33", "_EDU_CAT", "_REGION_CAT", "Q47",
                 paste0("Q9_bin", 1:10))
  core_list <- list()
  for (f in sce_files) {
    fp  <- file.path(input_data_path, f)
    nms <- names(read_excel(fp, skip = 1, n_max = 0, col_types = "text"))
    core_list[[f]] <- read_excel(fp, skip = 1,
                                 col_types = ifelse(nms %in% sce_vars, "text", "skip"))
  }
  core_us <- bind_rows(core_list) %>%
    transmute(
      a0010          = as.numeric(userid),
      a0030          = interval(ym(sce_origin), ym(date)) %/% months(1) + 1,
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

# Income quintiles. The SCE reports household income (Q47, asked once at entry) in 11 brackets
# (<10k, 10-20k, ..., 100-150k, 150-200k, 200k+), so exact quintiles do not exist. Each respondent
# is placed among the entrants of a trailing 12-month window (entry waves m-11, ..., m; the first
# wave also contains the stock of respondents already in the panel in Jun 2013): the bracket
# distribution of these entrants is cut at 20/40/60/80%, and respondents in the bracket that
# straddles a cut are assigned randomly to the adjacent quintiles in the proportions that make
# each quintile 20% (seeded; `inc_seed` can be set before sourcing for the seed checks). The
# window removes the drift of the fixed nominal brackets over 2013-2025. Quintile 1 = lowest.
# Window members are all respondents with a valid bracket (not only the AH sample).
if (!exists("inc_seed")) inc_seed <- 42

assign_income_quintiles <- function(ent, seed) {
  set.seed(seed)
  bind_rows(lapply(sort(unique(ent$entry_wave)), function(m) {
    win <- ent$inc_q[ent$entry_wave >= max(1, m - 11) & ent$entry_wave <= m]
    p   <- tabulate(win, nbins = 11) / length(win)
    hi  <- cumsum(p); lo <- hi - p
    # probability of each quintile for a respondent in bracket k = overlap of the bracket's
    # cumulative-mass interval with the quintile interval, relative to the bracket's mass
    pr  <- sapply(1:5, function(j) pmax(0, pmin(hi, j / 5) - pmax(lo, (j - 1) / 5))) / pmax(p, 1e-12)
    who <- ent[ent$entry_wave == m, ]
    data.frame(a0010     = who$a0010,
               quint_var = vapply(who$inc_q, function(k) sample.int(5, 1, prob = pr[k, ]), 1L),
               rnd       = rowSums(pr[who$inc_q, , drop = FALSE] > 1e-9) > 1)
  }))
}

inc_quint <- core_us %>%
  group_by(a0010) %>%
  summarise(entry_wave = min(a0030), inc_q = first(inc_raw[!is.na(inc_raw)]), .groups = "drop") %>%
  filter(!is.na(inc_q)) %>%
  assign_income_quintiles(inc_seed)

cat(sprintf("Income quintiles: %d of %d respondents with a bracket; shares Q1..Q5: %s; randomly assigned: %.1f%%\n",
            nrow(inc_quint), n_distinct(core_us$a0010),
            paste(sprintf("%.3f", prop.table(table(inc_quint$quint_var))), collapse = " / "),
            100 * mean(inc_quint$rnd)))
inc_quint <- inc_quint %>% select(a0010, quint_var)

# Background characteristics. The SCE asks age (Q32), gender (Q33) and education (Q36) only at the
# respondent's entry into the panel, so they sit in one row per respondent and are carried over
# to all waves. Education uses the NY Fed's own 3-way grouping `_EDU_CAT` (constant within
# respondent; high school or less = Q36 1-2, some college incl. associate = 3-4, college = 5-8).
#  - Age: Q32 is exact age at entry (drift <= 1 year over the panel); implausible values (< 18,
#    > 110: 0, 2-4, 17, 420, 511, 720, 891) become NA. Groups as in EA: 18-34, 35-49, 50-70, 71+.
#  - Gender: Q33 coding (1 = female, 2 = male) is inferred, not taken from the codebook: Q33 == 1
#    has markedly higher mean inflation expectations (6.9 vs. 4.5 pp), the well-documented gender
#    gap. Recoded to the EA convention (1 = male, 2 = female).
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
  select(a0010, gender_var, age_var, educ_var) %>%
  left_join(inc_quint, by = "a0010")

# Household region (a0020, the analogue of the country in EA): the `_REGION_CAT` the respondent
# reports in all of their waves. Respondents who report more than one region (movers; 0.67% of
# respondents) or none are dropped from the US sample altogether.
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

# Monthly CPI. `us_cpi` (set before sourcing; default "national") selects the price index behind
# d_infl_tm1:
#  - "national" (default since 2026-10-24): national CPI-U, all items (FRED CPIAUCSL, already
#    seasonally adjusted by BLS; cpi_data_US.csv), the same series for every household. Oct 2025 is
#    missing at the source, so the 3-month changes ending Oct 2025 and Jan 2026 are NA (nothing
#    that enters a wave <= Oct 2025). Reason for the switch: with the same samples, the regional
#    series cut the c2 coefficient by 40-50% and lowered its t-stat (iv9 population: 1.6 vs. 2.6)
#    while reducing its SE by only ~15%; c1 and rho are unaffected by the choice.
#  - "regional": BLS CPI-U, all items, by Census region (not seasonally adjusted), seasonally
#    adjusted with X-13ARIMA-SEATS on the data from 1996-01 on, as the HICP in EA (same window,
#    default seas() settings). Oct 2025 is missing at the source: X-13 treats it as missing
#    (na.x13) when estimating the seasonal factors, but the adjusted value is set back to NA.
if (!exists("us_cpi")) us_cpi <- "national"
stopifnot(us_cpi %in% c("national", "regional"))

if (us_cpi == "national") {
  z_nat    <- read.csv(file.path(input_data_path, "cpi_data_US.csv"))
  cpi_data <- data.frame(date   = ymd(z_nat[[1]]),
                         cpi_sa = suppressWarnings(as.numeric(z_nat[[2]]))) %>%
    filter(date >= ymd("1996-01-01")) %>%
    arrange(date) %>%
    mutate(
      a0030    = interval(ym(sce_origin), date) %/% months(1) + 1,
      infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
      infl_tm1 = dplyr::lag(infl_t, 1L)
    ) %>%
    filter(a0030 >= 1) %>%
    select(a0030, infl_t, infl_tm1) %>%
    arrange(a0030)
  cpi_join_by <- "a0030"
  rm(z_nat)
} else {
  cpi_data <- bind_rows(lapply(c("Northeast", "Midwest", "South", "West"), function(r) {
    z <- read.csv(file.path(input_data_path, paste0("cpi_data_", r, ".csv")))
    data.frame(a0020 = r, date = ymd(z[[1]]), cpi = z[[2]])
  })) %>%
    filter(date >= ymd("1996-01-01")) %>%
    group_by(a0020) %>%
    arrange(date) %>%
    group_modify(~{
      df      <- .x
      ts_obj  <- ts(df$cpi, frequency = 12,
                    start = c(year(min(df$date)), month(min(df$date))))
      df$cpi_sa <- ifelse(is.na(df$cpi), NA_real_,
                          as.numeric(final(seas(ts_obj, na.action = na.x13))))
      df
    }) %>%
    mutate(
      a0030    = interval(ym(sce_origin), date) %/% months(1) + 1,
      infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
      infl_tm1 = dplyr::lag(infl_t, 1L)
    ) %>%
    ungroup() %>%
    filter(a0030 >= 1) %>%
    select(a0020, a0030, infl_t, infl_tm1) %>%
    arrange(a0020, a0030)
  cpi_join_by <- c("a0020", "a0030")
}


#### Build main panel ####

df_udf <- core_us %>%
  filter(a0010 %in% region_assign$a0010) %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(tenure = row_number()) %>%
  ungroup() %>%
  select(a0010, a0030, exp_infl_1y_pf, tenure)

df_comb <- df_udf %>%
  left_join(rec_backg,     by = "a0010") %>%
  left_join(region_assign, by = "a0010") %>%
  left_join(cpi_data,      by = cpi_join_by)

rm(df_udf, rec_backg)


#### AH first-difference dataset ####
# FD equation: Δ₃E_{i,t} = c₁·Δ₃E_{i,t-3} + c₂·Δ₃π_{t-1} + Δ₃u_{i,t}
# Same construction and requirements as in EA_analysis.R.

ah_lookup <- df_comb %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < lob | exp_infl_1y_pf > upb, # outlier filter
      NA_real_, exp_infl_1y_pf
    ),
    E_t = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(E_t), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
  select(a0010, a0030, E_t, infl_tm1, tenure)


# Exact-wave joins (no dplyr::lag) so gap individuals are not discarded
df_fd <- ah_lookup %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1,
                            tenure_tm3 = tenure),
    by = c("a0010", "a0030" = "a0030_join")
  ) %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = E_t),
    by = c("a0010", "a0030" = "a0030_join")
  ) %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 9L, E_tm9 = E_t),
    by = c("a0010", "a0030" = "a0030_join")
  ) %>%
  mutate(
    d_E_t      = E_t    - E_tm3,
    d_E_tm3    = E_tm3  - E_tm6,
    d_infl_tm1 = infl_tm1 - infl_tm4,
    swing      = abs(d_E_t)
  )

# Swing filter
df_fd <- df_fd %>%
  group_by(a0010) %>%
  filter(!any(swing > swt, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm9))

cat("AH full sample:", nrow(df_fd), "obs,", n_distinct(df_fd$a0010), "individuals\n")


#### AH estimation sample ####

# Demographic variables (one row per individual, from first observation)
ind_demog <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, a0020, gender_var, age_var, quint_var, educ_var)

df_ah <- df_fd %>%
  left_join(ind_demog, by = "a0010") %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  slice_head(n = 18) %>%   # cap at first 18 AH obs (not binding in the SCE: at most 16 waves)
  ungroup()

ah_ids <- unique(df_ah$a0010)

cat("AH estimation sample:", nrow(df_ah), "obs,", n_distinct(df_ah$a0010), "individuals\n")
cat("AH obs per individual:\n")
print(table(df_ah %>% count(a0010) %>% pull(n)))


#### CPI: sample and identifying variation ####
{
  cat("\n=== CPI (", us_cpi, ") ===\n", sep = "")
  cat(sprintf(paste0("Respondents dropped for their region: %d without region, %d reporting more ",
                     "than one region (%.2f%% of %d)\n"),
              n_reg_none, n_reg_move, 100 * (n_reg_none + n_reg_move) / n_reg_all, n_reg_all))

  if (us_cpi == "regional") {
    # Cross-region share of the variance of d_infl_tm1, and the regional seasonally adjusted
    # 3-month inflation against the (BLS-adjusted) national series
    cat(sprintf("Share of var(d_infl_tm1) that varies across regions within a wave: %.1f%%\n",
                100 * var(df_ah$d_infl_tm1 - ave(df_ah$d_infl_tm1, df_ah$a0030)) /
                  var(df_ah$d_infl_tm1)))
    nat <- read.csv(file.path(input_data_path, "cpi_data_US.csv")) %>%
      transmute(a0030 = interval(ym(sce_origin), ymd(observation_date)) %/% months(1) + 1,
                cpi_sa = CPIAUCSL_NBD19960101) %>%
      arrange(a0030) %>%
      mutate(infl_nat = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100)
    cat("Regional (X-13) vs. national 3-month CPI inflation, waves with both available:\n")
    print(as.data.frame(
      cpi_data %>% left_join(nat %>% select(a0030, infl_nat), by = "a0030") %>%
        filter(!is.na(infl_t), !is.na(infl_nat)) %>%
        group_by(region = a0020) %>%
        summarise(corr = cor(infl_t, infl_nat), mean_abs_diff_pp = mean(abs(infl_t - infl_nat)),
                  .groups = "drop")), digits = 3)
    rm(nat)
  } else {
    cat(sprintf("d_infl_tm1 is the national series: sd %.3f over %d AH obs, %d distinct waves\n",
                sd(df_ah$d_infl_tm1), nrow(df_ah), n_distinct(df_ah$a0030)))
  }
  cat("\n")
}


#### Predictive variance sigma_pi^2 ####
# Same pipeline as in EA_analysis.R, applied to the SCE density question Q9 (ten probability bins,
# in %). Bracket system of Q9, annual %: bin 1 = 12% or higher | [8,12) | [4,8) | [2,4) | [0,2) |
# [-2,0) | [-4,-2) | [-8,-4) | [-12,-8) | bin 10 = less than -12%. These are the ten brackets of the
# CES question C1152, but the intervals are closed at the lower edge for negative values as well
# (checked against the point forecasts: respondents forecasting exactly -2 put their mass on the
# [-2,0) bin, and 2.9% of all forecasts sit exactly on a negative edge), so the SCE brackets are
# assigned with their own rule instead of the magnitude rule used for the CES.
bin_spec_us <- list(
  b10 = list(wave_min = 0L, wave_max = 1000L, cols = paste0("Q9_bin", 1:10),
             mid   = c(14, 10, 6, 3, 1, -1, -3, -6, -10, -14),
             width = c(4, 4, 4, 2, 2, 2, 2, 4, 4, 4),
             assign = function(x) 10L - findInterval(x, c(-12, -8, -4, -2, 0, 2, 4, 8, 12)))
)

# Raw observations (i,t) entering the AH-IV estimation: for every retained AH observation (i,t)
# the waves t, t-3, t-6, t-9 (E_t, E_tm3, E_tm6, E_tm9). Everything below (pooled cell moments,
# individual variances) uses only these observations.
ah_raw_obs <- bind_rows(lapply(c(0L, 3L, 6L, 9L), function(k)
  df_ah %>% transmute(a0010, a0030 = a0030 - k))) %>%
  distinct()

# Point forecasts (annual %, within bounds) of these observations, pooled across respondents
pf_ah <- df_comb %>%
  select(a0010, a0030, x = exp_infl_1y_pf) %>%
  inner_join(ah_raw_obs, by = c("a0010", "a0030")) %>%
  filter(!is.na(x), x >= lob, x <= upb)

bins_ah <- core_us %>%
  select(a0010, a0030, all_of(bin_spec_us$b10$cols)) %>%
  inner_join(ah_raw_obs, by = c("a0010", "a0030"))

# Within-bracket moments per wave x bracket (qoq scale for the model, annual for descriptives)
cells_qoq <- bin_cell_moments(pf_ah, "qoq", n_min_bin, spec = bin_spec_us)
cells_ann <- bin_cell_moments(pf_ah, "ann", n_min_bin, spec = bin_spec_us)

# Wave-level mean and predictive variance of every raw observation with a valid bin answer
sigma_raw <- bin_variance_mixture(bins_ah, cells_qoq, bin_spec_us) %>%
  rename(mu_pi_qoq = mu, sigma_pi_sq_qoq = v) %>%
  left_join(bin_variance_mixture(bins_ah, cells_ann, bin_spec_us) %>%
              transmute(a0010, a0030, mu_pi_ann = mu, sd_pi_ann = sqrt(v)),
            by = c("a0010", "a0030")) %>%
  filter(!is.na(sigma_pi_sq_qoq))

# Plain midpoint variance on the same observations (comparison only, not used in any output)
sigma_mid_raw <- bin_variance_mixture(bins_ah, bin_cells_midpoint(cells_qoq, "qoq", bin_spec_us),
                                      bin_spec_us) %>%
  filter(!is.na(v)) %>%
  rename(sigma_mid_qoq = v)

# Individual statistic: median over the individual's waves
sigma_pi_sq_ind <- sigma_raw %>%
  group_by(a0010) %>%
  summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), n_bin_obs = n(), .groups = "drop")

sigma_mid_ind <- sigma_mid_raw %>%
  group_by(a0010) %>%
  summarise(sigma_mid_i = median(sigma_mid_qoq), .groups = "drop")

# Same statistic restricted to raw waves in [lo, hi] (time-window robustness)
sigma_ind_window <- function(ids, lo = -Inf, hi = Inf) {
  sigma_raw %>%
    filter(a0010 %in% ids, a0030 >= lo, a0030 <= hi) %>%
    group_by(a0010) %>%
    summarise(sigma_i = median(sigma_pi_sq_qoq), .groups = "drop")
}

# Raw responses behind the descriptive statistics: AH-sample observations with a valid bin answer.
df_desc <- df_comb %>%
  select(a0010, a0030, exp_infl_1y_pf) %>%
  inner_join(sigma_raw %>% select(a0010, a0030, mu_pi_ann, sd_pi_ann),
             by = c("a0010", "a0030")) %>%
  filter(!is.na(exp_infl_1y_pf),
         exp_infl_1y_pf >= lob, exp_infl_1y_pf <= upb) %>%
  left_join(ind_demog %>% select(a0010, gender_var, age_var, quint_var, educ_var),
            by = "a0010")

cat("\n=== sigma_pi^2 (pooled within-bracket moments, n_min =", n_min_bin, ") ===\n")
cat("AH raw observations:", nrow(ah_raw_obs), "| with valid bin answer:", nrow(sigma_raw),
    "| individuals:", nrow(sigma_pi_sq_ind), "of", length(ah_ids), "\n")
for (nm in names(cells_qoq)) {
  cat("Share of waves in which bracket falls back to midpoint (", nm, ", bracket 1..",
      ncol(cells_qoq[[nm]]$fb), "):\n", sep = "")
  print(round(colMeans(cells_qoq[[nm]]$fb), 2))
}
cat(sprintf("Share of waves with V == 0: new %.4f | midpoint %.4f\n",
            mean(sigma_raw$sigma_pi_sq_qoq == 0), mean(sigma_mid_raw$sigma_mid_qoq == 0)))
cat(sprintf("Mean V (qoq): new %.5f | midpoint %.5f\n",
            mean(sigma_raw$sigma_pi_sq_qoq), mean(sigma_mid_raw$sigma_mid_qoq)))
cat("Group means of individual medians, new vs. midpoint:\n")
for (sv in c("gender_var", "age_var", "quint_var", "educ_var")) {
  print(as.data.frame(
    ind_demog %>% select(a0010, g = all_of(sv)) %>%
      inner_join(sigma_pi_sq_ind, by = "a0010") %>%
      inner_join(sigma_mid_ind, by = "a0010") %>%
      group_by(g) %>%
      summarise(new = mean(sigma_pi_sq_i), mid = mean(sigma_mid_i), n = n(), .groups = "drop")),
    digits = 4)
}
cat("\n")


#### Diagnostic plots ####

plot_panel_depth(core_us %>% filter(a0010 %in% region_assign$a0010), df_fd, base_output_path)


#### Group labels and split definitions ####
splits <- c("gender", "age", "quint", "educ")

cov_labels_map <- c(
  age_var    = "Age",
  gender_var = "Gender",
  quint_var  = "Income",
  educ_var   = "Education"
)

all_var_labels <- list(
  gender_var = c("1" = "male", "2" = "female"),
  age_var    = c("1" = "18-34", "2" = "35-49", "3" = "50-70", "4" = "71+"),
  quint_var  = c("1" = "Q1", "2" = "Q2", "3" = "Q3", "4" = "Q4", "5" = "Q5"),
  educ_var   = c("1" = "HS or less", "2" = "some college", "3" = "college")
)

df <- df_ah   # working copy for the analysis loop

full_sample_label <- paste0(wave_to_label(min(df$a0030)), "--", wave_to_label(max(df$a0030)))

# Common y-axis across the obs-per-wave plots (30% headroom for the legend)
y_max_obs <- ceiling(max(count(df, a0030)$n) * 1.3 / 100) * 100

# Table and plot definitions for the US splits (the helper functions default to the four EA splits)
us_splits_info <- lapply(splits, function(s) {
  sv <- paste0(s, "_var")
  list(name = s, title = unname(cov_labels_map[sv]), groups = unname(all_var_labels[[sv]]))
})
us_splits_order_desc  <- lapply(us_splits_info, function(s)
  list(title = s$title, split_val = s$title))
us_splits_order_round <- lapply(us_splits_info, function(s)
  list(title = s$title, split_val = s$name))

# Reference group = middle category, as in EA
us_comparisons <- list(
  list(a = "male",       b = "female",       split = "gender"),
  list(a = "18-34",      b = "35-49",        split = "age"),
  list(a = "50-70",      b = "35-49",        split = "age"),
  list(a = "71+",        b = "35-49",        split = "age"),
  list(a = "Q1",         b = "Q3",           split = "quint"),
  list(a = "Q2",         b = "Q3",           split = "quint"),
  list(a = "Q4",         b = "Q3",           split = "quint"),
  list(a = "Q5",         b = "Q3",           split = "quint"),
  list(a = "HS or less", b = "some college", split = "educ"),
  list(a = "college",    b = "some college", split = "educ")
)

us_desc_note <- paste0(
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


#### Descriptive statistics ####
{
  splits_info_desc <- list(
    list(var = "gender_var", title = "Gender",    labels = unname(all_var_labels$gender_var)),
    list(var = "age_var",    title = "Age",        labels = unname(all_var_labels$age_var)),
    list(var = "quint_var",  title = "Income",     labels = unname(all_var_labels$quint_var)),
    list(var = "educ_var",   title = "Education",  labels = unname(all_var_labels$educ_var))
  )

  comp_exp_stats <- function(d) {
    within_sd_exp <- d %>%
      group_by(a0010) %>%
      summarise(isd = sd(exp_infl_1y_pf, na.rm = TRUE), .groups = "drop") %>%
      pull(isd) %>%
      mean(na.rm = TRUE)
    data.frame(
      n_obs         = nrow(d),
      n_ind         = n_distinct(d$a0010),
      mean_e        = mean(d$exp_infl_1y_pf, na.rm = TRUE),
      sd_e          = sd(d$exp_infl_1y_pf, na.rm = TRUE),
      q25_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.25, na.rm = TRUE)),
      q50_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.50, na.rm = TRUE)),
      q75_e         = as.numeric(quantile(d$exp_infl_1y_pf, 0.75, na.rm = TRUE)),
      within_sd_exp = within_sd_exp
    )
  }

  comp_bin_stats <- function(d) {
    within_sd_bin <- d %>%
      group_by(a0010) %>%
      summarise(isd = sd(sd_pi_ann, na.rm = TRUE), .groups = "drop") %>%
      pull(isd) %>%
      mean(na.rm = TRUE)
    data.frame(
      mean_mu_ann   = mean(d$mu_pi_ann, na.rm = TRUE),
      mean_sd_ann   = mean(d$sd_pi_ann, na.rm = TRUE),
      within_sd_bin = within_sd_bin
    )
  }

  make_desc_row <- function(comp_fn, label_text, split_text, d) {
    cbind(data.frame(group_label = label_text, split = split_text,
                     stringsAsFactors = FALSE),
          comp_fn(d))
  }

  desc_exp_rows <- list(make_desc_row(comp_exp_stats, "Population", "population", df_desc))
  desc_bin_rows <- list(make_desc_row(comp_bin_stats, "Population", "population", df_desc))

  for (s in splits_info_desc) {
    for (i in seq_along(s$labels)) {
      d_g <- df_desc %>% filter(!!sym(s$var) == i)
      desc_exp_rows <- c(desc_exp_rows,
                         list(make_desc_row(comp_exp_stats, s$labels[i], s$title, d_g)))
      desc_bin_rows <- c(desc_bin_rows,
                         list(make_desc_row(comp_bin_stats, s$labels[i], s$title, d_g)))
    }
  }

  desc_combined <- left_join(
    bind_rows(desc_exp_rows),
    bind_rows(desc_bin_rows),
    by = c("group_label", "split")
  )

  make_desc_stats_tex_table(
    desc_combined,
    file = file.path(base_output_path, "desc_stats.tex"),
    splits_order = us_splits_order_desc,
    note_text    = us_desc_note
  )
  cat("Descriptive stats table written to output/US/\n")

  rm(desc_exp_rows, desc_bin_rows, desc_combined, splits_info_desc,
     make_desc_row, comp_exp_stats, comp_bin_stats)
}


#### Results dataframe ####

results <- data.frame(
  label          = character(), split         = character(), is_first      = logical(),
  gamma_iv6      = numeric(),   se_iv6        = numeric(),
  rho_iv6        = numeric(),   se_rho_iv6    = numeric(),
  p_gamma_iv6    = numeric(),   p_rho_iv6     = numeric(),
  c1_iv6         = numeric(),   se_c1_iv6     = numeric(),   p_c1_iv6 = numeric(),
  c2_iv6         = numeric(),   se_c2_iv6     = numeric(),   p_c2_iv6 = numeric(),
  f_stat_iv6     = numeric(),
  gamma_iv9      = numeric(),   se_iv9        = numeric(),
  rho_iv9        = numeric(),   se_rho_iv9    = numeric(),
  p_gamma_iv9    = numeric(),   p_rho_iv9     = numeric(),
  c1_iv9         = numeric(),   se_c1_iv9     = numeric(),   p_c1_iv9 = numeric(),
  c2_iv9         = numeric(),   se_c2_iv9     = numeric(),   p_c2_iv9 = numeric(),
  f_stat_iv9     = numeric(),
  sigma_pi_sq    = numeric(),   se_sigma_pi_sq = numeric(), p_sigma_pi_sq = numeric(),
  lambda_iv6     = numeric(),   se_lambda_iv6  = numeric(), p_lambda_iv6  = numeric(),
  lambda_iv9     = numeric(),   se_lambda_iv9  = numeric(), p_lambda_iv9  = numeric(),
  n              = numeric(),   individuals    = numeric(),
  stringsAsFactors = FALSE
)


#### Population-level estimate (no split) ####
{
  df_pop <- df

  run_pop_spec <- function(instrument) {
    m   <- feols(
      as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
      data = df_pop, cluster = ~a0010, warn = FALSE, notes = FALSE
    )
    c1  <- as.numeric(coef(m)["fit_d_E_tm3"])
    c2  <- as.numeric(coef(m)["d_infl_tm1"])
    V   <- vcov(m)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]
    grad_g <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
    list(
      gamma   = c2 / (c1 + c2),
      se      = as.numeric(sqrt(t(grad_g) %*% V %*% grad_g)),
      rho     = c1 + c2,
      se_rho  = sqrt(sum(V)),
      c1      = c1,            c2     = c2,     V      = V,
      se_c1   = sqrt(V[1L, 1L]),
      se_c2   = sqrt(V[2L, 2L]),
      f_stat  = tryCatch({
        val <- fitstat(m, "ivf")[[1L]][["stat"]]
        if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
      }, error = function(e) NA_real_)
    )
  }

  pop_iv6 <- run_pop_spec("E_tm6")
  pop_iv9 <- run_pop_spec("E_tm9")

  sigma_pop    <- mean(sigma_pi_sq_ind$sigma_pi_sq_i)
  se_sigma_pop <- sd(sigma_pi_sq_ind$sigma_pi_sq_i) / sqrt(nrow(sigma_pi_sq_ind))

  # Lambda and SE for each instrument (treating sigma as plug-in constant)
  compute_lambda <- function(spec, sigma) {
    c1 <- spec$c1; c2 <- spec$c2; V <- spec$V
    lam  <- 2 * c1 * (c1 + c2) * sigma
    grad <- c(2 * (2 * c1 + c2) * sigma, 2 * c1 * sigma)
    se   <- sqrt(as.numeric(t(grad) %*% V %*% grad))
    list(lambda = as.numeric(lam), se = se)
  }

  lam_pop_iv6 <- compute_lambda(pop_iv6, sigma_pop)
  lam_pop_iv9 <- compute_lambda(pop_iv9, sigma_pop)

  results <- rbind(results, data.frame(
    label          = "combined",
    split          = "population",
    is_first       = TRUE,
    gamma_iv6      = pop_iv6$gamma,      se_iv6         = pop_iv6$se,
    rho_iv6        = pop_iv6$rho,        se_rho_iv6     = pop_iv6$se_rho,
    p_gamma_iv6    = NA_real_,           p_rho_iv6      = NA_real_,
    c1_iv6         = pop_iv6$c1,         se_c1_iv6      = pop_iv6$se_c1,   p_c1_iv6 = NA_real_,
    c2_iv6         = pop_iv6$c2,         se_c2_iv6      = pop_iv6$se_c2,   p_c2_iv6 = NA_real_,
    f_stat_iv6     = pop_iv6$f_stat,
    gamma_iv9      = pop_iv9$gamma,      se_iv9         = pop_iv9$se,
    rho_iv9        = pop_iv9$rho,        se_rho_iv9     = pop_iv9$se_rho,
    p_gamma_iv9    = NA_real_,           p_rho_iv9      = NA_real_,
    c1_iv9         = pop_iv9$c1,         se_c1_iv9      = pop_iv9$se_c1,   p_c1_iv9 = NA_real_,
    c2_iv9         = pop_iv9$c2,         se_c2_iv9      = pop_iv9$se_c2,   p_c2_iv9 = NA_real_,
    f_stat_iv9     = pop_iv9$f_stat,
    sigma_pi_sq    = sigma_pop,          se_sigma_pi_sq = se_sigma_pop,
    p_sigma_pi_sq  = NA_real_,
    lambda_iv6     = lam_pop_iv6$lambda, se_lambda_iv6  = lam_pop_iv6$se,
    p_lambda_iv6   = NA_real_,
    lambda_iv9     = lam_pop_iv9$lambda, se_lambda_iv9  = lam_pop_iv9$se,
    p_lambda_iv9   = NA_real_,
    n              = nrow(df_pop),
    individuals    = n_distinct(df_pop$a0010),
    stringsAsFactors = FALSE
  ))

  rm(df_pop, pop_iv6, pop_iv9, lam_pop_iv6, lam_pop_iv9)
}


#### Main analysis loop ####
# Plain per-group AH-IV estimates on df_ah, no observation weights.

for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  N_grp        <- length(split_labels)

  #### Diagnostic plots ####
  plot_obs_per_wave(df, split_var, all_var_labels[[split_var]],
                    unname(cov_labels_map[split_var]), split, base_output_path,
                    origin = sce_origin, y_max = y_max_obs, x_break_by = "12 months")
  plot_attrition_by_split(df_comb, split_var, all_var_labels[[split_var]],
                          unname(cov_labels_map[split_var]), split, base_output_path,
                          ah_ids = unique(df_ah$a0010), x_max = 12, x_by = 3,
                          legend_pos = c(0.03, 0.03), legend_just = c("left", "bottom"))
  plot_bin_variance_ts(df_desc, split_var, all_var_labels[[split_var]],
                       unname(cov_labels_map[split_var]), split, base_output_path,
                       origin = sce_origin, x_break_by = "12 months")

  #### AH-IV estimates ####
  res <- conduct_rev_att(split, split_labels, data = df %>% filter(!is.na(!!sym(split_var))))

  #### Group-level sigma_pi_sq (using all valid bin waves) ####
  df_sigma <- df %>%
    filter(!is.na(!!sym(split_var))) %>%
    distinct(a0010, !!sym(split_var)) %>%
    left_join(sigma_pi_sq_ind, by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i)) %>%
    rename(sigma_i = sigma_pi_sq_i)

  sigma_g    <- setNames(numeric(N_grp), split_labels)
  se_sigma_g <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    x <- df_sigma$sigma_i[df_sigma[[split_var]] == i]
    n_g <- length(x)
    if (n_g == 0) { sigma_g[i] <- NA_real_; se_sigma_g[i] <- NA_real_; next }
    sigma_g[i]    <- mean(x)
    se_sigma_g[i] <- sd(x) / sqrt(n_g)
  }

  # Wald test for sigma_pi_sq equality across groups (F-test from OLS)
  df_sigma_test <- df_sigma %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                        labels = split_labels))
  if (n_distinct(df_sigma_test$grp) >= 2 && nrow(df_sigma_test) > N_grp) {
    p_sigma <- anova(lm(sigma_i ~ grp, data = df_sigma_test))[1, "Pr(>F)"]
  } else {
    p_sigma <- NA_real_
  }

  #### Lambda_tilde and Wald tests ####
  # lambda_g = 2 * c1_g * rho_g * sigma_pi_sq_g  (sigma treated as plug-in constant)

  lambda_iv6 <- setNames(numeric(N_grp), split_labels)
  se_lam_iv6 <- setNames(numeric(N_grp), split_labels)
  lambda_iv9 <- setNames(numeric(N_grp), split_labels)
  se_lam_iv9 <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    lbl   <- split_labels[i]
    sig_g <- sigma_g[i]

    for (pfx in c("iv6", "iv9")) {
      nm_c1 <- paste0("c1_", pfx, "_", lbl)
      nm_c2 <- paste0("c2_", pfx, "_", lbl)
      beta  <- if (pfx == "iv6") res$beta_iv6 else res$beta_iv9
      V_full <- if (pfx == "iv6") res$V_iv6   else res$V_iv9
      c1    <- beta[nm_c1]; c2 <- beta[nm_c2]
      V_g   <- V_full[c(nm_c1, nm_c2), c(nm_c1, nm_c2)]
      lam   <- 2 * c1 * (c1 + c2) * sig_g
      grad  <- c(2 * (2 * c1 + c2) * sig_g, 2 * c1 * sig_g)
      se    <- sqrt(as.numeric(t(grad) %*% V_g %*% grad))
      if (pfx == "iv6") { lambda_iv6[i] <- as.numeric(lam); se_lam_iv6[i] <- se }
      else              { lambda_iv9[i] <- as.numeric(lam); se_lam_iv9[i] <- se }
    }
  }

  # Lambda equality Wald tests (sigma_g as plug-in constants in H_fun)
  make_H_lambda <- function(pfx, sigma_g_local) {
    function(b) {
      lam <- sapply(split_labels, function(lbl) {
        c1 <- b[paste0("c1_", pfx, "_", lbl)]
        c2 <- b[paste0("c2_", pfx, "_", lbl)]
        2 * c1 * (c1 + c2) * sigma_g_local[lbl]
      })
      sapply(2:N_grp, function(i) lam[i] - lam[1])
    }
  }

  p_lambda_iv6 <- if (any(is.na(sigma_g))) NA_real_ else
    wald_test(make_H_lambda("iv6", sigma_g), res$beta_iv6, res$V_iv6)
  p_lambda_iv9 <- if (any(is.na(sigma_g))) NA_real_ else
    wald_test(make_H_lambda("iv9", sigma_g), res$beta_iv9, res$V_iv9)

  #### Accumulate results ####
  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    results <- rbind(results, data.frame(
      label          = lbl,
      split          = split,
      is_first       = (i == 1),
      gamma_iv6      = res$gamma_iv6[[lbl]],     se_iv6         = res$se_iv6[[lbl]],
      rho_iv6        = res$rho_iv6[[lbl]],       se_rho_iv6     = res$se_rho_iv6[[lbl]],
      p_gamma_iv6    = if (i == 1) res$p_gamma_iv6  else NA_real_,
      p_rho_iv6      = if (i == 1) res$p_rho_iv6    else NA_real_,
      c1_iv6         = res$c1_iv6[[lbl]],        se_c1_iv6      = res$se_c1_iv6[[lbl]],
      p_c1_iv6       = if (i == 1) res$p_c1_iv6     else NA_real_,
      c2_iv6         = res$c2_iv6[[lbl]],        se_c2_iv6      = res$se_c2_iv6[[lbl]],
      p_c2_iv6       = if (i == 1) res$p_c2_iv6     else NA_real_,
      f_stat_iv6     = res$f_stat_iv6[[lbl]],
      gamma_iv9      = res$gamma_iv9[[lbl]],     se_iv9         = res$se_iv9[[lbl]],
      rho_iv9        = res$rho_iv9[[lbl]],       se_rho_iv9     = res$se_rho_iv9[[lbl]],
      p_gamma_iv9    = if (i == 1) res$p_gamma_iv9  else NA_real_,
      p_rho_iv9      = if (i == 1) res$p_rho_iv9    else NA_real_,
      c1_iv9         = res$c1_iv9[[lbl]],        se_c1_iv9      = res$se_c1_iv9[[lbl]],
      p_c1_iv9       = if (i == 1) res$p_c1_iv9     else NA_real_,
      c2_iv9         = res$c2_iv9[[lbl]],        se_c2_iv9      = res$se_c2_iv9[[lbl]],
      p_c2_iv9       = if (i == 1) res$p_c2_iv9     else NA_real_,
      f_stat_iv9     = res$f_stat_iv9[[lbl]],
      sigma_pi_sq    = sigma_g[[lbl]],           se_sigma_pi_sq = se_sigma_g[[lbl]],
      p_sigma_pi_sq  = if (i == 1) p_sigma          else NA_real_,
      lambda_iv6     = lambda_iv6[[lbl]],        se_lambda_iv6  = se_lam_iv6[[lbl]],
      p_lambda_iv6   = if (i == 1) p_lambda_iv6     else NA_real_,
      lambda_iv9     = lambda_iv9[[lbl]],        se_lambda_iv9  = se_lam_iv9[[lbl]],
      p_lambda_iv9   = if (i == 1) p_lambda_iv9     else NA_real_,
      n              = res$n[[lbl]],
      individuals    = res$individuals[[lbl]],
      stringsAsFactors = FALSE
    ))
  }

  rm(res, df_sigma, df_sigma_test,
     sigma_g, se_sigma_g, lambda_iv6, lambda_iv9, se_lam_iv6, se_lam_iv9)
}


#### Write tables ####

make_revealed_attention_tex_table(
  results,
  instrument   = "iv9",
  sample_label = full_sample_label,
  file         = file.path(base_output_path, "revealed_attention_iv9.tex"),
  splits_info  = us_splits_info
)

make_revealed_attention_tex_table(
  results,
  instrument      = "iv6",
  caption         = paste0("Measurement-Error-Biased Estimation Results (", full_sample_label, ")"),
  file            = file.path(base_output_path, "revealed_attention_iv6.tex"),
  sigma_unchanged = TRUE,
  splits_info     = us_splits_info
)

cat("Tables written to output/US/\n")

plot_gamma_differences(results, base_output_path, comparisons = us_comparisons)
cat("Gamma differences plot written to output/US/\n")

plot_gamma_differences(
  results, base_output_path,
  filename   = "gamma_differences_iv6.png",
  instrument = "iv6",
  comparisons = us_comparisons
)
cat("Gamma differences plot (iv6) written to output/US/\n")


#### Region robustness (iv9 only, no demographic split) ####
# Population-level AH-IV estimate (run_pop_spec / compute_lambda, reused from the population-level
# block above) re-estimated separately within each Census region -- the analogue of the country
# robustness in EA -- to check that the demographic decomposition isn't confounded by regional
# composition. Each household has one region (movers are dropped); the CPI is that region's if
# us_cpi == "regional" and the national series otherwise (then only time variation identifies c2).

region_names <- c("Northeast", "Midwest", "South", "West")

results_region <- data.frame(
  label          = character(),
  c1_iv9         = numeric(), se_c1_iv9      = numeric(),
  c2_iv9         = numeric(), se_c2_iv9      = numeric(),
  f_stat_iv9     = numeric(),
  gamma_iv9      = numeric(), se_iv9         = numeric(),
  rho_iv9        = numeric(), se_rho_iv9     = numeric(),
  sigma_pi_sq    = numeric(), se_sigma_pi_sq = numeric(),
  lambda_iv9     = numeric(), se_lambda_iv9  = numeric(),
  n              = numeric(), individuals    = numeric(),
  stringsAsFactors = FALSE
)

for (rr in region_names) {
  df_pop <- df %>% filter(a0020 == rr)

  pop_iv9_c <- run_pop_spec("E_tm9")

  df_sigma_c <- df_pop %>%
    distinct(a0010) %>%
    left_join(sigma_pi_sq_ind, by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i))
  sigma_c    <- mean(df_sigma_c$sigma_pi_sq_i)
  se_sigma_c <- sd(df_sigma_c$sigma_pi_sq_i) / sqrt(nrow(df_sigma_c))

  lam_c <- compute_lambda(pop_iv9_c, sigma_c)

  results_region <- rbind(results_region, data.frame(
    label          = rr,
    c1_iv9         = pop_iv9_c$c1,    se_c1_iv9      = pop_iv9_c$se_c1,
    c2_iv9         = pop_iv9_c$c2,    se_c2_iv9      = pop_iv9_c$se_c2,
    f_stat_iv9     = pop_iv9_c$f_stat,
    gamma_iv9      = pop_iv9_c$gamma, se_iv9         = pop_iv9_c$se,
    rho_iv9        = pop_iv9_c$rho,   se_rho_iv9     = pop_iv9_c$se_rho,
    sigma_pi_sq    = sigma_c,         se_sigma_pi_sq = se_sigma_c,
    lambda_iv9     = lam_c$lambda,    se_lambda_iv9  = lam_c$se,
    n              = nrow(df_pop),
    individuals    = n_distinct(df_pop$a0010),
    stringsAsFactors = FALSE
  ))
}
rm(df_pop, pop_iv9_c, df_sigma_c, sigma_c, se_sigma_c, lam_c, rr)

make_country_robustness_tex_table(
  results_region,
  caption   = paste0("Estimation Results by Census Region (", full_sample_label, ")"),
  label     = "revealed_attention_iv9_region",
  file      = file.path(base_output_path, "revealed_attention_iv9_region.tex"),
  unit      = "region",
  note_tail = paste0("Regions are the four Census regions reported in the SCE (Northeast, Midwest, ",
                     "South, West); respondents reporting more than one region are excluded.")
)

cat("Region-robustness table written to output/US/\n")


#### Tenure robustness (iv9 only) ####
# Adds d_log_tenure = log(tau_t) - log(tau_{t-3}) to the AH-IV FD equation
# (Gautier et al. 2025 tenure-decay functional form) and re-estimates the
# iv9 (ME-free) spec to check that per-group gamma is not an artifact of
# differential survey-tenure composition across groups. tau_{t-3} (not
# tau_t - 1) matches the Delta_3 spacing of every other regressor in the
# equation: f(tau) = alpha*log(tau) enters the E_t level equation, so
# Delta_3 f = alpha*[log(tau_t) - log(tau_{t-3})]. tau_{t-3} is looked up
# via the same exact-wave join used for E_tm3, so it genuinely varies both
# across individuals (a quarterly-frequency respondent's t-3 observation is
# only 1 completed survey back, vs. 3 for a monthly respondent) and within
# an individual over time if their response frequency changes.
# sigma_pi_sq is unaffected by the tenure control (bin-based), so it is
# recomputed identically to the main loop.

results_tenure <- data.frame(
  label          = character(), split         = character(), is_first      = logical(),
  gamma_iv9      = numeric(),   se_iv9        = numeric(),
  rho_iv9        = numeric(),   se_rho_iv9    = numeric(),
  p_gamma_iv9    = numeric(),   p_rho_iv9     = numeric(),
  c1_iv9         = numeric(),   se_c1_iv9     = numeric(),   p_c1_iv9 = numeric(),
  c2_iv9         = numeric(),   se_c2_iv9     = numeric(),   p_c2_iv9 = numeric(),
  f_stat_iv9     = numeric(),
  sigma_pi_sq    = numeric(),   se_sigma_pi_sq = numeric(), p_sigma_pi_sq = numeric(),
  lambda_iv9     = numeric(),   se_lambda_iv9  = numeric(), p_lambda_iv9  = numeric(),
  n              = numeric(),   individuals    = numeric(),
  stringsAsFactors = FALSE
)

# Population-level tenure-robust estimate
{
  df_pop_t <- df %>% mutate(d_log_tenure = log(tenure) - log(tenure_tm3))
  m_pop_t  <- feols(
    d_E_t ~ 0 + d_infl_tm1 + d_log_tenure | d_E_tm3 ~ 0 + E_tm9,
    data = df_pop_t, cluster = ~a0010, warn = FALSE, notes = FALSE
  )
  c1_pt <- as.numeric(coef(m_pop_t)["fit_d_E_tm3"])
  c2_pt <- as.numeric(coef(m_pop_t)["d_infl_tm1"])
  V_pt  <- vcov(m_pop_t)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]
  grad_pt <- c(-c2_pt / (c1_pt + c2_pt)^2, c1_pt / (c1_pt + c2_pt)^2)

  sigma_pop_t    <- mean(sigma_pi_sq_ind$sigma_pi_sq_i)
  se_sigma_pop_t <- sd(sigma_pi_sq_ind$sigma_pi_sq_i) / sqrt(nrow(sigma_pi_sq_ind))
  lam_pop_t    <- 2 * c1_pt * (c1_pt + c2_pt) * sigma_pop_t
  grad_lam_pt  <- c(2 * (2 * c1_pt + c2_pt) * sigma_pop_t, 2 * c1_pt * sigma_pop_t)
  se_lam_pop_t <- sqrt(as.numeric(t(grad_lam_pt) %*% V_pt %*% grad_lam_pt))

  results_tenure <- rbind(results_tenure, data.frame(
    label          = "combined",
    split          = "population",
    is_first       = TRUE,
    gamma_iv9      = c2_pt / (c1_pt + c2_pt),
    se_iv9         = as.numeric(sqrt(t(grad_pt) %*% V_pt %*% grad_pt)),
    rho_iv9        = c1_pt + c2_pt,
    se_rho_iv9     = sqrt(sum(V_pt)),
    p_gamma_iv9    = NA_real_, p_rho_iv9 = NA_real_,
    c1_iv9         = c1_pt, se_c1_iv9 = sqrt(V_pt[1, 1]), p_c1_iv9 = NA_real_,
    c2_iv9         = c2_pt, se_c2_iv9 = sqrt(V_pt[2, 2]), p_c2_iv9 = NA_real_,
    f_stat_iv9     = tryCatch({
      val <- fitstat(m_pop_t, "ivf")[[1L]][["stat"]]
      if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
    }, error = function(e) NA_real_),
    sigma_pi_sq    = sigma_pop_t, se_sigma_pi_sq = se_sigma_pop_t, p_sigma_pi_sq = NA_real_,
    lambda_iv9     = lam_pop_t, se_lambda_iv9 = se_lam_pop_t, p_lambda_iv9 = NA_real_,
    n              = nrow(df_pop_t),
    individuals    = n_distinct(df_pop_t$a0010),
    stringsAsFactors = FALSE
  ))

  rm(df_pop_t, m_pop_t, c1_pt, c2_pt, V_pt, grad_pt, sigma_pop_t, se_sigma_pop_t,
     lam_pop_t, grad_lam_pt, se_lam_pop_t)
}

# Per-group tenure-robust estimates
for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  N_grp        <- length(split_labels)

  res_t <- conduct_rev_att_tenure(split, split_labels,
                                   data = df %>% filter(!is.na(!!sym(split_var))))

  df_sigma_t <- df %>%
    filter(!is.na(!!sym(split_var))) %>%
    distinct(a0010, !!sym(split_var)) %>%
    left_join(sigma_pi_sq_ind, by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i)) %>%
    rename(sigma_i = sigma_pi_sq_i)

  sigma_g_t    <- setNames(numeric(N_grp), split_labels)
  se_sigma_g_t <- setNames(numeric(N_grp), split_labels)
  for (i in seq_along(split_labels)) {
    x   <- df_sigma_t$sigma_i[df_sigma_t[[split_var]] == i]
    n_g <- length(x)
    if (n_g == 0) { sigma_g_t[i] <- NA_real_; se_sigma_g_t[i] <- NA_real_; next }
    sigma_g_t[i]    <- mean(x)
    se_sigma_g_t[i] <- sd(x) / sqrt(n_g)
  }

  df_sigma_test_t <- df_sigma_t %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                        labels = split_labels))
  p_sigma_t <- if (n_distinct(df_sigma_test_t$grp) >= 2 && nrow(df_sigma_test_t) > N_grp) {
    anova(lm(sigma_i ~ grp, data = df_sigma_test_t))[1, "Pr(>F)"]
  } else {
    NA_real_
  }

  lambda_t    <- setNames(numeric(N_grp), split_labels)
  se_lambda_t <- setNames(numeric(N_grp), split_labels)
  for (i in seq_along(split_labels)) {
    lbl   <- split_labels[i]
    sig_g <- sigma_g_t[i]
    nm_c1 <- paste0("c1_", lbl); nm_c2 <- paste0("c2_", lbl)
    c1  <- res_t$beta[nm_c1]; c2 <- res_t$beta[nm_c2]
    V_g <- res_t$V[c(nm_c1, nm_c2), c(nm_c1, nm_c2)]
    lam  <- 2 * c1 * (c1 + c2) * sig_g
    grad <- c(2 * (2 * c1 + c2) * sig_g, 2 * c1 * sig_g)
    lambda_t[i]    <- as.numeric(lam)
    se_lambda_t[i] <- sqrt(as.numeric(t(grad) %*% V_g %*% grad))
  }

  make_H_lambda_t <- function(sigma_g_local) {
    function(b) {
      lam <- sapply(split_labels, function(lbl) {
        c1 <- b[paste0("c1_", lbl)]; c2 <- b[paste0("c2_", lbl)]
        2 * c1 * (c1 + c2) * sigma_g_local[lbl]
      })
      sapply(2:N_grp, function(i) lam[i] - lam[1])
    }
  }
  p_lambda_t <- if (any(is.na(sigma_g_t))) NA_real_ else
    wald_test(make_H_lambda_t(sigma_g_t), res_t$beta, res_t$V)

  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    results_tenure <- rbind(results_tenure, data.frame(
      label          = lbl,
      split          = split,
      is_first       = (i == 1),
      gamma_iv9      = res_t$gamma[[lbl]],     se_iv9         = res_t$se_gamma[[lbl]],
      rho_iv9        = res_t$rho[[lbl]],       se_rho_iv9     = res_t$se_rho[[lbl]],
      p_gamma_iv9    = if (i == 1) res_t$p_gamma else NA_real_,
      p_rho_iv9      = if (i == 1) res_t$p_rho   else NA_real_,
      c1_iv9         = res_t$c1[[lbl]],        se_c1_iv9      = res_t$se_c1[[lbl]],
      p_c1_iv9       = if (i == 1) res_t$p_c1    else NA_real_,
      c2_iv9         = res_t$c2[[lbl]],        se_c2_iv9      = res_t$se_c2[[lbl]],
      p_c2_iv9       = if (i == 1) res_t$p_c2    else NA_real_,
      f_stat_iv9     = res_t$f_stat[[lbl]],
      sigma_pi_sq    = sigma_g_t[[lbl]],       se_sigma_pi_sq = se_sigma_g_t[[lbl]],
      p_sigma_pi_sq  = if (i == 1) p_sigma_t     else NA_real_,
      lambda_iv9     = lambda_t[[lbl]],        se_lambda_iv9  = se_lambda_t[[lbl]],
      p_lambda_iv9   = if (i == 1) p_lambda_t    else NA_real_,
      n              = res_t$n[[lbl]],
      individuals    = res_t$individuals[[lbl]],
      stringsAsFactors = FALSE
    ))
  }

  rm(res_t, df_sigma_t, df_sigma_test_t, sigma_g_t, se_sigma_g_t,
     lambda_t, se_lambda_t, p_sigma_t, p_lambda_t)
}

make_revealed_attention_tex_table(
  results_tenure,
  instrument      = "iv9",
  caption         = paste0("Estimation Results -- Robust to Survey-Tenure Effects (", full_sample_label, ")"),
  label           = "revealed_attention_iv9_tenure",
  file            = file.path(base_output_path, "revealed_attention_iv9_tenure.tex"),
  sigma_unchanged = TRUE,
  splits_info     = us_splits_info
)

cat("Tenure-robustness table written to output/US/\n")

plot_gamma_differences(
  results_tenure, base_output_path,
  filename = "gamma_differences_tenure.png",
  comparisons = us_comparisons
)
cat("Gamma differences plot (tenure) written to output/US/\n")


#### Rounding-based robustness check (iv9 only) ####
# Alternative, model-free stand-in for sigma_pi^2 following the rounding logic
# of Binder (2017): a respondent who rounds their 12m-ahead point forecast
# (Q8v2part2) to a coarser grid is presumed less certain about future inflation,
# since claiming false precision would not be worthwhile under high genuine
# uncertainty. This is a direct port of the individual rounding-propensity
# and implied-variance computation from the pre-decomposition pipeline
# (code/old_code/before_me_revolution/EA_analysis.R lines 22-76), which
# computed the SAME uniform-interval variance formula there for a different
# purpose (a measurement-error variance used for AH-IV bias correction).
# Reusing it as a sigma_pi^2 stand-in is a reinterpretation, not a straight
# port -- flagged as such in 06_discussion.tex, along with a caveat that
# rounding propensity also correlates with numeracy, which is exactly the
# kind of thing that could instead be driving lambda_tilde (information
# costs) rather than sigma_pi^2 (uncertainty). Unlike the old code, no
# within-bin CP weighting is applied (that machinery has since been removed
# from the pipeline) -- all group aggregates below are plain, unweighted
# means over AH-sample individuals.

rounding_ind <- core_us %>%
  filter(a0010 %in% ah_ids) %>%
  transmute(
    a0010,
    round_to_0_5 = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 0.5 == 0, 1, 0),
    round_to_1   = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 1   == 0, 1, 0),
    round_to_2   = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 2   == 0, 1, 0),
    round_to_2_5 = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 2.5 == 0, 1, 0),
    round_to_5   = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 5   == 0, 1, 0),
    round_to_10  = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 10  == 0, 1, 0),
    round_to_20  = ifelse(exp_infl_1y_pf != 0 & exp_infl_1y_pf %% 20  == 0, 1, 0)
  ) %>%
  group_by(a0010) %>%
  summarise(
    p_0_5 = mean(round_to_0_5, na.rm = TRUE),
    p_1   = mean(round_to_1,   na.rm = TRUE),
    p_2   = mean(round_to_2,   na.rm = TRUE),
    p_2_5 = mean(round_to_2_5, na.rm = TRUE),
    p_5   = mean(round_to_5,   na.rm = TRUE),
    p_10  = mean(round_to_10,  na.rm = TRUE),
    p_20  = mean(round_to_20,  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Corrected propensities remove double-counting across grid levels
    # (a value divisible by 10 is trivially also divisible by 5, 2, 1, 0.5, ...).
    corr_0_5 = p_0_5 - p_1   - p_2_5 + p_5,
    corr_1   = p_1   - p_2   - p_5   + p_10,
    corr_2   = p_2   - p_10,
    corr_2_5 = p_2_5 - p_5,
    corr_5   = p_5   - p_10,
    corr_10  = p_10  - p_20,
    corr_20  = p_20,
    sigma_round_sq_i = corr_0_5 * (bring_to_qoq(0.5)^2 / 12) +
                       corr_1   * (bring_to_qoq(1)^2   / 12) +
                       corr_2   * (bring_to_qoq(2)^2   / 12) +
                       corr_2_5 * (bring_to_qoq(2.5)^2 / 12) +
                       corr_5   * (bring_to_qoq(5)^2   / 12) +
                       corr_10  * (bring_to_qoq(10)^2  / 12) +
                       corr_20  * (bring_to_qoq(20)^2  / 12)
  ) %>%
  filter(!is.na(sigma_round_sq_i))

rounding_by_ind <- ind_demog %>%
  inner_join(rounding_ind, by = "a0010")

summarize_rounding <- function(data) {
  data.frame(
    raw_0_5  = mean(data$p_0_5),  raw_1  = mean(data$p_1),  raw_2  = mean(data$p_2),
    raw_2_5  = mean(data$p_2_5),  raw_5  = mean(data$p_5),  raw_10 = mean(data$p_10),
    raw_20   = mean(data$p_20),
    corr_0_5 = mean(data$corr_0_5), corr_1 = mean(data$corr_1), corr_2 = mean(data$corr_2),
    corr_2_5 = mean(data$corr_2_5), corr_5 = mean(data$corr_5), corr_10 = mean(data$corr_10),
    corr_20  = mean(data$corr_20),
    sigma_round_sq    = mean(data$sigma_round_sq_i),
    se_sigma_round_sq = sd(data$sigma_round_sq_i) / sqrt(nrow(data)),
    n_ind             = nrow(data),
    stringsAsFactors  = FALSE
  )
}

#### Descriptive table: raw + corrected rounding propensities by group ####

rounding_desc <- data.frame()

rounding_desc <- rbind(rounding_desc, cbind(
  label = "combined", split = "population",
  summarize_rounding(rounding_by_ind)
))

for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  for (i in seq_along(split_labels)) {
    lbl   <- split_labels[i]
    d_sub <- rounding_by_ind %>% filter(!!sym(split_var) == i)
    if (nrow(d_sub) == 0) next
    rounding_desc <- rbind(rounding_desc, cbind(
      label = lbl, split = split,
      summarize_rounding(d_sub)
    ))
  }
}

# Scaling factor of the rounding-based sigma^2 stand-in relative to the
# bin-based sigma_pi^2 (from the main `results` table), for the same group.
rounding_desc <- rounding_desc %>%
  left_join(results %>% select(label, split, sigma_pi_sq), by = c("label", "split")) %>%
  mutate(sigma_round_ratio = sigma_round_sq / sigma_pi_sq)

make_rounding_prop_tex_table(
  rounding_desc,
  file = file.path(base_output_path, "rounding_propensities.tex"),
  splits_order = us_splits_order_round,
  pf_name      = "Q8v2part2"
)

cat("Rounding-propensity table written to output/US/\n")


#### "Stand-in" attention table: sigma_pi^2 replaced by sigma_round_sq ####
# Same gamma/rho/c1/c2/F-stat as the main iv9 table (identical regression,
# re-run here only to recover beta_iv9/V_iv9 for the lambda Wald test);
# only sigma_round_sq and the resulting lambda_round differ.

results_round <- data.frame(
  label             = character(), split          = character(), is_first = logical(),
  c1_iv9            = numeric(),   se_c1_iv9      = numeric(), p_c1_iv9 = numeric(),
  c2_iv9            = numeric(),   se_c2_iv9      = numeric(), p_c2_iv9 = numeric(),
  f_stat_iv9        = numeric(),
  gamma_iv9         = numeric(),   se_iv9         = numeric(), p_gamma_iv9 = numeric(),
  rho_iv9           = numeric(),   se_rho_iv9     = numeric(), p_rho_iv9   = numeric(),
  sigma_round_sq    = numeric(),   se_sigma_round_sq = numeric(), p_sigma_round_sq = numeric(),
  lambda_round      = numeric(),   se_lambda_round   = numeric(), p_lambda_round = numeric(),
  n                 = numeric(),   individuals       = numeric(),
  stringsAsFactors  = FALSE
)

# Population-level
{
  df_pop    <- df
  pop_iv9_r <- run_pop_spec("E_tm9")
  pop_round_row <- rounding_desc[rounding_desc$split == "population", ]
  lam_round_pop <- compute_lambda(pop_iv9_r, pop_round_row$sigma_round_sq)

  results_round <- rbind(results_round, data.frame(
    label             = "combined", split = "population", is_first = TRUE,
    c1_iv9            = pop_iv9_r$c1,    se_c1_iv9 = pop_iv9_r$se_c1, p_c1_iv9 = NA_real_,
    c2_iv9            = pop_iv9_r$c2,    se_c2_iv9 = pop_iv9_r$se_c2, p_c2_iv9 = NA_real_,
    f_stat_iv9        = pop_iv9_r$f_stat,
    gamma_iv9         = pop_iv9_r$gamma, se_iv9    = pop_iv9_r$se,    p_gamma_iv9 = NA_real_,
    rho_iv9           = pop_iv9_r$rho,   se_rho_iv9 = pop_iv9_r$se_rho, p_rho_iv9 = NA_real_,
    sigma_round_sq    = pop_round_row$sigma_round_sq,
    se_sigma_round_sq = pop_round_row$se_sigma_round_sq, p_sigma_round_sq = NA_real_,
    lambda_round      = lam_round_pop$lambda, se_lambda_round = lam_round_pop$se,
    p_lambda_round    = NA_real_,
    n                 = nrow(df_pop), individuals = n_distinct(df_pop$a0010),
    stringsAsFactors  = FALSE
  ))
  rm(df_pop, pop_iv9_r, pop_round_row, lam_round_pop)
}

for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  N_grp        <- length(split_labels)

  res_r <- conduct_rev_att(split, split_labels, data = df %>% filter(!is.na(!!sym(split_var))))

  sigma_round_g    <- setNames(numeric(N_grp), split_labels)
  se_sigma_round_g <- setNames(numeric(N_grp), split_labels)
  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    rr  <- rounding_desc[rounding_desc$split == split & rounding_desc$label == lbl, ]
    sigma_round_g[i]    <- rr$sigma_round_sq
    se_sigma_round_g[i] <- rr$se_sigma_round_sq
  }

  df_sigma_round_test <- rounding_by_ind %>%
    filter(!is.na(!!sym(split_var))) %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels), labels = split_labels))
  p_sigma_round <- if (n_distinct(df_sigma_round_test$grp) >= 2 && nrow(df_sigma_round_test) > N_grp) {
    anova(lm(sigma_round_sq_i ~ grp, data = df_sigma_round_test))[1, "Pr(>F)"]
  } else {
    NA_real_
  }

  lambda_round    <- setNames(numeric(N_grp), split_labels)
  se_lambda_round <- setNames(numeric(N_grp), split_labels)
  for (i in seq_along(split_labels)) {
    lbl   <- split_labels[i]
    sig_g <- sigma_round_g[i]
    nm_c1 <- paste0("c1_iv9_", lbl); nm_c2 <- paste0("c2_iv9_", lbl)
    c1  <- res_r$beta_iv9[nm_c1]; c2 <- res_r$beta_iv9[nm_c2]
    V_g <- res_r$V_iv9[c(nm_c1, nm_c2), c(nm_c1, nm_c2)]
    lam  <- 2 * c1 * (c1 + c2) * sig_g
    grad <- c(2 * (2 * c1 + c2) * sig_g, 2 * c1 * sig_g)
    lambda_round[i]    <- as.numeric(lam)
    se_lambda_round[i] <- sqrt(as.numeric(t(grad) %*% V_g %*% grad))
  }

  make_H_lambda_round <- function(sigma_g_local) {
    function(b) {
      lam <- sapply(split_labels, function(lbl) {
        c1 <- b[paste0("c1_iv9_", lbl)]; c2 <- b[paste0("c2_iv9_", lbl)]
        2 * c1 * (c1 + c2) * sigma_g_local[lbl]
      })
      sapply(2:N_grp, function(i) lam[i] - lam[1])
    }
  }
  p_lambda_round <- wald_test(make_H_lambda_round(sigma_round_g), res_r$beta_iv9, res_r$V_iv9)

  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    results_round <- rbind(results_round, data.frame(
      label             = lbl, split = split, is_first = (i == 1),
      c1_iv9            = res_r$c1_iv9[[lbl]],    se_c1_iv9 = res_r$se_c1_iv9[[lbl]],
      p_c1_iv9          = if (i == 1) res_r$p_c1_iv9 else NA_real_,
      c2_iv9            = res_r$c2_iv9[[lbl]],    se_c2_iv9 = res_r$se_c2_iv9[[lbl]],
      p_c2_iv9          = if (i == 1) res_r$p_c2_iv9 else NA_real_,
      f_stat_iv9        = res_r$f_stat_iv9[[lbl]],
      gamma_iv9         = res_r$gamma_iv9[[lbl]], se_iv9    = res_r$se_iv9[[lbl]],
      p_gamma_iv9       = if (i == 1) res_r$p_gamma_iv9 else NA_real_,
      rho_iv9           = res_r$rho_iv9[[lbl]],   se_rho_iv9 = res_r$se_rho_iv9[[lbl]],
      p_rho_iv9         = if (i == 1) res_r$p_rho_iv9 else NA_real_,
      sigma_round_sq    = sigma_round_g[[lbl]],   se_sigma_round_sq = se_sigma_round_g[[lbl]],
      p_sigma_round_sq  = if (i == 1) p_sigma_round else NA_real_,
      lambda_round      = lambda_round[[lbl]],    se_lambda_round   = se_lambda_round[[lbl]],
      p_lambda_round    = if (i == 1) p_lambda_round else NA_real_,
      n                 = res_r$n[[lbl]],         individuals       = res_r$individuals[[lbl]],
      stringsAsFactors  = FALSE
    ))
  }

  rm(res_r, sigma_round_g, se_sigma_round_g, lambda_round, se_lambda_round,
     p_lambda_round, df_sigma_round_test, p_sigma_round)
}

make_rounding_robustness_tex_table(
  results_round,
  caption = paste0("Estimation Results -- Rounding-Based Prior Uncertainty $\\sigma_\\pi^2$ (",
                   full_sample_label, ")"),
  file    = file.path(base_output_path, "revealed_attention_iv9_rounding.tex"),
  splits_info = us_splits_info,
  pf_name     = "Q8v2part2"
)

cat("Rounding-robustness table written to output/US/\n")

plot_gamma_differences(
  results_round, base_output_path,
  filename   = "gamma_differences_rounding.png",
  sigma_col  = "sigma_round_sq",
  lambda_col = "lambda_round",
  comparisons = us_comparisons
)

cat("Rounding-based gamma differences plot written to output/US/\n")


#### Time-window population estimates (quick-and-dirty) ####
# Sorted by a0030 = wave of current expectation E_t (the LHS variable).
# Wave index: a0030 = months since Jun 2013 + 1, so Dec 2019 = 79, Jan 2020 = 80.

tw_windows <- list(
  "Mar 2014 - Dec 2019" = c(-Inf,  79),
  "Jan 2020 - end"      = c(80L,  Inf)
)

df_tw_base <- df %>% filter(!is.na(E_tm9), !is.na(E_tm6))

run_pop_tw <- function(data, instrument) {
  m  <- feols(
    as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", instrument)),
    data = data, cluster = ~a0010, warn = FALSE, notes = FALSE
  )
  c1 <- as.numeric(coef(m)["fit_d_E_tm3"])
  c2 <- as.numeric(coef(m)["d_infl_tm1"])
  f  <- tryCatch({
    val <- fitstat(m, "ivf")[[1L]][["stat"]]
    if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
  }, error = function(e) NA_real_)
  list(c1 = c1, c2 = c2, gamma = c2 / (c1 + c2), rho = c1 + c2, f_stat = f)
}

cat("\n=== Population estimates by time window (iv9, ME-free) ===\n")
cat(sprintf("%-22s  %7s  %7s  %7s  %7s  %10s  %8s  %7s  %6s\n",
            "Window", "c1", "c2", "gamma", "rho", "sigma_pi_sq", "lambda", "F-stat", "n"))
cat(strrep("-", 95), "\n")

for (nm in names(tw_windows)) {
  lo <- tw_windows[[nm]][1]; hi <- tw_windows[[nm]][2]
  df_w <- df_tw_base %>% filter(a0030 >= lo, a0030 <= hi)
  if (nrow(df_w) < 30) { cat(sprintf("%-22s  too few obs (%d)\n", nm, nrow(df_w))); next }
  sp      <- run_pop_tw(df_w, "E_tm9")
  sig_w   <- mean(sigma_ind_window(unique(df_w$a0010), lo, hi)$sigma_i)
  lam_w   <- 2 * sp$c1 * (sp$c1 + sp$c2) * sig_w
  cat(sprintf("%-22s  %7.3f  %7.3f  %7.3f  %7.3f  %10.4f  %8.4f  %7.1f  %6d\n",
              nm, sp$c1, sp$c2, sp$gamma, sp$rho, sig_w, lam_w, sp$f_stat, nrow(df_w)))
}
cat("\n")


#### Time-window analysis (iv9, unweighted, all splits) ####

tw_full_windows <- list(
  w1 = c(-Inf, 79),
  w2 = c(80,  Inf)
)

w1_lo_wave <- min(df$a0030[df$a0030 <= tw_full_windows$w1[2]])
w1_hi_wave <- tw_full_windows$w1[2]
w2_lo_wave <- tw_full_windows$w2[1]
w2_hi_wave <- max(df$a0030[df$a0030 >= tw_full_windows$w2[1]])

w1_label      <- paste0(wave_to_label(w1_lo_wave), "--",  wave_to_label(w1_hi_wave))
w2_label      <- paste0(wave_to_label(w2_lo_wave), "--",  wave_to_label(w2_hi_wave))
w1_label_plot <- paste0(wave_to_label(w1_lo_wave), " – ", wave_to_label(w1_hi_wave))
w2_label_plot <- paste0(wave_to_label(w2_lo_wave), " – ", wave_to_label(w2_hi_wave))

run_tw_full <- function(df_all, wave_lo, wave_hi, splits, all_var_labels, cov_labels_map) {
  df_tw <- df_all %>% filter(a0030 >= wave_lo, a0030 <= wave_hi)
  cat(sprintf("  Window [%s, %s]: %d obs, %d individuals\n",
              wave_lo, wave_hi, nrow(df_tw), n_distinct(df_tw$a0010)))

  res_tw <- data.frame()

  #### Population-level row (iv9 only, over all groups) ####
  m_pop <- feols(
    d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
    data = df_tw, cluster = ~a0010, warn = FALSE, notes = FALSE
  )
  c1_p <- as.numeric(coef(m_pop)["fit_d_E_tm3"])
  c2_p <- as.numeric(coef(m_pop)["d_infl_tm1"])
  V_p  <- vcov(m_pop)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]
  grad_p   <- c(-c2_p / (c1_p + c2_p)^2, c1_p / (c1_p + c2_p)^2)
  f_stat_p <- tryCatch({
    val <- fitstat(m_pop, "ivf")[[1L]][["stat"]]
    if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
  }, error = function(e) NA_real_)

  df_sigma_p <- sigma_ind_window(unique(df_tw$a0010), wave_lo, wave_hi)
  sigma_p    <- mean(df_sigma_p$sigma_i)
  se_sigma_p <- sd(df_sigma_p$sigma_i) / sqrt(nrow(df_sigma_p))

  lam_p      <- 2 * c1_p * (c1_p + c2_p) * sigma_p
  grad_lam_p <- c(2 * (2 * c1_p + c2_p) * sigma_p, 2 * c1_p * sigma_p)
  se_lam_p   <- sqrt(as.numeric(t(grad_lam_p) %*% V_p %*% grad_lam_p))

  res_tw <- rbind(res_tw, data.frame(
    label          = "combined",
    split          = "population",
    is_first       = TRUE,
    gamma_iv6      = NA_real_, se_iv6         = NA_real_,
    rho_iv6        = NA_real_, se_rho_iv6     = NA_real_,
    p_gamma_iv6    = NA_real_, p_rho_iv6      = NA_real_,
    c1_iv6         = NA_real_, se_c1_iv6      = NA_real_, p_c1_iv6 = NA_real_,
    c2_iv6         = NA_real_, se_c2_iv6      = NA_real_, p_c2_iv6 = NA_real_,
    f_stat_iv6     = NA_real_,
    gamma_iv9      = c2_p / (c1_p + c2_p),
    se_iv9         = as.numeric(sqrt(t(grad_p) %*% V_p %*% grad_p)),
    rho_iv9        = c1_p + c2_p,
    se_rho_iv9     = sqrt(sum(V_p)),
    p_gamma_iv9    = NA_real_, p_rho_iv9      = NA_real_,
    c1_iv9         = c1_p, se_c1_iv9 = sqrt(V_p[1, 1]), p_c1_iv9 = NA_real_,
    c2_iv9         = c2_p, se_c2_iv9 = sqrt(V_p[2, 2]), p_c2_iv9 = NA_real_,
    f_stat_iv9     = f_stat_p,
    sigma_pi_sq    = sigma_p,   se_sigma_pi_sq = se_sigma_p,   p_sigma_pi_sq = NA_real_,
    lambda_iv6     = NA_real_,  se_lambda_iv6  = NA_real_,     p_lambda_iv6  = NA_real_,
    lambda_iv9     = lam_p,     se_lambda_iv9  = se_lam_p,     p_lambda_iv9  = NA_real_,
    n              = nrow(df_tw),
    individuals    = n_distinct(df_tw$a0010),
    stringsAsFactors = FALSE
  ))
  rm(m_pop, c1_p, c2_p, V_p, grad_p, f_stat_p, df_sigma_p, sigma_p, se_sigma_p,
     lam_p, grad_lam_p, se_lam_p)

  for (split in splits) {
    split_var    <- paste0(split, "_var")
    split_labels <- unname(all_var_labels[[split_var]])
    N_grp        <- length(split_labels)

    df_for_split <- df_tw %>% filter(!is.na(!!sym(split_var)))

    # AH-IV estimates (iv9 only)
    res <- conduct_rev_att(split, split_labels, data = df_for_split)

    # Group-level sigma_pi_sq (unweighted)
    df_sigma <- df_for_split %>%
      distinct(a0010, !!sym(split_var)) %>%
      inner_join(sigma_ind_window(unique(df_for_split$a0010), wave_lo, wave_hi), by = "a0010")

    sigma_g    <- setNames(numeric(N_grp), split_labels)
    se_sigma_g <- setNames(numeric(N_grp), split_labels)

    for (i in seq_along(split_labels)) {
      x <- df_sigma$sigma_i[df_sigma[[split_var]] == i]
      n_g <- length(x)
      if (n_g == 0) { sigma_g[i] <- NA_real_; se_sigma_g[i] <- NA_real_; next }
      sigma_g[i]    <- mean(x)
      se_sigma_g[i] <- sd(x) / sqrt(n_g)
    }

    # Sigma equality test
    df_sigma_test <- df_sigma %>%
      mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                          labels = split_labels))
    p_sigma <- if (n_distinct(df_sigma_test$grp) >= 2 && nrow(df_sigma_test) > N_grp) {
      anova(lm(sigma_i ~ grp, data = df_sigma_test))[1, "Pr(>F)"]
    } else NA_real_

    # Lambda_tilde (iv9 only)
    lambda_iv9 <- setNames(numeric(N_grp), split_labels)
    se_lam_iv9 <- setNames(numeric(N_grp), split_labels)

    for (i in seq_along(split_labels)) {
      lbl   <- split_labels[i]
      sig_g <- sigma_g[i]
      nm_c1 <- paste0("c1_iv9_", lbl)
      nm_c2 <- paste0("c2_iv9_", lbl)
      c1    <- res$beta_iv9[nm_c1]; c2 <- res$beta_iv9[nm_c2]
      V_g   <- res$V_iv9[c(nm_c1, nm_c2), c(nm_c1, nm_c2)]
      lam   <- 2 * c1 * (c1 + c2) * sig_g
      grad  <- c(2 * (2 * c1 + c2) * sig_g, 2 * c1 * sig_g)
      lambda_iv9[i] <- as.numeric(lam)
      se_lam_iv9[i] <- sqrt(as.numeric(t(grad) %*% V_g %*% grad))
    }

    make_H_lambda_tw <- function(b) {
      lam <- sapply(split_labels, function(lbl) {
        c1 <- b[paste0("c1_iv9_", lbl)]
        c2 <- b[paste0("c2_iv9_", lbl)]
        2 * c1 * (c1 + c2) * sigma_g[lbl]
      })
      sapply(2:N_grp, function(i) lam[i] - lam[1])
    }
    p_lambda_iv9 <- if (any(is.na(sigma_g))) NA_real_ else
      wald_test(make_H_lambda_tw, res$beta_iv9, res$V_iv9)

    # Accumulate
    for (i in seq_along(split_labels)) {
      lbl <- split_labels[i]
      res_tw <- rbind(res_tw, data.frame(
        label          = lbl,
        split          = split,
        is_first       = (i == 1),
        gamma_iv6      = NA_real_,           se_iv6         = NA_real_,
        rho_iv6        = NA_real_,           se_rho_iv6     = NA_real_,
        p_gamma_iv6    = NA_real_,           p_rho_iv6      = NA_real_,
        c1_iv6         = NA_real_,           se_c1_iv6      = NA_real_,
        p_c1_iv6       = NA_real_,
        c2_iv6         = NA_real_,           se_c2_iv6      = NA_real_,
        p_c2_iv6       = NA_real_,
        f_stat_iv6     = NA_real_,
        gamma_iv9      = res$gamma_iv9[[lbl]],     se_iv9         = res$se_iv9[[lbl]],
        rho_iv9        = res$rho_iv9[[lbl]],       se_rho_iv9     = res$se_rho_iv9[[lbl]],
        p_gamma_iv9    = if (i == 1) res$p_gamma_iv9  else NA_real_,
        p_rho_iv9      = if (i == 1) res$p_rho_iv9    else NA_real_,
        c1_iv9         = res$c1_iv9[[lbl]],        se_c1_iv9      = res$se_c1_iv9[[lbl]],
        p_c1_iv9       = if (i == 1) res$p_c1_iv9     else NA_real_,
        c2_iv9         = res$c2_iv9[[lbl]],        se_c2_iv9      = res$se_c2_iv9[[lbl]],
        p_c2_iv9       = if (i == 1) res$p_c2_iv9     else NA_real_,
        f_stat_iv9     = res$f_stat_iv9[[lbl]],
        sigma_pi_sq    = sigma_g[[lbl]],           se_sigma_pi_sq = se_sigma_g[[lbl]],
        p_sigma_pi_sq  = if (i == 1) p_sigma          else NA_real_,
        lambda_iv6     = NA_real_,                 se_lambda_iv6  = NA_real_,
        p_lambda_iv6   = NA_real_,
        lambda_iv9     = lambda_iv9[[lbl]],        se_lambda_iv9  = se_lam_iv9[[lbl]],
        p_lambda_iv9   = if (i == 1) p_lambda_iv9     else NA_real_,
        n              = res$n[[lbl]],
        individuals    = res$individuals[[lbl]],
        stringsAsFactors = FALSE
      ))
    }
  }

  res_tw
}

cat("\n=== Full time-window analysis (iv9, unweighted) ===\n")

results_w1 <- run_tw_full(df, tw_full_windows$w1[1], tw_full_windows$w1[2],
                           splits, all_var_labels, cov_labels_map)
results_w2 <- run_tw_full(df, tw_full_windows$w2[1], tw_full_windows$w2[2],
                           splits, all_var_labels, cov_labels_map)

make_revealed_attention_tex_table(
  results_w1,
  instrument   = "iv9",
  sample_label = w1_label,
  caption      = paste0("Estimation Results Sample Window: ", w1_label),
  label        = "revealed_attention_iv9_w1",
  file         = file.path(base_output_path, "revealed_attention_iv9_w1.tex"),
  corner_label = "\\textbf{Sample Split}",
  splits_info  = us_splits_info
)

make_revealed_attention_tex_table(
  results_w2,
  instrument   = "iv9",
  sample_label = w2_label,
  caption      = paste0("Estimation Results Sample Window: ", w2_label),
  label        = "revealed_attention_iv9_w2",
  file         = file.path(base_output_path, "revealed_attention_iv9_w2.tex"),
  corner_label = "\\textbf{Sample Split}",
  splits_info  = us_splits_info
)

cat("Time-window tables written to output/US/\n")

plot_gamma_differences_multi(
  results_list = setNames(list(results_w1, results_w2), c(w1_label_plot, w2_label_plot)),
  output_path = base_output_path,
  filename    = "gamma_differences_windows.png",
  bar_hw      = 0.20,
  height      = 7.2,
  comparisons = us_comparisons
)
cat("Time-window gamma differences plot written to output/US/\n")

plot_gamma_differences_multi(
  results_list = setNames(list(results_w1, results_w2), c(w1_label_plot, w2_label_plot)),
  output_path = base_output_path,
  filename    = "gamma_differences_windows_shares.png",
  bar_hw      = 0.20,
  height      = 7.2,
  mode        = "shares",
  comparisons = us_comparisons
)
cat("Time-window gamma differences shares plot written to output/US/\n")

plot_gamma_differences_multi_combined(
  results_list = setNames(list(results_w1, results_w2), c(w1_label_plot, w2_label_plot)),
  output_path = base_output_path,
  filename    = "gamma_differences_windows_combined.png",
  bar_hw      = 0.20,
  comparisons = us_comparisons
)
cat("Time-window gamma differences combined plot written to output/US/\n")
