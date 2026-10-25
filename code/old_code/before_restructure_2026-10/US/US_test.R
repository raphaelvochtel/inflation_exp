#### US_test: gamma differences with a "true" iv6 sample ####
# Test script, not part of the productive pipeline (US_analysis.R is untouched).
# Run:  source("code/US/US_master.R"); source("code/US/US_test.R")
#
# The iv6 results of US_analysis.R are estimated on the iv9-filtered sample (df_ah requires E_{t-9},
# i.e. SCE tenure >= 10 months, at most 3 AH obs per respondent). Here the sample only requires what
# iv6 needs (E_t, E_{t-3}, E_{t-6}, d_infl_{t-1}: tenure >= 7 months, up to 6 AH obs per respondent),
# everything else as in US_analysis.R: winsorization, swing filter, exact-wave joins, regional CPI,
# no weights, sigma_pi^2 from Q9 on the raw observations (waves t, t-3, t-6) of the retained AH obs.
# The sample/sigma/estimation code below is a copy of the US_analysis.R logic (sections "AH first-
# difference dataset" to "Main analysis loop") -- keep in sync if that changes.
#
# Variants (each: plot + results CSV in output/US_test/):
#   iv6_true           all waves
#   iv6_true_2021plus  only AH obs with t >= Jan 2021 (the period covered by the EA sample; the
#                      sample is cut after the swing filter, as in the time-window robustness)

if (!exists("lob") || !exists("input_data_path") || !grepl("FED SCE", input_data_path))
  stop("Source code/US/US_master.R first.")

out_path <- file.path(my_dir, "output", "US_test")
dir.create(out_path, recursive = TRUE, showWarnings = FALSE)


#### Data (everything in US_analysis.R above the AH sample, evaluated unchanged) ####
if (!exists("df_comb")) {
  src  <- readLines(file.path(my_dir, "code", "US", "US_analysis.R"))
  stop_at <- grep("^#### AH first-difference dataset ####", src)[1]
  if (is.na(stop_at)) stop("Marker '#### AH first-difference dataset ####' not found in US_analysis.R")
  eval(parse(text = src[seq_len(stop_at - 1L)]), envir = globalenv())
  rm(src, stop_at)
}


#### Lookup, demographics, labels, comparisons ####

ah_lookup6 <- df_comb %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < lob | exp_infl_1y_pf > upb,
      NA_real_, exp_infl_1y_pf
    ),
    E_t = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(E_t), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
  select(a0010, a0030, E_t, infl_tm1, tenure)

ind_demog6 <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, gender_var, age_var, quint_var, educ_var)

# Bracket system of the SCE density question Q9, same as in US_analysis.R
bin_spec_us <- list(
  b10 = list(wave_min = 0L, wave_max = 1000L, cols = paste0("Q9_bin", 1:10),
             mid   = c(14, 10, 6, 3, 1, -1, -3, -6, -10, -14),
             width = c(4, 4, 4, 2, 2, 2, 2, 4, 4, 4),
             assign = function(x) 10L - findInterval(x, c(-12, -8, -4, -2, 0, 2, 4, 8, 12)))
)

splits <- c("gender", "age", "quint", "educ")

all_var_labels6 <- list(
  gender_var = c("1" = "male", "2" = "female"),
  age_var    = c("1" = "18-34", "2" = "35-49", "3" = "50-70", "4" = "71+"),
  quint_var  = c("1" = "Q1", "2" = "Q2", "3" = "Q3", "4" = "Q4", "5" = "Q5"),
  educ_var   = c("1" = "HS or less", "2" = "some college", "3" = "college")
)

# Reference group = middle category, as in US_analysis.R
us_comparisons_t <- list(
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

est_iv6_true <- function(split, split_labels, data, sigma_ind) {
  split_var <- paste0(split, "_var")
  bind_rows(lapply(seq_along(split_labels), function(i) {
    df_g <- data %>% filter(!!sym(split_var) == i)
    m    <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                  data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE)
    nm   <- c("fit_d_E_tm3", "d_infl_tm1")
    c1   <- as.numeric(coef(m)[nm[1L]])
    c2   <- as.numeric(coef(m)[nm[2L]])
    V    <- vcov(m)[nm, nm]
    grad <- c(-c2, c1) / (c1 + c2)^2
    sig  <- mean(sigma_ind$sigma_pi_sq_i[sigma_ind$a0010 %in% df_g$a0010])
    data.frame(
      label       = split_labels[i],  split      = split,
      gamma_iv6   = c2 / (c1 + c2),   se_iv6     = sqrt(as.numeric(t(grad) %*% V %*% grad)),
      rho_iv6     = c1 + c2,          se_rho_iv6 = sqrt(sum(V)),
      c1_iv6      = c1,               c2_iv6     = c2,
      f_stat_iv6  = tryCatch({
        val <- fitstat(m, "ivf")[[1L]][["stat"]]
        if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
      }, error = function(e) NA_real_),
      sigma_pi_sq = sig,
      lambda_iv6  = 2 * c1 * (c1 + c2) * sig,   # sigma treated as plug-in constant
      n           = nrow(df_g),       individuals = n_distinct(df_g$a0010),
      stringsAsFactors = FALSE
    )
  }))
}


#### Pipeline: lookup -> true-iv6 sample -> sigma_pi^2 -> estimates -> plot ####

run_iv6_variant <- function(lookup, tag, t_min = -Inf) {
  cat("\n=====", tag, "=====\n")

  df_fd6 <- lookup %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    mutate(
      d_E_t      = E_t    - E_tm3,
      d_E_tm3    = E_tm3  - E_tm6,
      d_infl_tm1 = infl_tm1 - infl_tm4,
      swing      = abs(d_E_t)
    ) %>%
    group_by(a0010) %>%
    filter(!any(swing > swt, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6),   # no E_tm9
           a0030 >= t_min)

  df_ah6 <- df_fd6 %>%
    left_join(ind_demog6, by = "a0010") %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    slice_head(n = 18) %>%
    ungroup()

  cat("sample:", nrow(df_ah6), "obs,", n_distinct(df_ah6$a0010), "individuals\n")
  cat("obs by calendar year:\n")
  print(table(format(ym(sce_origin) + months(df_ah6$a0030 - 1L), "%Y")))
  cat("AH obs per individual:\n")
  print(table(df_ah6 %>% count(a0010) %>% pull(n)))

  # sigma_pi^2: raw observations entering the iv6 regression are waves t, t-3, t-6 of every AH obs
  ah_raw_obs6 <- bind_rows(lapply(c(0L, 3L, 6L), function(k)
    df_ah6 %>% transmute(a0010, a0030 = a0030 - k))) %>%
    distinct()

  pf_ah6 <- df_comb %>%
    select(a0010, a0030, x = exp_infl_1y_pf) %>%
    inner_join(ah_raw_obs6, by = c("a0010", "a0030")) %>%
    filter(!is.na(x), x >= lob, x <= upb)

  bins_ah6 <- core_us %>%
    select(a0010, a0030, all_of(bin_spec_us$b10$cols)) %>%
    inner_join(ah_raw_obs6, by = c("a0010", "a0030"))

  cells_qoq6 <- bin_cell_moments(pf_ah6, "qoq", n_min_bin, spec = bin_spec_us)

  sigma_ind6 <- bin_variance_mixture(bins_ah6, cells_qoq6, bin_spec_us) %>%
    rename(sigma_pi_sq_qoq = v) %>%
    filter(!is.na(sigma_pi_sq_qoq)) %>%
    group_by(a0010) %>%
    summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), .groups = "drop")

  res <- bind_rows(lapply(splits, function(s) {
    sv <- paste0(s, "_var")
    est_iv6_true(s, unname(all_var_labels6[[sv]]), df_ah6 %>% filter(!is.na(!!sym(sv))),
                 sigma_ind6)
  }))

  print(res %>%
          select(split, label, gamma_iv6, se_iv6, rho_iv6, se_rho_iv6, sigma_pi_sq, lambda_iv6,
                 f_stat_iv6, n, individuals),
        digits = 3)
  write.csv(res, file.path(out_path, paste0("results_", tag, ".csv")), row.names = FALSE)

  # plot_gamma_differences() silently skips a comparison if any rho / sigma / lambda is NA or <= 0
  skipped <- Filter(function(cp) {
    v <- unlist(lapply(c(cp$a, cp$b), function(l) {
      r <- res[res$split == cp$split & res$label == l, ]
      c(r$rho_iv6, r$sigma_pi_sq, r$lambda_iv6)
    }))
    any(is.na(v)) || any(v <= 0)
  }, us_comparisons_t)
  if (length(skipped))
    cat("Skipped by the plot (rho or lambda not positive):",
        paste(sapply(skipped, function(cp) paste(cp$a, "-", cp$b)), collapse = "; "), "\n")

  plot_gamma_differences(
    res, out_path,
    filename    = paste0("gamma_differences_", tag, ".png"),
    instrument  = "iv6",
    comparisons = us_comparisons_t
  )
  cat("Plot and results written to", out_path, "\n")
  invisible(res)
}


#### Variants ####
# (set skip_variants <- TRUE after sourcing the master to run only the diagnostic below)

if (!isTRUE(skip_variants)) {
  res_base <- run_iv6_variant(ah_lookup6, "iv6_true")

  # EA period: AH obs from Jan 2021 on
  t_min_2021 <- interval(ym(sce_origin), ym("2021-01")) %/% months(1) + 1
  res_2021 <- run_iv6_variant(ah_lookup6, "iv6_true_2021plus", t_min = t_min_2021)
}


#### Diagnostic: regional vs national CPI ####
# Runs only with us_cpi <- "regional" (set after sourcing US_master.R; the productive default is
# "national" since 2026-10-24, so the variants above then use the national CPI as well).
# Does the cross-regional variation in d_infl_tm1 matter for the precision of c2 (and c1, gamma)?
# Same samples, same estimation (per group, E_tm9 = iv9 as in US_analysis.R and E_tm6 = true iv6),
# only the regressor d_infl_tm1 changes: regional CPI-U (X-13 adjusted, as in US_analysis.R) vs.
# national CPI-U (FRED CPIAUCSL, seasonally adjusted by BLS; cpi_data_US.csv). Both samples are cut
# to the common (i, t) observations. Output: output/US_test/results_cpi_diag_<instrument>.csv

if (identical(us_cpi, "regional")) {   # block below not indented; closed after the loop

z_nat   <- read.csv(file.path(input_data_path, "cpi_data_US.csv"))
cpi_nat <- data.frame(date = ymd(z_nat[[1]]), cpi_sa = suppressWarnings(as.numeric(z_nat[[2]]))) %>%
  filter(date >= ymd("1996-01-01")) %>%
  arrange(date) %>%
  mutate(
    a0030    = interval(ym(sce_origin), date) %/% months(1) + 1,
    infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
    infl_tm1 = dplyr::lag(infl_t, 1L)
  ) %>%
  filter(a0030 >= 1) %>%
  select(a0030, infl_tm1)

ah_lookup6_nat <- ah_lookup6 %>% select(-infl_tm1) %>% left_join(cpi_nat, by = "a0030")

build_ah_sample <- function(lookup, inst) {   # inst: "E_tm6" or "E_tm9"
  lookup %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 9L, E_tm9 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    mutate(
      d_E_t      = E_t    - E_tm3,
      d_E_tm3    = E_tm3  - E_tm6,
      d_infl_tm1 = infl_tm1 - infl_tm4,
      swing      = abs(d_E_t)
    ) %>%
    group_by(a0010) %>%
    filter(!any(swing > swt, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(.data[[inst]])) %>%
    left_join(ind_demog6, by = "a0010") %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    slice_head(n = 18) %>%
    ungroup()
}

est_cell <- function(df_g, inst) {
  m  <- feols(as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", inst)),
              data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE)
  nm <- c("fit_d_E_tm3", "d_infl_tm1")
  c1 <- as.numeric(coef(m)[nm[1L]])
  c2 <- as.numeric(coef(m)[nm[2L]])
  V  <- vcov(m)[nm, nm]
  g  <- c(-c2, c1) / (c1 + c2)^2
  data.frame(c1 = c1, se_c1 = sqrt(V[1L, 1L]), c2 = c2, se_c2 = sqrt(V[2L, 2L]),
             gamma = c2 / (c1 + c2), se_gamma = sqrt(as.numeric(t(g) %*% V %*% g)),
             rho = c1 + c2, se_rho = sqrt(sum(V)), n = nrow(df_g))
}

diag_cells <- function(df, inst) {
  bind_rows(
    est_cell(df, inst) %>% mutate(split = "population", label = "combined"),
    bind_rows(lapply(splits, function(s) {
      sv <- paste0(s, "_var")
      bind_rows(lapply(seq_along(all_var_labels6[[sv]]), function(i)
        est_cell(df %>% filter(!!sym(sv) == i), inst) %>%
          mutate(split = s, label = unname(all_var_labels6[[sv]])[i])))
    }))
  )
}

for (inst in c("E_tm9", "E_tm6")) {
  cat("\n=====", inst, ": regional vs national CPI =====\n")
  reg <- build_ah_sample(ah_lookup6,     inst)
  nat <- build_ah_sample(ah_lookup6_nat, inst)
  keys <- inner_join(reg %>% select(a0010, a0030), nat %>% select(a0010, a0030),
                     by = c("a0010", "a0030"))
  reg <- reg %>% semi_join(keys, by = c("a0010", "a0030"))
  nat <- nat %>% semi_join(keys, by = c("a0010", "a0030"))

  both <- inner_join(reg %>% select(a0010, a0030, d_reg = d_infl_tm1),
                     nat %>% select(a0010, a0030, d_nat = d_infl_tm1), by = c("a0010", "a0030"))
  cat("sample:", nrow(reg), "obs,", n_distinct(reg$a0010), "individuals\n")
  cat(sprintf("d_infl_tm1: sd regional %.3f | sd national %.3f | corr %.3f | R2 of regional on national %.3f\n",
              sd(both$d_reg), sd(both$d_nat), cor(both$d_reg, both$d_nat), cor(both$d_reg, both$d_nat)^2))

  r <- diag_cells(reg, inst)
  n <- diag_cells(nat, inst)
  out <- data.frame(
    split = r$split, label = r$label,
    c2_reg = r$c2, se_c2_reg = r$se_c2, c2_nat = n$c2, se_c2_nat = n$se_c2,
    ratio_se_c2 = n$se_c2 / r$se_c2,
    c1_reg = r$c1, se_c1_reg = r$se_c1, c1_nat = n$c1, se_c1_nat = n$se_c1,
    ratio_se_c1 = n$se_c1 / r$se_c1,
    gamma_reg = r$gamma, se_g_reg = r$se_gamma, gamma_nat = n$gamma, se_g_nat = n$se_gamma,
    ratio_se_g = n$se_gamma / r$se_gamma,
    rho_reg = r$rho, se_rho_reg = r$se_rho, rho_nat = n$rho, se_rho_nat = n$se_rho,
    n = r$n
  )
  print(out %>% select(split, label, n, c2_reg, se_c2_reg, c2_nat, se_c2_nat, ratio_se_c2,
                       c1_reg, se_c1_reg, c1_nat, se_c1_nat, ratio_se_c1,
                       gamma_reg, se_g_reg, gamma_nat, se_g_nat, ratio_se_g), digits = 3)
  cat(sprintf("median SE ratio national/regional over %d cells: c2 %.2f | c1 %.2f | gamma %.2f | rho %.2f\n",
              nrow(out), median(out$ratio_se_c2), median(out$ratio_se_c1), median(out$ratio_se_g),
              median(out$se_rho_nat / out$se_rho_reg)))
  write.csv(out, file.path(out_path, paste0("results_cpi_diag_", inst, ".csv")), row.names = FALSE)
}

} else {
  cat("\nCPI diagnostic skipped: the productive default is the national CPI. Set us_cpi <- \"regional\"",
      "after sourcing US_master.R to compare regional vs. national.\n")
}


#### Binary splits: two groups per split, true iv6 and iv9 ####
# gender: male / female | age: < 50 / 50+ (age groups 1-2 vs. 3-4) | income: below / above the
# median | education: no college / college. Income: the SCE brackets are cut at the median of the
# trailing 12-month window of entrants (as for the quintiles in US_analysis.R) and respondents in
# the bracket straddling the median are randomly assigned (seeded, `inc_seed`) to the two halves
# in the proportions that give each half 50%. Same device in EA_test.R for the middle quintile.
# iv6 = true iv6 sample (E_{t-6} needed); iv9 = E_{t-9} needed (the sample of US_analysis.R).
# Output: output/US_test/gamma_differences_binary_<iv6|iv9>.png, results_binary_<iv6|iv9>.csv

assign_income_halves <- function(ent, seed) {
  set.seed(seed)
  bind_rows(lapply(sort(unique(ent$entry_wave)), function(m) {
    win <- ent$inc_q[ent$entry_wave >= max(1, m - 11) & ent$entry_wave <= m]
    p   <- tabulate(win, nbins = 11) / length(win)
    hi  <- cumsum(p); lo <- hi - p
    pr  <- sapply(1:2, function(j) pmax(0, pmin(hi, j / 2) - pmax(lo, (j - 1) / 2))) / pmax(p, 1e-12)
    who <- ent[ent$entry_wave == m, ]
    data.frame(a0010     = who$a0010,
               quint_var = vapply(who$inc_q, function(k) sample.int(2, 1, prob = pr[k, ]), 1L),
               rnd       = rowSums(pr[who$inc_q, , drop = FALSE] > 1e-9) > 1)
  }))
}

inc_half <- core_us %>%
  group_by(a0010) %>%
  summarise(entry_wave = min(a0030), inc_q = first(inc_raw[!is.na(inc_raw)]), .groups = "drop") %>%
  filter(!is.na(inc_q)) %>%
  assign_income_halves(inc_seed)
cat(sprintf("Income halves: %d respondents; share in low half %.3f; randomly assigned %.1f%%\n",
            nrow(inc_half), mean(inc_half$quint_var == 1L), 100 * mean(inc_half$rnd)))

ind_demog2 <- ind_demog6 %>%
  select(-quint_var) %>%
  left_join(inc_half %>% select(a0010, quint_var), by = "a0010") %>%
  mutate(
    gender_var = as.integer(as.character(gender_var)),
    age_var    = as.integer(as.integer(as.character(age_var)) >= 3L) + 1L,
    educ_var   = as.integer(educ_var == 3L) + 1L
  )

bin_labels <- list(
  gender_var = c("male", "female"),
  age_var    = c("<50", "50+"),
  quint_var  = c("low income", "high income"),
  educ_var   = c("no college", "college")
)

comparisons_bin <- list(
  list(a = "male",       b = "female",      split = "gender"),
  list(a = "<50",        b = "50+",         split = "age"),
  list(a = "low income", b = "high income", split = "quint"),
  list(a = "no college", b = "college",     split = "educ")
)

build_sample_bin <- function(lookup, inst, demog) {   # inst: "E_tm6" or "E_tm9"
  lookup %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    left_join(
      lookup %>% transmute(a0010, a0030_join = a0030 + 9L, E_tm9 = E_t),
      by = c("a0010", "a0030" = "a0030_join")
    ) %>%
    mutate(
      d_E_t      = E_t    - E_tm3,
      d_E_tm3    = E_tm3  - E_tm6,
      d_infl_tm1 = infl_tm1 - infl_tm4,
      swing      = abs(d_E_t)
    ) %>%
    group_by(a0010) %>%
    filter(!any(swing > swt, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(.data[[inst]])) %>%
    left_join(demog, by = "a0010") %>%
    group_by(a0010) %>%
    arrange(a0030) %>%
    slice_head(n = 18) %>%
    ungroup()
}

# individual median predictive variance over the raw waves entering the regression (lags in `lags`)
sigma_ind_bin <- function(df_ah_b, lags) {
  raw <- bind_rows(lapply(lags, function(k)
    df_ah_b %>% transmute(a0010, a0030 = a0030 - k))) %>%
    distinct()
  pf <- df_comb %>%
    select(a0010, a0030, x = exp_infl_1y_pf) %>%
    inner_join(raw, by = c("a0010", "a0030")) %>%
    filter(!is.na(x), x >= lob, x <= upb)
  bins <- core_us %>%
    select(a0010, a0030, all_of(bin_spec_us$b10$cols)) %>%
    inner_join(raw, by = c("a0010", "a0030"))
  bin_variance_mixture(bins, bin_cell_moments(pf, "qoq", n_min_bin, spec = bin_spec_us), bin_spec_us) %>%
    rename(sigma_pi_sq_qoq = v) %>%
    filter(!is.na(sigma_pi_sq_qoq)) %>%
    group_by(a0010) %>%
    summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), .groups = "drop")
}

est_binary <- function(split, split_labels, data, sigma_ind, inst) {
  split_var <- paste0(split, "_var")
  bind_rows(lapply(seq_along(split_labels), function(i) {
    df_g <- data %>% filter(!!sym(split_var) == i)
    m    <- feols(as.formula(paste0("d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + ", inst)),
                  data = df_g, cluster = ~a0010, warn = FALSE, notes = FALSE)
    nm   <- c("fit_d_E_tm3", "d_infl_tm1")
    c1   <- as.numeric(coef(m)[nm[1L]])
    c2   <- as.numeric(coef(m)[nm[2L]])
    V    <- vcov(m)[nm, nm]
    g    <- c(-c2, c1) / (c1 + c2)^2
    sig  <- mean(sigma_ind$sigma_pi_sq_i[sigma_ind$a0010 %in% df_g$a0010])
    gl   <- c(2 * (2 * c1 + c2) * sig, 2 * c1 * sig)
    data.frame(
      label = split_labels[i], split = split,
      gamma = c2 / (c1 + c2), se_gamma = sqrt(as.numeric(t(g) %*% V %*% g)),
      rho = c1 + c2, se_rho = sqrt(sum(V)), c1 = c1, c2 = c2,
      f_stat = tryCatch({
        val <- fitstat(m, "ivf")[[1L]][["stat"]]
        if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
      }, error = function(e) NA_real_),
      sigma_pi_sq = sig,
      lambda = 2 * c1 * (c1 + c2) * sig, se_lambda = sqrt(as.numeric(t(gl) %*% V %*% gl)),
      n = nrow(df_g), individuals = n_distinct(df_g$a0010),
      stringsAsFactors = FALSE
    )
  }))
}

run_binary <- function(inst) {
  tag <- c(E_tm6 = "iv6", E_tm9 = "iv9")[[inst]]
  cat("\n===== binary splits,", tag, "=====\n")
  df  <- build_sample_bin(ah_lookup6, inst, ind_demog2)
  cat("sample:", nrow(df), "obs,", n_distinct(df$a0010), "individuals\n")
  sig <- sigma_ind_bin(df, if (inst == "E_tm6") c(0L, 3L, 6L) else c(0L, 3L, 6L, 9L))

  res <- bind_rows(lapply(splits, function(s) {
    sv <- paste0(s, "_var")
    est_binary(s, bin_labels[[sv]], df %>% filter(!is.na(!!sym(sv))), sig, inst)
  }))
  res[[paste0("rho_", tag)]]    <- res$rho      # column names expected by plot_gamma_differences()
  res[[paste0("lambda_", tag)]] <- res$lambda

  print(res %>% select(split, label, gamma, se_gamma, rho, se_rho, sigma_pi_sq, lambda, se_lambda,
                       f_stat, n, individuals), digits = 3)

  # equality of the two groups of each split (independent samples, individual-clustered SEs)
  pz <- function(d, se1, se2) 2 * pnorm(-abs(d / sqrt(se1^2 + se2^2)))
  tests <- res %>%
    group_by(split) %>%
    summarise(
      d_gamma  = gamma[1] - gamma[2],   p_gamma  = pz(d_gamma, se_gamma[1], se_gamma[2]),
      d_rho    = rho[1] - rho[2],       p_rho    = pz(d_rho, se_rho[1], se_rho[2]),
      d_lambda = lambda[1] - lambda[2], p_lambda = pz(d_lambda, se_lambda[1], se_lambda[2]),
      d_sigma  = sigma_pi_sq[1] - sigma_pi_sq[2], .groups = "drop")
  # sigma_pi^2: F-test on the individual medians (as in the productive tables)
  p_sigma <- sapply(splits, function(s) {
    sv <- paste0(s, "_var")
    d  <- df %>% distinct(a0010, g = .data[[sv]]) %>% filter(!is.na(g)) %>%
      inner_join(sig, by = "a0010")
    anova(lm(sigma_pi_sq_i ~ factor(g), data = d))[1, "Pr(>F)"]
  })
  tests$p_sigma <- unname(p_sigma[tests$split])
  cat("group 1 - group 2 differences and p-values of equality:\n")
  print(as.data.frame(tests), digits = 3)
  write.csv(tests, file.path(out_path, paste0("tests_binary_", tag, ".csv")), row.names = FALSE)
  write.csv(res, file.path(out_path, paste0("results_binary_", tag, ".csv")), row.names = FALSE)

  skipped <- Filter(function(cp) {
    v <- unlist(lapply(c(cp$a, cp$b), function(l) {
      r <- res[res$split == cp$split & res$label == l, ]
      c(r$rho, r$sigma_pi_sq, r$lambda)
    }))
    any(is.na(v)) || any(v <= 0)
  }, comparisons_bin)
  if (length(skipped))
    cat("Skipped by the plot (rho or lambda not positive):",
        paste(sapply(skipped, function(cp) paste(cp$a, "-", cp$b)), collapse = "; "), "\n")

  plot_gamma_differences(
    res, out_path,
    filename    = paste0("gamma_differences_binary_", tag, ".png"),
    instrument  = tag,
    comparisons = comparisons_bin,
    height      = 3.2
  )
  cat("Plot and results written to", out_path, "\n")
  invisible(res)
}

for (inst in c("E_tm6", "E_tm9")) run_binary(inst)
