#### EA_test: gamma differences with a "true" iv6 sample ####
# Test script, not part of the productive pipeline (EA_analysis.R is untouched).
# Run:  source("code/00_master.R"); source("code/EA_test.R")
#
# The iv6 results of EA_analysis.R are estimated on the iv9-filtered sample (df_ah requires E_{t-9}).
# Here the sample only requires what iv6 needs (E_t, E_{t-3}, E_{t-6}, d_infl_{t-1}), everything else
# as in EA_analysis.R: winsorization, swing filter, exact-wave joins, cap of 18 AH obs, no weights,
# sigma_pi^2 from the raw observations (waves t, t-3, t-6) of the retained AH obs.
# The sample/sigma/estimation code below is a copy of the EA_analysis.R logic (sections "AH first-
# difference dataset" to "Main analysis loop") -- keep in sync if that changes.
#
# Variants (each: plot + results CSV in output/EA_test/):
#   iv6_true          all respondents, all waves
#   iv6_true_usdesign only the first 12 months after a respondent's entry into the panel, i.e. the
#                     design of the SCE rotating panel (AH obs from months 7-12 after entry)

if (!exists("lob")) stop("Source code/00_master.R first.")

out_path <- file.path(my_dir, "output", "EA_test")
dir.create(out_path, recursive = TRUE, showWarnings = FALSE)


#### Data (everything in EA_analysis.R above the AH sample, evaluated unchanged) ####
if (!exists("df_comb")) {
  src  <- readLines(file.path(my_dir, "code", "EA_analysis.R"))
  stop_at <- grep("^#### AH first-difference dataset ####", src)[1]
  if (is.na(stop_at)) stop("Marker '#### AH first-difference dataset ####' not found in EA_analysis.R")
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

splits <- c("gender", "age", "quint", "educ")

all_var_labels6 <- list(
  gender_var = setNames(
    c("male", "female"),
    as.character(sort(unique(na.omit(as.character(ind_demog6$gender_var)))))
  ),
  age_var = setNames(
    c("18-34", "35-49", "50-70", "71+"),
    as.character(sort(unique(na.omit(as.character(ind_demog6$age_var)))))
  ),
  quint_var = setNames(
    c("Q1", "Q2", "Q3", "Q4", "Q5"),
    as.character(sort(unique(na.omit(ind_demog6$quint_var))))
  ),
  educ_var = setNames(
    c("lower sec.", "higher sec.", "higher"),
    as.character(sort(unique(na.omit(ind_demog6$educ_var))))
  )
)

comparisons <- list(
  list(a = "male",       b = "female",      split = "gender"),
  list(a = "18-34",      b = "35-49",       split = "age"),
  list(a = "50-70",      b = "35-49",       split = "age"),
  list(a = "71+",        b = "35-49",       split = "age"),
  list(a = "Q1",         b = "Q3",          split = "quint"),
  list(a = "Q2",         b = "Q3",          split = "quint"),
  list(a = "Q4",         b = "Q3",          split = "quint"),
  list(a = "Q5",         b = "Q3",          split = "quint"),
  list(a = "lower sec.", b = "higher sec.", split = "educ"),
  list(a = "higher",     b = "higher sec.", split = "educ")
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
  print(table(format(ym("2020-01") + months(df_ah6$a0030 - 1L), "%Y")))

  # sigma_pi^2: raw observations entering the iv6 regression are waves t, t-3, t-6 of every AH obs
  ah_raw_obs6 <- bind_rows(lapply(c(0L, 3L, 6L), function(k)
    df_ah6 %>% transmute(a0010, a0030 = a0030 - k))) %>%
    distinct()

  pf_ah6 <- df_comb %>%
    select(a0010, a0030, x = exp_infl_1y_pf) %>%
    inner_join(ah_raw_obs6, by = c("a0010", "a0030")) %>%
    filter(!is.na(x), x >= lob, x <= upb)

  bins_ah6 <- core %>%
    select(a0010, a0030, all_of(c(bin_spec$b8$cols, bin_spec$b10$cols))) %>%
    inner_join(ah_raw_obs6, by = c("a0010", "a0030"))

  cells_qoq6 <- bin_cell_moments(pf_ah6, "qoq", n_min_bin)

  sigma_ind6 <- bin_variance_mixture(bins_ah6, cells_qoq6) %>%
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
  }, comparisons)
  if (length(skipped))
    cat("Skipped by the plot (rho or lambda not positive):",
        paste(sapply(skipped, function(cp) paste(cp$a, "-", cp$b)), collapse = "; "), "\n")

  plot_gamma_differences(
    res, out_path,
    filename    = paste0("gamma_differences_", tag, ".png"),
    instrument  = "iv6",
    comparisons = comparisons
  )
  cat("Plot and results written to", out_path, "\n")
  invisible(res)
}


#### Variants ####

# (set skip_variants <- TRUE after sourcing the master to skip the variants)
if (!isTRUE(skip_variants)) {
  res_base <- run_iv6_variant(ah_lookup6, "iv6_true")

  # SCE design: only the first 12 months after a respondent's entry into the panel
  entry_wave <- df_comb %>% group_by(a0010) %>% summarise(entry = min(a0030), .groups = "drop")
  ah_lookup6_us <- ah_lookup6 %>%
    left_join(entry_wave, by = "a0010") %>%
    filter(a0030 - entry <= 11L) %>%
    select(-entry)

  res_usdesign <- run_iv6_variant(ah_lookup6_us, "iv6_true_usdesign")
}


#### Binary splits: two groups per split, true iv6 and iv9 ####
# gender: male / female | age: < 50 / 50+ (age groups 1-2 vs. 3-4) | income: below / above the
# median | education: no college / college (EA "higher" = tertiary). The CES gives income
# quintiles, so the middle quintile cannot be assigned to a half directly: its respondents are
# randomly assigned (one seeded draw per respondent) in the proportion that gives each half 50% of
# all respondents with a quintile, the same device as for the SCE income brackets in US_test.R.
# iv6 = true iv6 sample (E_{t-6} needed); iv9 = E_{t-9} needed (the sample of EA_analysis.R).
# Output: output/EA_test/gamma_differences_binary_<iv6|iv9>.png, results_binary_<iv6|iv9>.csv

inc_seed_bin <- 42
n_q      <- table(factor(ind_demog6$quint_var, levels = 1:5))
p_low    <- (0.5 * sum(n_q) - sum(n_q[1:2])) / n_q[[3]]
q_all    <- ind_demog6$quint_var
set.seed(inc_seed_bin)
inc_half <- ifelse(is.na(q_all), NA_integer_,
                   ifelse(q_all <= 2, 1L,
                          ifelse(q_all >= 4, 2L, ifelse(runif(length(q_all)) < p_low, 1L, 2L))))
cat(sprintf("Income halves: %.1f%% of respondents in the low half (middle quintile: %.1f%% assigned to low)\n",
            100 * mean(inc_half == 1L, na.rm = TRUE), 100 * p_low))

ind_demog2 <- ind_demog6 %>%
  mutate(
    gender_var = as.integer(as.character(gender_var)),
    age_var    = as.integer(as.integer(as.character(age_var)) >= 3L) + 1L,
    quint_var  = inc_half,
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
  bins <- core %>%
    select(a0010, a0030, all_of(c(bin_spec$b8$cols, bin_spec$b10$cols))) %>%
    inner_join(raw, by = c("a0010", "a0030"))
  bin_variance_mixture(bins, bin_cell_moments(pf, "qoq", n_min_bin)) %>%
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
