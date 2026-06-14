#### Helper ####

bring_to_qoq <- function(x) {
  ((1 + x / 100)^(1 / 4) - 1) * 100
}


#### Load Data ####

if (!("core" %in% ls())) {
  years      <- 2020:2026
  core_list  <- list()
  for (y in years) {
    fp <- file.path(input_data_path, paste0("ecb.CES_data_", y, "_monthly.en.csv"))
    core_list[[as.character(y)]] <- read.csv(fp)
  }
  core <- do.call(rbind, core_list)
  rm(core_list, years, y, fp)
}

# Background module (gender, education, financial literacy)
rec_backg <- read.csv(file.path(input_data_path, "ecb.CES_data_background.en.csv")) %>%
  mutate(
    quiz_score = rowSums(
      cbind(b5020 == 1, b5030 == 3, b5040 == 2, b5050 == 2), na.rm = TRUE
    ),
    gender_var = factor(a1020_prec),
    educ_var   = b2100_prec
  ) %>%
  select(a0010, quiz_score, gender_var, educ_var)

# Monthly CPI (Eurostat HICP, seasonally adjusted)
cpi_data <- read.csv(file.path(input_data_path, "prc_hicp_minr_page_linear_2_0.csv")) %>%
  rename(a0020 = "geo", cpi = "OBS_VALUE") %>%
  group_by(a0020) %>%
  mutate(date = ym(TIME_PERIOD)) %>%
  arrange(date) %>%
  group_modify(~{
    df      <- .x
    ts_obj  <- ts(df$cpi, frequency = 12,
                  start = c(year(min(df$date)), month(min(df$date))))
    df$cpi_sa <- as.numeric(final(seas(ts_obj)))
    df
  }) %>%
  mutate(
    a0030    = interval(ym("2020-01"), date) %/% months(1) + 1,
    infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
    infl_tm1 = dplyr::lag(infl_t, 1L)
  ) %>%
  ungroup() %>%
  filter(a0030 >= 1) %>%
  select(a0020, a0030, infl_t, infl_tm1) %>%
  arrange(a0020, a0030)


#### Build main panel ####

df_udf <- core %>%
  arrange(a0020) %>%
  mutate(
    age_var    = factor(a1010_age_prec),
    country_var = as.numeric(factor(a0020))
  ) %>%
  rename(
    quint_var      = b7040_quintile,
    exp_infl_1y_pf = c1120,
    exp_infl_3y_pf = c1220
  ) %>%
  select(a0010, a0020, a0030, wgt, age_var, quint_var, country_var,
         exp_infl_1y_pf, exp_infl_3y_pf) %>%
  # Modal group assignment for time-varying characteristics
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(
    tenure    = row_number(),
    quint_var = as.numeric(names(which.max(table(quint_var)))),
    age_var   = factor(names(which.max(table(age_var))), levels = levels(age_var))
  ) %>%
  ungroup()

df_comb <- df_udf %>%
  left_join(rec_backg, by = "a0010") %>%
  left_join(cpi_data,  by = c("a0020", "a0030")) %>%
  # Collapse categories
  mutate(
    age_var  = factor(
      ifelse(as.integer(age_var) == 4L, 3L, as.integer(age_var)),  # 71+ → 50+
      levels = 1:3
    ),
    educ_var = ifelse(educ_var == 2L, 1L,
                 ifelse(educ_var == 3L, 2L, educ_var))  # 3 groups → 2
  )

rm(df_udf, rec_backg)


#### AH first-difference dataset ####

# Outlier filter losses
{
  winsor_dropped <- df_comb %>%
    filter(!is.na(exp_infl_1y_pf),
           exp_infl_1y_pf < lob | exp_infl_1y_pf > upb)
  cat("Outlier filter: dropped", nrow(winsor_dropped), "obs from",
      n_distinct(winsor_dropped$a0010), "individuals\n")
  rm(winsor_dropped)
}

ah_lookup <- df_comb %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < lob | exp_infl_1y_pf > upb,
      NA_real_, exp_infl_1y_pf
    ),
    E_t = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(E_t), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
  select(a0010, a0030, E_t, infl_tm1, tenure)

# FD equation: Δ₃E_{i,t} = c₁·Δ₃E_{i,t-3} + c₂·Δ₃π_{t-1} + Δ₃u_{i,t}
# Exact-wave joins (no dplyr::lag) so gap individuals are not discarded
df_fd <- ah_lookup %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 3L, E_tm3 = E_t, infl_tm4 = infl_tm1),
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
{
  swing_dropped <- df_fd %>%
    group_by(a0010) %>%
    filter(any(swing > swt, na.rm = TRUE)) %>%
    ungroup()
  cat("Swing filter: dropped", n_distinct(swing_dropped$a0010), "individuals (",
      nrow(swing_dropped), "obs)\n")
  rm(swing_dropped)
}

df_fd <- df_fd %>%
  group_by(a0010) %>%
  filter(!any(swing > swt, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

cat("AH full sample:", nrow(df_fd), "obs,", n_distinct(df_fd$a0010), "individuals\n")


#### AH estimation sample ####

n_ah_per_ind <- df_fd %>% count(a0010, name = "n_ah")

ah_ids <- n_ah_per_ind %>%
  filter(n_ah >= 3L) %>%
  pull(a0010)

# Demographic variables (one row per individual, from first observation)
ind_demog <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, a0020, gender_var, age_var, quint_var, educ_var)

df_ah <- df_fd %>%
  filter(a0010 %in% ah_ids) %>%
  left_join(ind_demog, by = "a0010") %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  slice_head(n = 18) %>%   # cap at first 18 AH obs (~first 24 raw waves)
  ungroup()

cat("AH estimation sample:", nrow(df_ah), "obs,", n_distinct(df_ah$a0010), "individuals\n")


#### Sigma_pi^2 from probabilistic bin questions ####
# C1150_1-8 (waves 1-30):  8 bins, midpoints in annual yoy %
# C1152_1-10 (waves 31+): 10 bins, midpoints in annual yoy %
# Variance converted to qoq scale by dividing by 4 (AR(1) approximation).
# Individual sigma_pi_sq: averaged over the individual's AH sample waves.

c1150_cols <- paste0("c1150_", 1:8)
c1152_cols <- paste0("c1152_", 1:10)

midpoints_c1150 <- c(-10, -6, -3, -1, 1, 3, 6, 10)   # tails assigned ±10%
midpoints_c1152 <- c(-14, -10, -6, -3, -1, 1, 3, 6, 10, 14)  # tails assigned ±14%

bin_var_from_probs <- function(probs, midpoints) {
  if (all(is.na(probs))) return(NA_real_)
  total <- sum(probs, na.rm = TRUE)
  if (total < 50) return(NA_real_)   # < 50 points assigned → unreliable
  p  <- ifelse(is.na(probs), 0, probs / total)
  mu <- sum(p * midpoints)
  sum(p * (midpoints - mu)^2)
}

ah_wave_ids <- df_ah %>% distinct(a0010, a0030)

# Pull bin columns from core for the AH waves only
available_c1150 <- intersect(c1150_cols, names(core))
available_c1152 <- intersect(c1152_cols, names(core))

bin_core <- core %>%
  select(a0010, a0030, any_of(c(available_c1150, available_c1152))) %>%
  inner_join(ah_wave_ids, by = c("a0010", "a0030"))

# Compute annual variance per obs, split by instrument version
if (length(available_c1150) == 8) {
  bins_c1150 <- bin_core %>%
    filter(a0030 <= 30) %>%
    mutate(bin_var_annual = apply(
      select(., all_of(available_c1150)), 1,
      bin_var_from_probs, midpoints = midpoints_c1150
    )) %>%
    select(a0010, a0030, bin_var_annual)
} else {
  bins_c1150 <- bin_core %>% filter(a0030 <= 30) %>%
    select(a0010, a0030) %>% mutate(bin_var_annual = NA_real_)
  warning("c1150 columns not found in core data; sigma_pi_sq will be NA for waves 1-30.")
}

if (length(available_c1152) == 10) {
  bins_c1152 <- bin_core %>%
    filter(a0030 >= 31) %>%
    mutate(bin_var_annual = apply(
      select(., all_of(available_c1152)), 1,
      bin_var_from_probs, midpoints = midpoints_c1152
    )) %>%
    select(a0010, a0030, bin_var_annual)
} else {
  bins_c1152 <- bin_core %>% filter(a0030 >= 31) %>%
    select(a0010, a0030) %>% mutate(bin_var_annual = NA_real_)
  warning("c1152 columns not found in core data; sigma_pi_sq will be NA for waves 31+.")
}

bin_obs <- bind_rows(bins_c1150, bins_c1152) %>%
  mutate(sigma_pi_sq_qoq = bin_var_annual / 4)

# Average per individual over their AH sample waves
sigma_pi_sq_ind <- bin_obs %>%
  group_by(a0010) %>%
  summarise(
    sigma_pi_sq_i = mean(sigma_pi_sq_qoq, na.rm = TRUE),
    n_bin_obs     = sum(!is.na(sigma_pi_sq_qoq)),
    .groups       = "drop"
  ) %>%
  mutate(sigma_pi_sq_i = ifelse(n_bin_obs == 0, NA_real_, sigma_pi_sq_i))

rm(bin_core, bins_c1150, bins_c1152, bin_obs, ah_wave_ids)

cat("Bin variance: sigma_pi_sq_i available for",
    sum(!is.na(sigma_pi_sq_ind$sigma_pi_sq_i)), "of",
    nrow(sigma_pi_sq_ind), "AH individuals\n")


#### Diagnostic plots ####

plot_panel_depth(core, df_fd, base_output_path)


#### Group labels and split definitions ####

splits <- c("gender", "age", "quint", "educ")

cov_labels_map <- c(
  age_var    = "Age",
  gender_var = "Gender",
  quint_var  = "Income",
  educ_var   = "Education"
)

all_var_labels <- list(
  gender_var = setNames(
    c("male", "female"),
    as.character(sort(unique(na.omit(as.character(df_ah$gender_var)))))
  ),
  age_var = setNames(
    c("18-34", "35-49", "50+"),
    as.character(sort(unique(na.omit(as.character(df_ah$age_var)))))
  ),
  quint_var = setNames(
    c("Q1", "Q2", "Q3", "Q4", "Q5"),
    as.character(sort(unique(na.omit(df_ah$quint_var))))
  ),
  educ_var = setNames(
    c("secondary", "higher"),
    as.character(sort(unique(na.omit(df_ah$educ_var))))
  )
)

df <- df_ah   # working copy for the analysis loop


#### Results dataframe ####

results <- data.frame(
  label         = character(), split    = character(), is_first = logical(),
  gamma_iv6     = numeric(),   se_iv6   = numeric(),
  rho_iv6       = numeric(),   se_rho_iv6 = numeric(),
  p_gamma_iv6   = numeric(),   p_rho_iv6  = numeric(),
  gamma_iv9     = numeric(),   se_iv9   = numeric(),
  rho_iv9       = numeric(),   se_rho_iv9 = numeric(),
  p_gamma_iv9   = numeric(),   p_rho_iv9  = numeric(),
  sigma_pi_sq   = numeric(),   se_sigma_pi_sq = numeric(), p_sigma_pi_sq = numeric(),
  lambda_iv6    = numeric(),   se_lambda_iv6  = numeric(), p_lambda_iv6  = numeric(),
  lambda_iv9    = numeric(),   se_lambda_iv9  = numeric(), p_lambda_iv9  = numeric(),
  n             = numeric(),   individuals    = numeric(),
  stringsAsFactors = FALSE
)


#### Population-level estimate (no split, no CP weights) ####
{
  df_pop <- df %>% filter(!is.na(E_tm9), !is.na(E_tm6))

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
      c1 = c1, c2 = c2, V = V
    )
  }

  pop_iv6 <- run_pop_spec("E_tm6")
  pop_iv9 <- run_pop_spec("E_tm9")

  # Population sigma_pi_sq: unweighted mean across all AH individuals
  sigma_pop <- mean(sigma_pi_sq_ind$sigma_pi_sq_i, na.rm = TRUE)
  se_sigma_pop <- sd(sigma_pi_sq_ind$sigma_pi_sq_i, na.rm = TRUE) /
                  sqrt(sum(!is.na(sigma_pi_sq_ind$sigma_pi_sq_i)))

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
    gamma_iv9      = pop_iv9$gamma,      se_iv9         = pop_iv9$se,
    rho_iv9        = pop_iv9$rho,        se_rho_iv9     = pop_iv9$se_rho,
    p_gamma_iv9    = NA_real_,           p_rho_iv9      = NA_real_,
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

for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  N_grp        <- length(split_labels)
  cov_vars     <- setdiff(c("gender_var", "age_var", "quint_var", "educ_var"), split_var)

  #### CP reweighting (within-bin ceteris paribus weights) ####
  df_wb_ind <- df %>%
    arrange(a0010, a0030) %>%
    group_by(a0010) %>%
    slice(1L) %>%
    ungroup() %>%
    select(a0010, all_of(c(split_var, cov_vars)))

  df_wb_ind$bin <- apply(df_wb_ind[, cov_vars, drop = FALSE], 1, paste, collapse = "|")

  df_wb_ind <- df_wb_ind %>%
    group_by(bin, !!sym(split_var)) %>%
    mutate(n_grp = n()) %>%
    group_by(bin) %>%
    mutate(
      full_support = n_distinct(!!sym(split_var)) == N_grp,
      sum_n        = sum(n_grp)
    ) %>%
    ungroup() %>%
    mutate(wb_wgt = if_else(full_support, sum_n / (n_grp * N_grp), NA_real_)) %>%
    select(a0010, wb_wgt)

  df_for_split <- df %>% left_join(df_wb_ind, by = "a0010")
  rm(df_wb_ind)

  #### Diagnostic plots ####
  plot_obs_per_wave(df_for_split, split_var, all_var_labels[[split_var]],
                    unname(cov_labels_map[split_var]), split, base_output_path)
  plot_attrition_by_split(df_comb, split_var, all_var_labels[[split_var]],
                          unname(cov_labels_map[split_var]), split, base_output_path,
                          ah_ids = unique(df_ah$a0010))

  #### AH-IV estimates ####
  res <- conduct_rev_att(split, split_labels, data = df_for_split)

  #### Group-level sigma_pi_sq (CP-weighted mean within group) ####
  df_sigma <- df_for_split %>%
    filter(!is.na(wb_wgt)) %>%
    distinct(a0010, .keep_all = TRUE) %>%
    select(a0010, !!sym(split_var), wb_wgt) %>%
    left_join(sigma_pi_sq_ind %>% select(a0010, sigma_pi_sq_i), by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i))

  sigma_g    <- setNames(numeric(N_grp), split_labels)
  se_sigma_g <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    lbl    <- split_labels[i]
    df_g   <- df_sigma %>% filter(!!sym(split_var) == i)
    if (nrow(df_g) == 0) { sigma_g[i] <- NA_real_; se_sigma_g[i] <- NA_real_; next }
    w      <- df_g$wb_wgt
    x      <- df_g$sigma_pi_sq_i
    w_sum  <- sum(w)
    mu_g   <- sum(w * x) / w_sum
    sigma_g[i]    <- mu_g
    # HC-type SE for weighted mean
    se_sigma_g[i] <- sqrt(sum(w^2 * (x - mu_g)^2)) / w_sum
  }

  # Wald test for sigma_pi_sq equality across groups (F-test from weighted lm)
  df_sigma_test <- df_sigma %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                        labels = split_labels))
  if (n_distinct(df_sigma_test$grp) >= 2 && nrow(df_sigma_test) > N_grp) {
    m_sigma_test <- lm(sigma_pi_sq_i ~ grp, data = df_sigma_test, weights = wb_wgt)
    p_sigma      <- anova(m_sigma_test)[1, "Pr(>F)"]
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
      gamma_iv9      = res$gamma_iv9[[lbl]],     se_iv9         = res$se_iv9[[lbl]],
      rho_iv9        = res$rho_iv9[[lbl]],       se_rho_iv9     = res$se_rho_iv9[[lbl]],
      p_gamma_iv9    = if (i == 1) res$p_gamma_iv9  else NA_real_,
      p_rho_iv9      = if (i == 1) res$p_rho_iv9    else NA_real_,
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

  rm(df_for_split, res, df_sigma, df_sigma_test,
     sigma_g, se_sigma_g, lambda_iv6, lambda_iv9, se_lam_iv6, se_lam_iv9)
}


#### Write tables ####

make_revealed_attention_tex_table(
  results,
  instrument = "iv9",
  file       = file.path(base_output_path, "revealed_attention_iv9.tex")
)

make_revealed_attention_tex_table(
  results,
  instrument = "iv6",
  file       = file.path(base_output_path, "revealed_attention_iv6.tex")
)

cat("Tables written to output/\n")
