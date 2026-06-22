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






#### Sigma_pi^2 from probabilistic bin questions ####
# C1150_1-8 (waves 1-30, bin 1 = ≥8%); C1152_1-10 (waves 31+, bin 1 = ≥12%).

bin_var_from_probs <- function(probs, midpoints) {
  if (all(is.na(probs))) return(NA_real_)
  total <- sum(probs, na.rm = TRUE)
  if (total < 50) return(NA_real_)
  p  <- ifelse(is.na(probs), 0, probs / total)
  mu <- sum(p * midpoints)
  sum(p * (midpoints - mu)^2)
}

bin_mean_from_probs <- function(probs, midpoints) {
  if (all(is.na(probs))) return(NA_real_)
  total <- sum(probs, na.rm = TRUE)
  if (total < 50) return(NA_real_)
  p <- ifelse(is.na(probs), 0, probs / total)
  sum(p * midpoints)
}

mp_c1150_ann <- c(10, 6, 3, 1, -1, -3, -6, -10)
mp_c1152_ann <- c(14, 10, 6, 3, 1, -1, -3, -6, -10, -14)
mp_c1150_qoq <- bring_to_qoq(mp_c1150_ann)
mp_c1152_qoq <- bring_to_qoq(mp_c1152_ann)

sigma_pi_sq_wave <- bind_rows(
  core %>% filter(a0030 <= 30) %>%
    transmute(a0010, a0030,
              sigma_pi_sq_qoq = apply(select(., paste0("c1150_", 1:8)), 1,
                                      bin_var_from_probs, midpoints = mp_c1150_qoq),
              mu_pi_qoq       = apply(select(., paste0("c1150_", 1:8)), 1,
                                      bin_mean_from_probs, midpoints = mp_c1150_qoq),
              mu_pi_ann       = apply(select(., paste0("c1150_", 1:8)), 1,
                                      bin_mean_from_probs, midpoints = mp_c1150_ann),
              sd_pi_ann       = sqrt(apply(select(., paste0("c1150_", 1:8)), 1,
                                           bin_var_from_probs, midpoints = mp_c1150_ann))),
  core %>% filter(a0030 >= 31) %>%
    mutate(
      cb_1 = coalesce(c1152_1, 0) + coalesce(c1152_2, 0),
      cb_2 = c1152_3, cb_3 = c1152_4, cb_4 = c1152_5,
      cb_5 = c1152_6, cb_6 = c1152_7, cb_7 = c1152_8,
      cb_8 = coalesce(c1152_9, 0) + coalesce(c1152_10, 0)
    ) %>%
    transmute(a0010, a0030,
              sigma_pi_sq_qoq = apply(select(., paste0("cb_", 1:8)), 1,
                                      bin_var_from_probs, midpoints = mp_c1150_qoq),
              mu_pi_qoq       = apply(select(., paste0("cb_", 1:8)), 1,
                                      bin_mean_from_probs, midpoints = mp_c1150_qoq),
              mu_pi_ann       = apply(select(., paste0("cb_", 1:8)), 1,
                                      bin_mean_from_probs, midpoints = mp_c1150_ann),
              sd_pi_ann       = sqrt(apply(select(., paste0("cb_", 1:8)), 1,
                                           bin_var_from_probs, midpoints = mp_c1150_ann)))
)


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
# FD equation: Δ₃E_{i,t} = c₁·Δ₃E_{i,t-3} + c₂·Δ₃π_{t-1} + Δ₃u_{i,t}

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
  left_join(
    sigma_pi_sq_wave %>% transmute(a0010, a0030_join = a0030 + 3L,
                                   sigma_pi_sq_tm3 = sigma_pi_sq_qoq,
                                   mu_pi_tm3       = mu_pi_qoq,
                                   mu_pi_ann_tm3   = mu_pi_ann,
                                   sd_pi_ann_tm3   = sd_pi_ann),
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
  slice_head(n = 18) %>%   # cap at first 18 AH obs (~first 24 raw waves)
  ungroup()

ah_ids <- unique(df_ah$a0010)

cat("AH estimation sample:", nrow(df_ah), "obs,", n_distinct(df_ah$a0010), "individuals\n")

# Raw survey responses for AH-sample individuals, not restricted to FD observations.
# Only pull what is needed from df_comb; group vars come from ind_demog (modal assignment).
df_desc <- df_comb %>%
  select(a0010, a0030, exp_infl_1y_pf) %>%
  filter(a0010 %in% ah_ids,
         !is.na(exp_infl_1y_pf),
         exp_infl_1y_pf >= lob, exp_infl_1y_pf <= upb) %>%
  left_join(sigma_pi_sq_wave %>% select(a0010, a0030, mu_pi_ann, sd_pi_ann),
            by = c("a0010", "a0030")) %>%
  filter(!is.na(mu_pi_ann)) %>%
  left_join(ind_demog %>% select(a0010, gender_var, age_var, quint_var, educ_var),
            by = "a0010")

sigma_pi_sq_ind <- sigma_pi_sq_wave %>%
  filter(a0010 %in% ah_ids, !is.na(sigma_pi_sq_qoq)) %>%
  group_by(a0010) %>%
  summarise(sigma_pi_sq_i = median(sigma_pi_sq_qoq), n_bin_obs = n(), .groups = "drop")

rm(sigma_pi_sq_wave)

cat("sigma_pi_sq_ind: median bin variance for", nrow(sigma_pi_sq_ind), "of",
    length(ah_ids), "AH individuals (all valid bin waves)\n")
cat("Bin variance (sigma_pi_sq_tm3): available for",
    sum(!is.na(df_ah$sigma_pi_sq_tm3)), "of", nrow(df_ah), "AH observations\n")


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
    file = file.path(base_output_path, "desc_stats.tex")
  )
  cat("Descriptive stats table written to output/\n")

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


#### Population-level estimate (no split, no CP weights) ####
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
  plot_bin_variance_ts(df_desc, split_var, all_var_labels[[split_var]],
                       unname(cov_labels_map[split_var]), split, base_output_path)

  #### AH-IV estimates ####
  res <- conduct_rev_att(split, split_labels, data = df_for_split)

  #### Group-level sigma_pi_sq (CP-weighted, using all valid bin waves) ####
  df_sigma <- df_for_split %>%
    filter(!is.na(wb_wgt)) %>%
    distinct(a0010, !!sym(split_var), wb_wgt) %>%
    left_join(sigma_pi_sq_ind, by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i)) %>%
    rename(sigma_i = sigma_pi_sq_i)

  sigma_g    <- setNames(numeric(N_grp), split_labels)
  se_sigma_g <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    lbl  <- split_labels[i]
    df_g <- df_sigma %>% filter(!!sym(split_var) == i)
    if (nrow(df_g) == 0) { sigma_g[i] <- NA_real_; se_sigma_g[i] <- NA_real_; next }
    w    <- df_g$wb_wgt
    x    <- df_g$sigma_i
    mu_g <- sum(w * x) / sum(w)
    sigma_g[i]    <- mu_g
    se_sigma_g[i] <- sqrt(sum(w^2 * (x - mu_g)^2)) / sum(w)
  }

  # Wald test for sigma_pi_sq equality across groups (F-test from weighted lm)
  df_sigma_test <- df_sigma %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                        labels = split_labels))
  if (n_distinct(df_sigma_test$grp) >= 2 && nrow(df_sigma_test) > N_grp) {
    m_sigma_test <- lm(sigma_i ~ grp, data = df_sigma_test, weights = wb_wgt)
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

cat("CP-weighted tables written to output/\n")

plot_gamma_differences(results, base_output_path)
cat("Gamma differences plot written to output/\n")


#### Unweighted results ####
# Same sample as df_ah, no observation weights.

results_uw <- results[results$split == "population", , drop = FALSE]

for (split in splits) {
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  N_grp        <- length(split_labels)

  #### AH-IV estimates (unweighted) ####
  res_uw <- conduct_rev_att(
    split, split_labels,
    data        = df %>% filter(!is.na(!!sym(split_var))),
    use_weights = FALSE
  )

  #### Group-level sigma_pi_sq (unweighted, using all valid bin waves) ####
  df_sigma_uw <- df %>%
    filter(!is.na(!!sym(split_var))) %>%
    distinct(a0010, !!sym(split_var)) %>%
    left_join(sigma_pi_sq_ind, by = "a0010") %>%
    filter(!is.na(sigma_pi_sq_i)) %>%
    rename(sigma_i = sigma_pi_sq_i)

  sigma_g_uw    <- setNames(numeric(N_grp), split_labels)
  se_sigma_g_uw <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    x <- df_sigma_uw$sigma_i[df_sigma_uw[[split_var]] == i]
    n_g <- length(x)
    if (n_g == 0) { sigma_g_uw[i] <- NA_real_; se_sigma_g_uw[i] <- NA_real_; next }
    sigma_g_uw[i]    <- mean(x)
    se_sigma_g_uw[i] <- sd(x) / sqrt(n_g)
  }

  df_sigma_test_uw <- df_sigma_uw %>%
    mutate(grp = factor(!!sym(split_var), levels = seq_along(split_labels),
                        labels = split_labels))
  if (n_distinct(df_sigma_test_uw$grp) >= 2 && nrow(df_sigma_test_uw) > N_grp) {
    p_sigma_uw <- anova(lm(sigma_i ~ grp, data = df_sigma_test_uw))[1, "Pr(>F)"]
  } else {
    p_sigma_uw <- NA_real_
  }

  #### Lambda_tilde (unweighted sigma as plug-in) ####
  lambda_iv6_uw <- setNames(numeric(N_grp), split_labels)
  se_lam_iv6_uw <- setNames(numeric(N_grp), split_labels)
  lambda_iv9_uw <- setNames(numeric(N_grp), split_labels)
  se_lam_iv9_uw <- setNames(numeric(N_grp), split_labels)

  for (i in seq_along(split_labels)) {
    lbl   <- split_labels[i]
    sig_g <- sigma_g_uw[i]

    for (pfx in c("iv6", "iv9")) {
      nm_c1 <- paste0("c1_", pfx, "_", lbl)
      nm_c2 <- paste0("c2_", pfx, "_", lbl)
      beta  <- if (pfx == "iv6") res_uw$beta_iv6 else res_uw$beta_iv9
      V_full <- if (pfx == "iv6") res_uw$V_iv6   else res_uw$V_iv9
      c1    <- beta[nm_c1]; c2 <- beta[nm_c2]
      V_g   <- V_full[c(nm_c1, nm_c2), c(nm_c1, nm_c2)]
      lam   <- 2 * c1 * (c1 + c2) * sig_g
      grad  <- c(2 * (2 * c1 + c2) * sig_g, 2 * c1 * sig_g)
      se    <- sqrt(as.numeric(t(grad) %*% V_g %*% grad))
      if (pfx == "iv6") { lambda_iv6_uw[i] <- as.numeric(lam); se_lam_iv6_uw[i] <- se }
      else              { lambda_iv9_uw[i] <- as.numeric(lam); se_lam_iv9_uw[i] <- se }
    }
  }

  make_H_lambda_uw <- function(pfx) {
    function(b) {
      lam <- sapply(split_labels, function(lbl) {
        c1 <- b[paste0("c1_", pfx, "_", lbl)]
        c2 <- b[paste0("c2_", pfx, "_", lbl)]
        2 * c1 * (c1 + c2) * sigma_g_uw[lbl]
      })
      sapply(2:N_grp, function(i) lam[i] - lam[1])
    }
  }
  p_lambda_iv6_uw <- if (any(is.na(sigma_g_uw))) NA_real_ else
    wald_test(make_H_lambda_uw("iv6"), res_uw$beta_iv6, res_uw$V_iv6)
  p_lambda_iv9_uw <- if (any(is.na(sigma_g_uw))) NA_real_ else
    wald_test(make_H_lambda_uw("iv9"), res_uw$beta_iv9, res_uw$V_iv9)

  #### Accumulate ####
  for (i in seq_along(split_labels)) {
    lbl <- split_labels[i]
    results_uw <- rbind(results_uw, data.frame(
      label          = lbl,
      split          = split,
      is_first       = (i == 1),
      gamma_iv6      = res_uw$gamma_iv6[[lbl]],          se_iv6         = res_uw$se_iv6[[lbl]],
      rho_iv6        = res_uw$rho_iv6[[lbl]],            se_rho_iv6     = res_uw$se_rho_iv6[[lbl]],
      p_gamma_iv6    = if (i == 1) res_uw$p_gamma_iv6   else NA_real_,
      p_rho_iv6      = if (i == 1) res_uw$p_rho_iv6     else NA_real_,
      c1_iv6         = res_uw$c1_iv6[[lbl]],             se_c1_iv6      = res_uw$se_c1_iv6[[lbl]],
      p_c1_iv6       = if (i == 1) res_uw$p_c1_iv6      else NA_real_,
      c2_iv6         = res_uw$c2_iv6[[lbl]],             se_c2_iv6      = res_uw$se_c2_iv6[[lbl]],
      p_c2_iv6       = if (i == 1) res_uw$p_c2_iv6      else NA_real_,
      f_stat_iv6     = res_uw$f_stat_iv6[[lbl]],
      gamma_iv9      = res_uw$gamma_iv9[[lbl]],          se_iv9         = res_uw$se_iv9[[lbl]],
      rho_iv9        = res_uw$rho_iv9[[lbl]],            se_rho_iv9     = res_uw$se_rho_iv9[[lbl]],
      p_gamma_iv9    = if (i == 1) res_uw$p_gamma_iv9   else NA_real_,
      p_rho_iv9      = if (i == 1) res_uw$p_rho_iv9     else NA_real_,
      c1_iv9         = res_uw$c1_iv9[[lbl]],             se_c1_iv9      = res_uw$se_c1_iv9[[lbl]],
      p_c1_iv9       = if (i == 1) res_uw$p_c1_iv9      else NA_real_,
      c2_iv9         = res_uw$c2_iv9[[lbl]],             se_c2_iv9      = res_uw$se_c2_iv9[[lbl]],
      p_c2_iv9       = if (i == 1) res_uw$p_c2_iv9      else NA_real_,
      f_stat_iv9     = res_uw$f_stat_iv9[[lbl]],
      sigma_pi_sq    = sigma_g_uw[[lbl]],                se_sigma_pi_sq = se_sigma_g_uw[[lbl]],
      p_sigma_pi_sq  = if (i == 1) p_sigma_uw            else NA_real_,
      lambda_iv6     = lambda_iv6_uw[[lbl]],             se_lambda_iv6  = se_lam_iv6_uw[[lbl]],
      p_lambda_iv6   = if (i == 1) p_lambda_iv6_uw       else NA_real_,
      lambda_iv9     = lambda_iv9_uw[[lbl]],             se_lambda_iv9  = se_lam_iv9_uw[[lbl]],
      p_lambda_iv9   = if (i == 1) p_lambda_iv9_uw       else NA_real_,
      n              = res_uw$n[[lbl]],
      individuals    = res_uw$individuals[[lbl]],
      stringsAsFactors = FALSE
    ))
  }

  rm(res_uw, df_sigma_uw, df_sigma_test_uw,
     sigma_g_uw, se_sigma_g_uw,
     lambda_iv6_uw, lambda_iv9_uw, se_lam_iv6_uw, se_lam_iv9_uw)
}

make_revealed_attention_tex_table(
  results_uw,
  instrument = "iv9",
  weighted   = FALSE,
  label      = "revealed_attention_iv9_uw",
  file       = file.path(base_output_path, "revealed_attention_iv9_uw.tex")
)

make_revealed_attention_tex_table(
  results_uw,
  instrument = "iv6",
  weighted   = FALSE,
  label      = "revealed_attention_iv6_uw",
  file       = file.path(base_output_path, "revealed_attention_iv6_uw.tex")
)

cat("Unweighted tables written to output/\n")

plot_gamma_differences(results_uw, base_output_path,
                       filename = "gamma_differences_uw.png")
cat("Unweighted gamma differences plot written to output/\n")




#### Time-window population estimates (quick-and-dirty) ####
# Sorted by a0030 = wave of current expectation E_t (the LHS variable).
# Wave index: a0030 = months since Jan 2020 + 1, so Feb 2022 = 26, Mar 2022 = 27,
# Dec 2023 = 48, Jan 2024 = 49.

tw_windows <- list(
  "Mar 2021 - Dec 2023" = c(-Inf,  48),
  "Jan 2024 - end"      = c(49L,  Inf)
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
  sig_w   <- df_w %>% filter(!is.na(sigma_pi_sq_tm3)) %>%
    group_by(a0010) %>% summarise(s = median(sigma_pi_sq_tm3), .groups = "drop") %>%
    pull(s) %>% mean()
  lam_w   <- 2 * sp$c1 * (sp$c1 + sp$c2) * sig_w
  cat(sprintf("%-22s  %7.3f  %7.3f  %7.3f  %7.3f  %10.4f  %8.4f  %7.1f  %6d\n",
              nm, sp$c1, sp$c2, sp$gamma, sp$rho, sig_w, lam_w, sp$f_stat, nrow(df_w)))
}
cat("\n")


#### Time-window analysis (iv9, unweighted, all splits) ####

tw_full_windows <- list(
  w1 = c(-Inf, 48),
  w2 = c(49,  Inf)
)

run_tw_full <- function(df_all, wave_lo, wave_hi, splits, all_var_labels, cov_labels_map) {
  df_tw <- df_all %>% filter(a0030 >= wave_lo, a0030 <= wave_hi)
  cat(sprintf("  Window [%s, %s]: %d obs, %d individuals\n",
              wave_lo, wave_hi, nrow(df_tw), n_distinct(df_tw$a0010)))

  res_tw <- data.frame()

  for (split in splits) {
    split_var    <- paste0(split, "_var")
    split_labels <- unname(all_var_labels[[split_var]])
    N_grp        <- length(split_labels)

    df_for_split <- df_tw %>% filter(!is.na(!!sym(split_var)))

    # AH-IV estimates (iv9 only, unweighted)
    res <- conduct_rev_att(split, split_labels, data = df_for_split,
                           use_weights = FALSE)

    # Group-level sigma_pi_sq (unweighted)
    df_sigma <- df_for_split %>%
      filter(!is.na(sigma_pi_sq_tm3)) %>%
      group_by(a0010, !!sym(split_var)) %>%
      summarise(sigma_i = median(sigma_pi_sq_tm3), .groups = "drop")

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
  weighted     = FALSE,
  sample_label = "2020--2023",
  label        = "revealed_attention_iv9_w1",
  file         = file.path(base_output_path, "revealed_attention_iv9_w1.tex")
)

make_revealed_attention_tex_table(
  results_w2,
  instrument   = "iv9",
  weighted     = FALSE,
  sample_label = "2024--2026",
  label        = "revealed_attention_iv9_w2",
  file         = file.path(base_output_path, "revealed_attention_iv9_w2.tex")
)

cat("Time-window tables written to output/\n")

plot_gamma_differences_multi(
  results_list = list(
    "Full sample"           = results,
    "Start – Dec 2023" = results_w1,
    "Jan 2024 – end"  = results_w2
  ),
  output_path = base_output_path,
  filename    = "gamma_differences_windows.png"
)
cat("Time-window gamma differences plot written to output/\n")
