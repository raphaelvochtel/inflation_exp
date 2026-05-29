#### small helper function ####
bring_to_qoq <- function(x){
  x_qoq = ((1+x/100)^(1/4)-1) * 100
  return(x_qoq)
}

#### Load Data ####
# core monthly

if (("core" %in% ls()) == FALSE ){
  years <- 2020:2026

  core_list <- list()
  for (y in years) {
    file_path <- file.path(input_data_path, paste0("ecb.CES_data_", y, "_monthly.en.csv"))

    core_list[[as.character(y)]] <- read.csv(file_path)
  }
  core <- do.call(rbind, core_list)
  rm(core_list, years, y)
}


df_udf <- core %>%
  arrange(a0020) %>%
  mutate(
    age_var = factor(a1010_age_prec),
    country_var = as.numeric(factor(a0020)),
    round_to_0_5 = ifelse(c1120 != 0 & c1120 %% 0.5 == 0, 1, 0),
    round_to_1 = ifelse(c1120 != 0 & c1120 %% 1 == 0, 1, 0),
    round_to_2 = ifelse(c1120 != 0 & c1120 %% 2 == 0, 1, 0),
    round_to_2_5 = ifelse(c1120 != 0 & c1120 %% 2.5 == 0, 1, 0),
    round_to_5 = ifelse(c1120 != 0 & c1120 %% 5 == 0, 1, 0),
    round_to_10 = ifelse(c1120 != 0 & c1120 %% 10 == 0, 1, 0),
    round_to_20 = ifelse(c1120 != 0 & c1120 %% 20 == 0, 1, 0)
  ) %>%
  rename(
    quint_var = b7040_quintile,
    exp_infl_1y_pf = c1120, # from wave 1 onward
    exp_infl_3y_pf = c1220, # from wave 1 onward
    exp_infl_5y_pf = e2020  # from wave 32 onward
  ) %>%
  select(
    a0010, a0020, a0030, wgt, age_var, quint_var, country_var,
    exp_infl_1y_pf, exp_infl_3y_pf, exp_infl_5y_pf,
    contains("round_to")
  )

indiv_rounding <- df_udf %>%
  group_by(a0010) %>%
  summarise(
    indiv_p_0_5  = mean(round_to_0_5,  na.rm = TRUE),
    indiv_p_1    = mean(round_to_1,    na.rm = TRUE),
    indiv_p_2    = mean(round_to_2,    na.rm = TRUE),
    indiv_p_2_5  = mean(round_to_2_5,  na.rm = TRUE),
    indiv_p_5    = mean(round_to_5,    na.rm = TRUE),
    indiv_p_10   = mean(round_to_10,   na.rm = TRUE),
    indiv_p_20   = mean(round_to_20,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    corr_0_5 = indiv_p_0_5 - indiv_p_1   - indiv_p_2_5 + indiv_p_5,
    corr_1   = indiv_p_1   - indiv_p_2   - indiv_p_5   + indiv_p_10,
    corr_2   = indiv_p_2   - indiv_p_10,
    corr_2_5 = indiv_p_2_5 - indiv_p_5,
    corr_5   = indiv_p_5   - indiv_p_10,
    corr_10  = indiv_p_10  - indiv_p_20,
    corr_20  = indiv_p_20,
    hat_sigma_xi_sq = corr_0_5 * (bring_to_qoq(0.5)^2/12) +
                      corr_1   * (bring_to_qoq(1)^2/12) +
                      corr_2   * (bring_to_qoq(2)^2/12) +
                      corr_2_5 * (bring_to_qoq(2.5)^2/12) +
                      corr_5   * (bring_to_qoq(5)^2/12) +
                      corr_10  * (bring_to_qoq(10)^2/12) +
                      corr_20  * (bring_to_qoq(20)^2/12)
  )

# group assignment for quintile and age based on which it belonged to the most
df_udf <- df_udf %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(
    tenure = row_number(),
    original_quint_var = quint_var,
    original_age_var   = age_var,
    quint_var = as.numeric(names(which.max(table(quint_var)))),
    age_var   = factor(names(which.max(table(age_var))), levels = levels(age_var)),
    change_age = ifelse(age_var != original_age_var, 1, 0),
    change_quint = ifelse(quint_var != original_quint_var, 1, 0)
  ) %>%
  ungroup()

# background module
rec_backg <- read.csv(file.path(input_data_path, "ecb.CES_data_background.en.csv"))

rec_backg <- rec_backg %>%
  mutate(
    quiz_score = rowSums(
      cbind(b5020 == 1, b5030 == 3, b5040 == 2, b5050 == 2),
      na.rm = TRUE
    ),
    gender_var = factor(a1020_prec),
    educ_var = b2100_prec
  ) %>%
  select(a0010, quiz_score, gender_var, educ_var)

# topical CB survey
top_cb <- read.csv(file.path(input_data_path, "ecb.CES_modules_topical_cb.en.csv"))

top_cb <- top_cb %>%
  rename(self_assessed_att = x8110) %>% # available in waves 44 56 68
  select(a0010, a0030, self_assessed_att)


#### Load CPI Data ####
cpi_data <- read.csv(file.path(input_data_path, "prc_hicp_minr_page_linear_2_0.csv"))

cpi_data <- cpi_data %>%
  rename(a0020 := "geo",
         cpi := "OBS_VALUE") %>%
  group_by(a0020) %>%
  mutate(date = ym(TIME_PERIOD)) %>%
  arrange(date) %>%
  group_modify(~{
    df = .x
    ts_obj = ts(df$cpi, frequency = 12,
                start = c(year(min(df$date)), month(min(df$date))))
    df$cpi_sa = as.numeric(final(seas(ts_obj)))
    df
  }) %>%
  mutate(
    a0030    = interval(lubridate::ym("2020-01"), date) %/% months(1) + 1,
    infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
    infl_tm1 = dplyr::lag(infl_t, 1L), NA_real_,
  ) %>%
  ungroup() %>%
  filter(a0030 >= 1) %>%
  select(a0020, a0030, infl_t, infl_tm1) %>%
  arrange(a0020, a0030)


#### Combine to one df ####
df_comb <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(top_cb, by = c("a0010", "a0030")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))

# Collapse categories
df_comb <- df_comb %>%
  mutate(
    age_var = factor(
      ifelse(as.integer(age_var) == 4L, 3L, as.integer(age_var)), # age: 71+ (code 4) → 50+ (code 3)
      levels = 1:3
    ),
    educ_var = ifelse(
      educ_var == 2L, 1L,        # higher secondary (code 2) → secondary education (code 1)
      ifelse(educ_var == 3L, 2L, # higher education: recode 3 → 2 to keep codes sequential
             educ_var))
  )

rm(df_udf, top_cb, rec_backg)


#### Build AH first-difference dataset ####

# Outlier filter losses (obs with non-NA expectation outside winsorization bounds)
{
  winsor_dropped <- df_comb %>%
    filter(!is.na(exp_infl_1y_pf),
           exp_infl_1y_pf < winsor_lower | exp_infl_1y_pf > winsor_upper)
  cat("Outlier filter: dropped", nrow(winsor_dropped), "obs from",
      n_distinct(winsor_dropped$a0010), "individuals\n")
  rm(winsor_dropped)
}

ah_lookup <- df_comb %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < winsor_lower | exp_infl_1y_pf > winsor_upper,
      NA_real_,
      exp_infl_1y_pf
    ),
    E_t = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(E_t), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
  select(a0010, a0030, E_t, infl_tm1, tenure)

# Rearranged FD equation
#   Δ₃E_{i,t} = (β₁−β₂)·Δ₃E_{i,t-3}  +  β₂·Δ₃π_{t-1}  +  Δ₃u_{i,t}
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
    d_E_t      = E_t   - E_tm3,        # Δ₃E_{i,t}   [LHS]
    d_E_tm3    = E_tm3 - E_tm6,        # Δ₃E_{i,t-3} [endogenous]
    d_infl_tm1 = infl_tm1 - infl_tm4,  # Δ₃π_{t-1}   [exogenous]
    swing      = abs(d_E_t)
  )

# Swing filter losses (entire individual dropped if any |Δ₃E| > swing_threshold)
{
  swing_dropped <- df_fd %>%
    group_by(a0010) %>%
    filter(any(swing > swing_threshold, na.rm = TRUE)) %>%
    ungroup()
  cat("Swing filter: dropped", n_distinct(swing_dropped$a0010), "individuals (",
      nrow(swing_dropped), "obs)\n")
  rm(swing_dropped)
}

df_fd <- df_fd %>%
  group_by(a0010) %>%
  filter(!any(swing > swing_threshold, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

cat("AH full sample:", nrow(df_fd), "obs,", n_distinct(df_fd$a0010), "individuals\n")


#### Pre-filter data with demographics (needed for robustness checks) ####

# n_raw: non-NA, winsorized, demog-complete observations per individual
n_raw_per_ind <- ah_lookup %>% count(a0010, name = "n_raw")

# n_ah: actual AH first-difference observations per individual after all filters
n_ah_per_ind <- df_fd %>% count(a0010, name = "n_ah")

# Demographic variables (modal group assignment, constant per individual in df_comb).
ind_demog <- df_comb %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  slice(1L) %>%
  ungroup() %>%
  select(a0010, a0020, gender_var, age_var, quint_var, educ_var)

# df_fd with demographics; serves as the pre-filter "full AH sample" for robustness checks
df_fd_demog <- df_fd %>%
  left_join(ind_demog, by = "a0010") %>%
  left_join(
    df_comb %>% select(a0010, a0030, exp_infl_5y_pf),
    by = c("a0010", "a0030")
  ) %>%
  left_join(
    df_comb %>% transmute(a0010, a0030 = a0030 + 3L, exp_infl_5y_pf_tm3 = exp_infl_5y_pf),
    by = c("a0010", "a0030")
  )


#### AH estimation sample ####

# Filter: n_ah >= 3; long-tenure individuals are included but capped at their first 18 AH obs
ah_ids <- n_raw_per_ind %>%
  left_join(n_ah_per_ind, by = "a0010") %>%
  replace_na(list(n_ah = 0L)) %>%
  filter(n_ah >= 3L) %>%
  pull(a0010)

df_ah <- df_fd_demog %>%
  filter(a0010 %in% ah_ids) %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  slice_head(n = 18) %>%
  ungroup()

cat("AH estimation sample:", nrow(df_ah), "obs,", n_distinct(df_ah$a0010), "individuals\n")


#### Diagnostic plots ####
plot_panel_depth(core, df_fd, base_output_path)
att_by_compl_obs_group(df_ah, output_path = base_output_path)






#### Analysis ####

df <- df_ah

splits = c("gender", "age", "quint", "educ")

dropped_bins_list = list()

cov_labels_map <- c(age_var = "Age", gender_var = "Gender",
                    quint_var = "Income", educ_var = "Education")

all_var_labels <- list(
  gender_var = setNames(
    c("male", "female"),
    as.character(sort(unique(na.omit(as.character(df$gender_var)))))
  ),
  age_var = setNames(
    c("18-34", "35-49", "50+"),
    as.character(sort(unique(na.omit(as.character(df$age_var)))))
  ),
  quint_var = setNames(
    c("Q1", "Q2", "Q3", "Q4", "Q5"),
    as.character(sort(unique(na.omit(df$quint_var))))
  ),
  educ_var = setNames(
    c("secondary", "higher"),
    as.character(sort(unique(na.omit(df$educ_var))))
  )
)

rev_att = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_const=numeric(), se_gamma_const=numeric(), p_gamma_const=numeric(),
  gamma_true_const=numeric(), se_gamma_true_const=numeric(), p_gamma_true_const=numeric(),
  n=numeric(), individuals=numeric(),
  stringsAsFactors=FALSE
)

rev_att_fe_comp = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_cs=numeric(), se_gamma_cs=numeric(), p_gamma_cs=numeric(),
  gamma_gfe=numeric(), se_gamma_gfe=numeric(), p_gamma_gfe=numeric(),
  gamma_ife=numeric(), se_gamma_ife=numeric(), p_gamma_ife=numeric(),
  n=numeric(), individuals=numeric(),
  stringsAsFactors=FALSE
)

rev_att_fe_comp_cfe = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_cs=numeric(), se_gamma_cs=numeric(), p_gamma_cs=numeric(),
  gamma_gfe=numeric(), se_gamma_gfe=numeric(), p_gamma_gfe=numeric(),
  gamma_ife=numeric(), se_gamma_ife=numeric(), p_gamma_ife=numeric(),
  n=numeric(), individuals=numeric(),
  stringsAsFactors=FALSE
)

self_rep_att = data.frame(
  label=character(), split=character(), is_first=logical(), is_ref=logical(),
  beta=numeric(), se_beta=numeric(),
  ame_1=numeric(), ame_2=numeric(), ame_3=numeric(),
  ame_4=numeric(), ame_5=numeric(),
  n=numeric(),
  stringsAsFactors=FALSE
)

rev_att_tenure = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_const=numeric(), se_gamma_const=numeric(), p_gamma_const=numeric(),
  gamma_true_const=numeric(), se_gamma_true_const=numeric(), p_gamma_true_const=numeric(),
  n=numeric(), individuals=numeric(),
  stringsAsFactors=FALSE
)

rev_att_5y = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_ife=numeric(), se_ife=numeric(), p_ife=numeric(),
  gamma_5y_fe=numeric(), se_5y_fe=numeric(), p_5y_fe=numeric(),
  gamma_5y_full=numeric(), se_5y_full=numeric(), p_5y_full=numeric(),
  n_ife=numeric(), individuals_ife=numeric(),
  n_5y_fe=numeric(), individuals_5y_fe=numeric(),
  n_5y_full=numeric(), individuals_5y_full=numeric(),
  stringsAsFactors=FALSE
)

rev_att_9lag = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_e6=numeric(), se_e6=numeric(), p_e6=numeric(),
  gamma_star=numeric(), se_star=numeric(), p_star=numeric(),
  gamma_e9=numeric(), se_e9=numeric(), p_e9=numeric(),
  n_e6=numeric(), n_e9=numeric(),
  stringsAsFactors=FALSE
)

moment_ident = data.frame(
  raw_0_5=numeric(), raw_1=numeric(), raw_2=numeric(), raw_2_5=numeric(),
  raw_5=numeric(), raw_10=numeric(), raw_20=numeric(),
  corr_0_5=numeric(), corr_1=numeric(), corr_2=numeric(), corr_2_5=numeric(),
  corr_5=numeric(), corr_10=numeric(), corr_20=numeric(),
  hat_sigma_xi_sq=numeric(), hat_m_g=numeric()
)


#### Population-level AH estimate (no split, no weighting) ####
{
  ab_iv_pop <- feols(
    d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
    data    = df,
    cluster = ~a0010
  )
  c1_pop <- coef(ab_iv_pop)["fit_d_E_tm3"]
  c2_pop <- coef(ab_iv_pop)["d_infl_tm1"]
  gamma_ah_pop <- as.numeric(c2_pop / (c1_pop + c2_pop))

  V_pop <- vcov(ab_iv_pop)
  grad  <- c(-c2_pop / (c1_pop + c2_pop)^2, c1_pop / (c1_pop + c2_pop)^2)
  names(grad) <- c("fit_d_E_tm3", "d_infl_tm1")
  se_ah_pop <- as.numeric(sqrt(t(grad) %*% V_pop[names(grad), names(grad)] %*% grad))

  # Population bias correction (equal weights, no CP reweighting)
  m_pop  <- with(df[!is.na(df$E_tm6) & !is.na(df$d_E_tm3), ], {
    mE  <- mean(E_tm6,   na.rm = TRUE)
    mdE <- mean(d_E_tm3, na.rm = TRUE)
    mean((E_tm6 - mE) * (d_E_tm3 - mdE), na.rm = TRUE)
  })
  ind_pop <- df %>%
    filter(!is.na(E_tm6), !is.na(d_E_tm3)) %>%
    group_by(a0010) %>%
    slice(1L) %>%
    ungroup() %>%
    left_join(select(indiv_rounding, a0010, hat_sigma_xi_sq), by = "a0010") %>%
    filter(!is.na(hat_sigma_xi_sq))
  sigma_pop  <- mean(ind_pop$hat_sigma_xi_sq)
  n_pop_ind  <- nrow(ind_pop)
  var_s_pop  <- var(ind_pop$hat_sigma_xi_sq) / n_pop_ind
  var_m_pop  <- {
    mE  <- mean(df$E_tm6[!is.na(df$E_tm6) & !is.na(df$d_E_tm3)], na.rm = TRUE)
    mdE <- mean(df$d_E_tm3[!is.na(df$E_tm6) & !is.na(df$d_E_tm3)], na.rm = TRUE)
    ind_S <- df %>%
      filter(!is.na(E_tm6), !is.na(d_E_tm3)) %>%
      mutate(h = (E_tm6 - mE) * (d_E_tm3 - mdE)) %>%
      group_by(a0010) %>%
      summarise(T_i = n(), S_i = sum(h), .groups = "drop")
    n_i <- nrow(ind_S); N_obs <- nrow(df[!is.na(df$E_tm6) & !is.na(df$d_E_tm3), ])
    (n_i / (n_i - 1)) * sum((ind_S$S_i - m_pop * ind_S$T_i)^2) / N_obs^2
  }
  gamma_true_pop <- NA_real_; se_gamma_true_pop <- NA_real_
  if (!is.na(m_pop) && !is.na(sigma_pop) && m_pop != 0 &&
      (m_pop + sigma_pop) != 0 && m_pop * (m_pop + sigma_pop) > 0) {
    r_pop   <- m_pop / (m_pop + sigma_pop)
    c1c_pop <- r_pop * c1_pop
    denom   <- c1c_pop + c2_pop
    gamma_true_pop <- as.numeric(c2_pop / denom)
    g_c1 <- -r_pop * c2_pop / denom^2
    g_c2 <-  c1c_pop       / denom^2
    g_r  <- -c1_pop * c2_pop / denom^2
    g_m  <-  g_r * sigma_pop / (m_pop + sigma_pop)^2
    g_s  <- -g_r * m_pop     / (m_pop + sigma_pop)^2
    grad_bc <- c(g_c1, g_c2); names(grad_bc) <- names(grad)
    var_iv  <- as.numeric(t(grad_bc) %*% V_pop[names(grad_bc), names(grad_bc)] %*% grad_bc)
    se_gamma_true_pop <- sqrt(var_iv + g_m^2 * var_m_pop + g_s^2 * var_s_pop)
  }

  # Population CS/GFE (pooled OLS — no group or individual FE)
  df_cs_pop <- df %>% mutate(FE_tm1 = infl_tm1 - E_tm3)
  m_cs_pop  <- lm(E_t ~ E_tm3 + FE_tm1, data = df_cs_pop)
  b1_cs  <- coef(m_cs_pop)["E_tm3"];  b2_cs  <- coef(m_cs_pop)["FE_tm1"]
  V_cs_pop   <- vcovCL(m_cs_pop, cluster = ~a0010)[c("E_tm3","FE_tm1"), c("E_tm3","FE_tm1")]
  gamma_cs_pop <- as.numeric(b2_cs / b1_cs)
  grad_cs  <- c(-b2_cs / b1_cs^2, 1 / b1_cs); names(grad_cs) <- c("E_tm3", "FE_tm1")
  se_cs_pop    <- sqrt(as.numeric(t(grad_cs) %*% V_cs_pop %*% grad_cs))

  rev_att <- rbind(rev_att, data.frame(
    label               = "combined",
    split               = "population",
    is_first            = TRUE,
    gamma_const         = gamma_ah_pop,
    se_gamma_const      = se_ah_pop,
    p_gamma_const       = NA_real_,
    gamma_true_const    = gamma_true_pop,
    se_gamma_true_const = se_gamma_true_pop,
    p_gamma_true_const  = NA_real_,
    n                   = nrow(df),
    individuals         = n_distinct(df$a0010),
    stringsAsFactors    = FALSE
  ))

  rev_att_fe_comp <- rbind(rev_att_fe_comp, data.frame(
    label        = "combined",
    split        = "population",
    is_first     = TRUE,
    gamma_cs     = gamma_cs_pop,
    se_gamma_cs  = se_cs_pop,
    p_gamma_cs   = NA_real_,
    gamma_gfe    = NA_real_,
    se_gamma_gfe = NA_real_,
    p_gamma_gfe  = NA_real_,
    gamma_ife    = gamma_ah_pop,
    se_gamma_ife = se_ah_pop,
    p_gamma_ife  = NA_real_,
    n            = nrow(df),
    individuals  = n_distinct(df$a0010),
    stringsAsFactors = FALSE
  ))

  # Population 9-lag IV
  df_pop_9lag    <- df[!is.na(df$E_tm9), ]
  ab_iv_pop_9lag <- feols(
    d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
    data = df_pop_9lag, cluster = ~a0010
  )
  c1_pop_9   <- coef(ab_iv_pop_9lag)["fit_d_E_tm3"]
  c2_pop_9   <- coef(ab_iv_pop_9lag)["d_infl_tm1"]
  gamma_9_pop <- as.numeric(c2_pop_9 / (c1_pop_9 + c2_pop_9))
  V_pop_9    <- vcov(ab_iv_pop_9lag)[c("fit_d_E_tm3", "d_infl_tm1"),
                                      c("fit_d_E_tm3", "d_infl_tm1")]
  grad_9     <- c(-c2_pop_9 / (c1_pop_9 + c2_pop_9)^2, c1_pop_9 / (c1_pop_9 + c2_pop_9)^2)
  names(grad_9) <- c("fit_d_E_tm3", "d_infl_tm1")
  se_9_pop   <- sqrt(as.numeric(t(grad_9) %*% V_pop_9 %*% grad_9))

  rev_att_9lag <- rbind(rev_att_9lag, data.frame(
    label      = "combined",
    split      = "population",
    is_first   = TRUE,
    gamma_e6   = gamma_ah_pop,
    se_e6      = se_ah_pop,
    p_e6       = NA_real_,
    gamma_star = gamma_true_pop,
    se_star    = se_gamma_true_pop,
    p_star     = NA_real_,
    gamma_e9   = gamma_9_pop,
    se_e9      = se_9_pop,
    p_e9       = NA_real_,
    n_e6       = nrow(df),
    n_e9       = nrow(df_pop_9lag),
    stringsAsFactors = FALSE
  ))

  rm(ab_iv_pop, c1_pop, c2_pop, V_pop, grad,
     m_pop, ind_pop, sigma_pop, n_pop_ind, var_s_pop, var_m_pop,
     df_cs_pop, m_cs_pop, b1_cs, b2_cs, V_cs_pop, grad_cs,
     gamma_ah_pop, se_ah_pop, gamma_true_pop, se_gamma_true_pop,
     gamma_cs_pop, se_cs_pop,
     df_pop_9lag, ab_iv_pop_9lag, c1_pop_9, c2_pop_9,
     gamma_9_pop, V_pop_9, grad_9, se_9_pop)
}


top_by_ind <- df_comb %>%
  filter(!is.na(self_assessed_att)) %>%
  group_by(a0010) %>%
  slice_min(a0030, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(a0010, a0030, self_assessed_att)

for (split in splits) {
  #### Within-bin weights (ceteris paribus reweighting) ####
  split_var    <- paste0(split, "_var")
  split_labels <- unname(all_var_labels[[split_var]])
  cov_vars     <- setdiff(c("gender_var", "age_var", "quint_var", "educ_var"), split_var)

  df_wb_ind <- df %>%
    arrange(a0010, a0030) %>%
    group_by(a0010) %>%
    slice(1L) %>%
    ungroup() %>%
    select(a0010, all_of(c(split_var, cov_vars)))
  df_wb_ind$bin <- apply(df_wb_ind[, cov_vars, drop = FALSE], 1, paste, collapse = "|")

  df_wb_ind_full <- df_wb_ind %>%
    group_by(bin, !!sym(split_var)) %>%
    mutate(n_grp = n()) %>%
    group_by(bin) %>%
    mutate(
      full_support = n_distinct(!!sym(split_var)) == length(split_labels),
      sum_n        = sum(n_grp)
    ) %>%
    ungroup() %>%
    mutate(wb_wgt = if_else(full_support, sum_n / (n_grp*length(split_labels)), NA_real_))

  dropped_bin_ids <- df_wb_ind_full %>%
    filter(is.na(wb_wgt)) %>%
    distinct(bin) %>%
    pull(bin)

  if (length(dropped_bin_ids) > 0) {
    all_grp_codes <- as.character(sort(unique(df[[split_var]])))

    bin_counts <- df_wb_ind_full %>%
      filter(bin %in% dropped_bin_ids) %>%
      mutate(grp_code = as.character(!!sym(split_var))) %>%
      distinct(bin, grp_code, n_grp) %>%
      tidyr::complete(bin, grp_code = all_grp_codes,
                      fill = list(n_grp = 0L)) %>%
      mutate(grp_label = factor(all_var_labels[[split_var]][grp_code],
                                levels = split_labels))

    bin_wide <- bin_counts %>%
      select(bin, grp_label, n_grp) %>%
      tidyr::pivot_wider(names_from  = grp_label,
                         values_from = n_grp,
                         values_fill = 0L) %>%
      mutate(Total = rowSums(across(all_of(split_labels)), na.rm = TRUE))

    parts_mat    <- do.call(rbind, strsplit(bin_wide$bin, "\\|"))
    bin_parts_df <- as.data.frame(parts_mat, stringsAsFactors = FALSE)
    colnames(bin_parts_df) <- cov_vars
    for (v in cov_vars) {
      bin_parts_df[[v]] <- all_var_labels[[v]][bin_parts_df[[v]]]
    }
    colnames(bin_parts_df) <- cov_labels_map[cov_vars]

    result_df <- cbind(
      bin_parts_df,
      bin_wide[, c(split_labels, "Total"), drop = FALSE]
    )
    result_df <- result_df[do.call(order, as.list(bin_parts_df)), ]
    rownames(result_df) <- NULL

    dropped_bins_list[[split]] <- result_df
  }

  df_wb_ind <- df_wb_ind_full %>% select(a0010, wb_wgt)
  rm(df_wb_ind_full)

  df_for_split <- df %>% left_join(df_wb_ind, by = "a0010")
  rm(df_wb_ind)

  plot_obs_per_wave(df, split_var, all_var_labels[[split_var]],
                    unname(cov_labels_map[split_var]), split, base_output_path)
  plot_obs_per_topical_wave(top_by_ind, df, split_var, all_var_labels[[split_var]],
                             unname(cov_labels_map[split_var]), split, base_output_path)
  plot_self_rep_att_dist(top_by_ind, df, split_var, all_var_labels[[split_var]],
                         split, base_output_path)
  plot_self_rep_att_dist_wtd(top_by_ind, df, df_for_split, split_var, all_var_labels[[split_var]],
                              split, base_output_path)
  plot_attrition_by_split(df_comb, split_var, all_var_labels[[split_var]],
                          unname(cov_labels_map[split_var]), split, base_output_path,
                          ah_ids = unique(df_ah$a0010))

  #### Descriptive moments for estimation table ####
  rounding_by_group <- df_for_split %>%
    filter(!is.na(wb_wgt)) %>%
    group_by(a0010, !!sym(paste0(split, "_var"))) %>%
    summarise(wb_wgt = first(wb_wgt), .groups = "drop") %>%
    left_join(select(indiv_rounding, a0010,
                     indiv_p_0_5, indiv_p_1, indiv_p_2, indiv_p_2_5,
                     indiv_p_5, indiv_p_10, indiv_p_20,
                     corr_0_5, corr_1, corr_2, corr_2_5,
                     corr_5, corr_10, corr_20, hat_sigma_xi_sq), by = "a0010") %>%
    group_by(!!sym(paste0(split, "_var"))) %>%
    summarise(
      raw_0_5         = weighted.mean(indiv_p_0_5,     w = wb_wgt, na.rm = TRUE),
      raw_1           = weighted.mean(indiv_p_1,       w = wb_wgt, na.rm = TRUE),
      raw_2           = weighted.mean(indiv_p_2,       w = wb_wgt, na.rm = TRUE),
      raw_2_5         = weighted.mean(indiv_p_2_5,     w = wb_wgt, na.rm = TRUE),
      raw_5           = weighted.mean(indiv_p_5,       w = wb_wgt, na.rm = TRUE),
      raw_10          = weighted.mean(indiv_p_10,      w = wb_wgt, na.rm = TRUE),
      raw_20          = weighted.mean(indiv_p_20,      w = wb_wgt, na.rm = TRUE),
      corr_0_5        = weighted.mean(corr_0_5,        w = wb_wgt, na.rm = TRUE),
      corr_1          = weighted.mean(corr_1,          w = wb_wgt, na.rm = TRUE),
      corr_2          = weighted.mean(corr_2,          w = wb_wgt, na.rm = TRUE),
      corr_2_5        = weighted.mean(corr_2_5,        w = wb_wgt, na.rm = TRUE),
      corr_5          = weighted.mean(corr_5,          w = wb_wgt, na.rm = TRUE),
      corr_10         = weighted.mean(corr_10,         w = wb_wgt, na.rm = TRUE),
      corr_20         = weighted.mean(corr_20,         w = wb_wgt, na.rm = TRUE),
      hat_sigma_xi_sq = weighted.mean(hat_sigma_xi_sq, w = wb_wgt, na.rm = TRUE),
      .groups = "drop"
    )

  # hat_m_g = Cov(E_tm6, d_E_tm3) per group, weighted, computed per-individual
  m_g_by_group <- lapply(seq_along(split_labels), function(i) {
    lbl  <- split_labels[i]
    df_g <- df_for_split %>%
      filter(!!sym(paste0(split, "_var")) == i, !is.na(wb_wgt),
             !is.na(E_tm6), !is.na(d_E_tm3))
    wt  <- df_g$wb_wgt
    W_g <- sum(wt, na.rm = TRUE)
    mE  <- weighted.mean(df_g$E_tm6,   w = wt, na.rm = TRUE)
    mdE <- weighted.mean(df_g$d_E_tm3, w = wt, na.rm = TRUE)
    sum(wt * (df_g$E_tm6 - mE) * (df_g$d_E_tm3 - mdE), na.rm = TRUE) / W_g
  })

  summary_table <- rounding_by_group %>%
    mutate(hat_m_g = unlist(m_g_by_group)) %>%
    select(raw_0_5, raw_1, raw_2, raw_2_5, raw_5, raw_10, raw_20,
           corr_0_5, corr_1, corr_2, corr_2_5, corr_5, corr_10, corr_20,
           hat_sigma_xi_sq, hat_m_g) %>%
    as.data.frame()

  rownames(summary_table) <- split_labels
  moment_ident = rbind(moment_ident, summary_table)


  #### Bias correction struct_params (group-level σ_ξ² and its variance) ####
  struct_params <- setNames(
    lapply(seq_along(split_labels), function(i) {
      lbl   <- split_labels[i]
      ind_g <- df_for_split %>%
        filter(!!sym(paste0(split, "_var")) == i, !is.na(wb_wgt)) %>%
        arrange(a0010, a0030) %>%
        group_by(a0010) %>%
        slice(1L) %>%
        ungroup() %>%
        select(a0010, wb_wgt) %>%
        left_join(select(indiv_rounding, a0010, hat_sigma_xi_sq), by = "a0010") %>%
        filter(!is.na(hat_sigma_xi_sq))

      sigma_g   <- weighted.mean(ind_g$hat_sigma_xi_sq, w = ind_g$wb_wgt, na.rm = TRUE)
      n_g       <- nrow(ind_g)
      sum_wgt_g <- sum(ind_g$wb_wgt)
      var_s_g   <- (n_g / (n_g - 1)) *
        sum(ind_g$wb_wgt^2 * (ind_g$hat_sigma_xi_sq - sigma_g)^2) / sum_wgt_g^2

      list(sigma_xi_sq = sigma_g, var_sigma = var_s_g)
    }),
    split_labels
  )


  #### Revealed attention estimates ####
  rev_att_res = conduct_rev_att(split, split_labels, data = df_for_split,
                                struct_params = struct_params)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    new_row = data.frame(
      label               = lbl,
      split               = split,
      is_first            = (i == 1),
      gamma_const         = as.numeric(rev_att_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
      se_gamma_const      = as.numeric(rev_att_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
      p_gamma_const       = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal",   "const"]) else NA_real_,
      gamma_true_const    = as.numeric(rev_att_res[paste0("$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      se_gamma_true_const = as.numeric(rev_att_res[paste0("se_$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      p_gamma_true_const  = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma^*$ equal", "const"]) else NA_real_,
      n                   = as.numeric(rev_att_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
      individuals         = as.numeric(rev_att_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
      stringsAsFactors = FALSE
    )
    rev_att = rbind(rev_att, new_row)
  }

  #### 9-lag instrument robustness ####
  rev_att_9lag_res <- conduct_rev_att_9lag(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl     <- split_labels[i]
    new_row <- data.frame(
      label      = lbl,
      split      = split,
      is_first   = (i == 1),
      gamma_e6   = as.numeric(rev_att_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
      se_e6      = as.numeric(rev_att_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
      p_e6       = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal",   "const"]) else NA_real_,
      gamma_star = as.numeric(rev_att_res[paste0("$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      se_star    = as.numeric(rev_att_res[paste0("se_$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      p_star     = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma^*$ equal", "const"]) else NA_real_,
      gamma_e9   = rev_att_9lag_res$gamma[[lbl]],
      se_e9      = rev_att_9lag_res$se[[lbl]],
      p_e9       = if (i == 1) rev_att_9lag_res$p else NA_real_,
      n_e6       = as.numeric(rev_att_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
      n_e9       = rev_att_9lag_res$n[[lbl]],
      stringsAsFactors = FALSE
    )
    rev_att_9lag <- rbind(rev_att_9lag, new_row)
  }

  #### Tenure robustness ####
  rev_att_tenure_res = conduct_rev_att_tenure(split, split_labels, data = df_for_split,
                                              struct_params = struct_params)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    new_row = data.frame(
      label               = lbl,
      split               = split,
      is_first            = (i == 1),
      gamma_const         = as.numeric(rev_att_tenure_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
      se_gamma_const      = as.numeric(rev_att_tenure_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
      p_gamma_const       = if (i == 1) as.numeric(rev_att_tenure_res["p: all $\\gamma$ equal",   "const"]) else NA_real_,
      gamma_true_const    = as.numeric(rev_att_tenure_res[paste0("$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      se_gamma_true_const = as.numeric(rev_att_tenure_res[paste0("se_$\\gamma^*_\\text{", lbl, "}$"), "const"]),
      p_gamma_true_const  = if (i == 1) as.numeric(rev_att_tenure_res["p: all $\\gamma^*$ equal", "const"]) else NA_real_,
      n                   = as.numeric(rev_att_tenure_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
      individuals         = as.numeric(rev_att_tenure_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
      stringsAsFactors = FALSE
    )
    rev_att_tenure = rbind(rev_att_tenure, new_row)
  }

  # 5y-intercept robustness — estimation sample (same obs and weights as baseline)
  rev_att_5y_fe_res <- conduct_rev_att_5y(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl     <- split_labels[i]
    new_row <- data.frame(
      label               = lbl,
      split               = split,
      is_first            = (i == 1),
      gamma_ife           = as.numeric(rev_att_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
      se_ife              = as.numeric(rev_att_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
      p_ife               = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal", "const"]) else NA_real_,
      gamma_5y_fe         = rev_att_5y_fe_res$gamma[[lbl]],
      se_5y_fe            = rev_att_5y_fe_res$se[[lbl]],
      p_5y_fe             = if (i == 1) rev_att_5y_fe_res$p else NA_real_,
      gamma_5y_full       = NA_real_,
      se_5y_full          = NA_real_,
      p_5y_full           = NA_real_,
      n_ife               = as.numeric(rev_att_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
      individuals_ife     = as.numeric(rev_att_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
      n_5y_fe             = rev_att_5y_fe_res$n[[lbl]],
      individuals_5y_fe   = rev_att_5y_fe_res$individuals[[lbl]],
      n_5y_full           = NA_real_,
      individuals_5y_full = NA_real_,
      stringsAsFactors    = FALSE
    )
    rev_att_5y <- rbind(rev_att_5y, new_row)
  }

  #### Revealed attention FE comparison ####
  rev_att_fe_comp_res = conduct_rev_att_fe_comp(split, split_labels, data = df_for_split,
                                                 struct_params = struct_params)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    new_row = data.frame(
      label        = lbl,
      split        = split,
      is_first     = (i == 1),
      gamma_cs     = rev_att_fe_comp_res$gamma_cs[[lbl]],
      se_gamma_cs  = rev_att_fe_comp_res$se_cs[[lbl]],
      p_gamma_cs   = if (i == 1) rev_att_fe_comp_res$p_cs  else NA_real_,
      gamma_gfe    = rev_att_fe_comp_res$gamma_gfe[[lbl]],
      se_gamma_gfe = rev_att_fe_comp_res$se_gfe[[lbl]],
      p_gamma_gfe  = if (i == 1) rev_att_fe_comp_res$p_gfe else NA_real_,
      gamma_ife    = rev_att_fe_comp_res$gamma_ife[[lbl]],
      se_gamma_ife = rev_att_fe_comp_res$se_ife[[lbl]],
      p_gamma_ife  = if (i == 1) rev_att_fe_comp_res$p_ife else NA_real_,
      n            = rev_att_fe_comp_res$n[[lbl]],
      individuals  = rev_att_fe_comp_res$individuals[[lbl]],
      stringsAsFactors = FALSE
    )
    rev_att_fe_comp = rbind(rev_att_fe_comp, new_row)
  }

  # Country FE comparison
  rev_att_fe_comp_cfe_res = conduct_rev_att_fe_comp_cfe(split, split_labels, data = df_for_split,
                                                         struct_params = struct_params)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    new_row = data.frame(
      label        = lbl,
      split        = split,
      is_first     = (i == 1),
      gamma_cs     = rev_att_fe_comp_cfe_res$gamma_cs[[lbl]],
      se_gamma_cs  = rev_att_fe_comp_cfe_res$se_cs[[lbl]],
      p_gamma_cs   = if (i == 1) rev_att_fe_comp_cfe_res$p_cs  else NA_real_,
      gamma_gfe    = rev_att_fe_comp_cfe_res$gamma_gfe[[lbl]],
      se_gamma_gfe = rev_att_fe_comp_cfe_res$se_gfe[[lbl]],
      p_gamma_gfe  = if (i == 1) rev_att_fe_comp_cfe_res$p_gfe else NA_real_,
      gamma_ife    = rev_att_fe_comp_cfe_res$gamma_ife[[lbl]],
      se_gamma_ife = rev_att_fe_comp_cfe_res$se_ife[[lbl]],
      p_gamma_ife  = if (i == 1) rev_att_fe_comp_cfe_res$p_ife else NA_real_,
      n            = rev_att_fe_comp_cfe_res$n[[lbl]],
      individuals  = rev_att_fe_comp_cfe_res$individuals[[lbl]],
      stringsAsFactors = FALSE
    )
    rev_att_fe_comp_cfe = rbind(rev_att_fe_comp_cfe, new_row)
  }


  #### Self-assessed attention (estimator-agnostic, uses waves 44/56/68) ####
  self_rep_att_res <- conduct_self_rep_att(split, split_labels, data = df_for_split, top_by_ind = top_by_ind)
  for (lbl in split_labels) {
    is_ref  <- (lbl == split_labels[1])
    new_row <- data.frame(
      label    = lbl,
      split    = split,
      is_first = (lbl == split_labels[1]),
      is_ref   = is_ref,
      beta     = if (!is_ref) self_rep_att_res$betas[[lbl]]   else NA_real_,
      se_beta  = if (!is_ref) self_rep_att_res$ses[[lbl]]     else NA_real_,
      ame_1    = if (!is_ref) self_rep_att_res$ames[[lbl]][1] else NA_real_,
      ame_2    = if (!is_ref) self_rep_att_res$ames[[lbl]][2] else NA_real_,
      ame_3    = if (!is_ref) self_rep_att_res$ames[[lbl]][3] else NA_real_,
      ame_4    = if (!is_ref) self_rep_att_res$ames[[lbl]][4] else NA_real_,
      ame_5    = if (!is_ref) self_rep_att_res$ames[[lbl]][5] else NA_real_,
      n        = self_rep_att_res$n[[lbl]],
      stringsAsFactors = FALSE
    )
    self_rep_att <- rbind(self_rep_att, new_row)
  }
}


#### 5y-intercept robustness: full pre-filter AH sample ####
{
  df_full <- df_fd_demog  # full AH sample before the n_ah >= 3 filter and 18-obs cap

  for (split_5y in splits) {
    split_var_5y    <- paste0(split_5y, "_var")
    split_labels_5y <- unname(all_var_labels[[split_var_5y]])
    cov_vars_5y     <- setdiff(c("gender_var", "age_var", "quint_var", "educ_var"), split_var_5y)

    df_wb_ind_5y <- df_full %>%
      arrange(a0010, a0030) %>%
      group_by(a0010) %>%
      slice(1L) %>%
      ungroup() %>%
      select(a0010, all_of(c(split_var_5y, cov_vars_5y)))
    df_wb_ind_5y$bin <- apply(df_wb_ind_5y[, cov_vars_5y, drop = FALSE], 1, paste, collapse = "|")

    df_wb_ind_5y <- df_wb_ind_5y %>%
      group_by(bin, !!sym(split_var_5y)) %>%
      mutate(n_grp = n()) %>%
      group_by(bin) %>%
      mutate(
        full_support = n_distinct(!!sym(split_var_5y)) == length(split_labels_5y),
        sum_n        = sum(n_grp)
      ) %>%
      ungroup() %>%
      mutate(wb_wgt = if_else(full_support, sum_n / (n_grp * length(split_labels_5y)), NA_real_)) %>%
      select(a0010, wb_wgt)

    df_for_split_5y     <- df_full %>% left_join(df_wb_ind_5y, by = "a0010")
    rm(df_wb_ind_5y)

    rev_att_5y_full_res <- conduct_rev_att_5y(split_5y, split_labels_5y, data = df_for_split_5y)
    rm(df_for_split_5y)

    for (i in seq_along(split_labels_5y)) {
      lbl <- split_labels_5y[i]
      idx <- which(rev_att_5y$split == split_5y & rev_att_5y$label == lbl)
      rev_att_5y$gamma_5y_full[idx]       <- rev_att_5y_full_res$gamma[[lbl]]
      rev_att_5y$se_5y_full[idx]          <- rev_att_5y_full_res$se[[lbl]]
      rev_att_5y$p_5y_full[idx]           <- if (i == 1) rev_att_5y_full_res$p else NA_real_
      rev_att_5y$n_5y_full[idx]           <- rev_att_5y_full_res$n[[lbl]]
      rev_att_5y$individuals_5y_full[idx] <- rev_att_5y_full_res$individuals[[lbl]]
    }
  }
  rm(df_full)
}


#### Save results in .tex Tables ####

make_rev_att_tex_table(
  rev_att,
  min_obs = 3L,
  file    = file.path(base_output_path, "revealed_attention.tex")
)

make_moment_ident_tex_table(
  moment_ident,
  rev_att,
  file = file.path(base_output_path, "descriptive_stat_for_estimation.tex")
)

make_self_rep_att_tex_table(
  self_rep_att,
  min_obs = 3L,
  file    = file.path(base_output_path, "self_reported_attention.tex")
)

make_rev_att_fe_comp_tex_table(
  rev_att_fe_comp,
  min_obs = 3L,
  file    = file.path(base_output_path, "fe_comparison.tex")
)

make_rev_att_fe_comp_tex_table(
  rev_att_fe_comp_cfe,
  caption    = "Revealed Attention: Fixed Effects Comparison, Controlling for Country Fixed Effects",
  label      = "fe_comparison_cfe",
  min_obs    = 3L,
  country_fe = TRUE,
  file       = file.path(base_output_path, "fe_comparison_cfe.tex")
)

make_dropped_bins_tex_table(
  dropped_bins_list,
  file = file.path(base_output_path, "dropped_bins.tex")
)

make_rev_att_5y_tex_table(
  rev_att_5y,
  min_obs = 3L,
  file    = file.path(base_output_path, "intercept_5y_robustness.tex")
)

make_rev_att_tenure_tex_table(
  rev_att_tenure,
  min_obs = 3L,
  file    = file.path(base_output_path, "revealed_attention_tenure.tex")
)

make_rev_att_9lag_tex_table(
  rev_att_9lag,
  file = file.path(base_output_path, "att_9lag_robustness.tex")
)





# ── E_{t-9} instrument diagnostics ────────────────────────────────────────────

df_diag <- df_ah
df_9    <- df_diag[!is.na(df_diag$E_tm9), ]

cat("Full sample n:   ", nrow(df_diag), "\n")
cat("E_tm9 sample n:  ", nrow(df_9), "\n\n")

# ── 1. First-stage comparison (on common sample) ──────────────────────────────

fs_e6 <- feols(d_E_tm3 ~ 0 + E_tm6, data = df_9, cluster = ~a0010)
fs_e9 <- feols(d_E_tm3 ~ 0 + E_tm9, data = df_9, cluster = ~a0010)

f_from_t <- function(m, var) (coef(m)[var] / se(m)[var])^2

cat("First-stage coefficients (common sample):\n")
cat(sprintf("  E_tm6: %.4f   F = %.0f\n", coef(fs_e6)["E_tm6"], f_from_t(fs_e6, "E_tm6")))
cat(sprintf("  E_tm9: %.4f   F = %.0f\n\n", coef(fs_e9)["E_tm9"], f_from_t(fs_e9, "E_tm9")))

# ── 2. Second-stage ───────────────────────────────────────────────────────────

gamma_from <- function(m) {
  c1 <- as.numeric(coef(m)["fit_d_E_tm3"])
  c2 <- as.numeric(coef(m)["d_infl_tm1"])
  V  <- vcov(m)[c("fit_d_E_tm3", "d_infl_tm1"), c("fit_d_E_tm3", "d_infl_tm1")]
  g  <- c2 / (c1 + c2)
  gr <- c(-c2 / (c1 + c2)^2, c1 / (c1 + c2)^2)
  se <- sqrt(as.numeric(t(gr) %*% V %*% gr))
  c(c1 = c1, c2 = c2, gamma = g, se = se)
}

iv_e6_full   <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                      data = df_diag, cluster = ~a0010, warn = FALSE, notes = FALSE)
iv_e6_common <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                      data = df_9,    cluster = ~a0010, warn = FALSE, notes = FALSE)
iv_e9        <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
                      data = df_9,    cluster = ~a0010, warn = FALSE, notes = FALSE)

r_e6f <- gamma_from(iv_e6_full)
r_e6c <- gamma_from(iv_e6_common)
r_e9  <- gamma_from(iv_e9)

cat("Second-stage results:\n")
cat(sprintf("  %-30s  c1=%6.3f  c2=%6.3f  gamma=%5.3f  se=%5.3f\n",
            "E_tm6 IV (full sample)",   r_e6f["c1"], r_e6f["c2"], r_e6f["gamma"], r_e6f["se"]))
cat(sprintf("  %-30s  c1=%6.3f  c2=%6.3f  gamma=%5.3f  se=%5.3f\n",
            "E_tm6 IV (common sample)", r_e6c["c1"], r_e6c["c2"], r_e6c["gamma"], r_e6c["se"]))
cat(sprintf("  %-30s  c1=%6.3f  c2=%6.3f  gamma=%5.3f  se=%5.3f\n\n",
            "E_tm9 IV (common sample)", r_e9["c1"],  r_e9["c2"],  r_e9["gamma"],  r_e9["se"]))

# ── 3. Implied monthly persistence ────────────────────────────────────────────

cat(sprintf("Implied rho = c1^(1/3): %.3f\n\n", r_e9["c1"]^(1/3)))

# ── 4. Summary ────────────────────────────────────────────────────────────────

cat("Sample composition check:\n")
cat(sprintf("  E_tm6 IV full sample:    gamma = %.3f\n", r_e6f["gamma"]))
cat(sprintf("  E_tm6 IV common sample:  gamma = %.3f  (discrepancy = %.4f)\n",
            r_e6c["gamma"], abs(r_e6f["gamma"] - r_e6c["gamma"])))
cat(sprintf("  E_tm9 IV common sample:  gamma = %.3f  (gap vs E_tm6 = %.3f)\n",
            r_e9["gamma"], r_e6c["gamma"] - r_e9["gamma"]))
