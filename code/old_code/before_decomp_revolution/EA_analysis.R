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
    country_var = as.numeric(factor(a0020))
  ) %>%
  rename(
    quint_var = b7040_quintile,
    exp_infl_1y_pf = c1120, # from wave 1 onward
    exp_infl_3y_pf = c1220, # from wave 1 onward
    exp_infl_5y_pf = e2020  # from wave 32 onward
  ) %>%
  select(
    a0010, a0020, a0030, wgt, age_var, quint_var, country_var,
    exp_infl_1y_pf, exp_infl_3y_pf, exp_infl_5y_pf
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

rev_att_fe_comp = data.frame(
  label=character(), split=character(), is_first=logical(),
  gamma_cs_ols=numeric(), se_cs_ols=numeric(), p_cs_ols=numeric(),
  gamma_cs_iv=numeric(),  se_cs_iv=numeric(),  p_cs_iv=numeric(),
  gamma_gfe_ols=numeric(), se_gfe_ols=numeric(), p_gfe_ols=numeric(),
  gamma_gfe_iv=numeric(),  se_gfe_iv=numeric(),  p_gfe_iv=numeric(),
  gamma_ife_iv6=numeric(), se_ife_iv6=numeric(), p_ife_iv6=numeric(),
  gamma_ife_iv=numeric(),  se_ife_iv=numeric(),  p_ife_iv=numeric(),
  n=numeric(), individuals=numeric(),
  c1_ife_iv=numeric(), se_c1_ife_iv=numeric(),
  c2_ife_iv=numeric(), se_c2_ife_iv=numeric(),
  rho_ife_iv=numeric(), se_rho_ife_iv=numeric(), p_rho_ife_iv=numeric(),
  implied_cost=numeric(), se_implied_cost=numeric(), p_cost_ife_iv=numeric(),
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
  c1_const=numeric(), se_c1_const=numeric(),
  c2_const=numeric(), se_c2_const=numeric(),
  gamma_const=numeric(), se_gamma_const=numeric(), p_gamma_const=numeric(),
  FS_F_const=numeric(),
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



#### Population-level estimates (no split, no weighting) ####
# All six estimators use the same sample: obs with valid E_tm9 (strictest requirement).
{
  df_pop <- df[!is.na(df$E_tm9), ]

  # IFE IV: AH IV with E_tm9 instrument
  ab_iv_pop <- feols(
    d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
    data    = df_pop,
    cluster = ~a0010
  )
  c1_pop        <- coef(ab_iv_pop)["fit_d_E_tm3"]
  c2_pop        <- coef(ab_iv_pop)["d_infl_tm1"]
  gamma_ife_iv_pop <- as.numeric(c2_pop / (c1_pop + c2_pop))
  V_ife_iv_pop  <- vcov(ab_iv_pop)[c("fit_d_E_tm3", "d_infl_tm1"),
                                    c("fit_d_E_tm3", "d_infl_tm1")]
  grad_ife_iv   <- c(-c2_pop / (c1_pop + c2_pop)^2, c1_pop / (c1_pop + c2_pop)^2)
  names(grad_ife_iv) <- c("fit_d_E_tm3", "d_infl_tm1")
  se_ife_iv_pop <- as.numeric(sqrt(t(grad_ife_iv) %*% V_ife_iv_pop %*% grad_ife_iv))

  # IFE IV (E_tm6): classic AH, ME-biased population estimate
  ab_iv6_pop    <- feols(d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
                         data = df_pop, cluster = ~a0010, warn = FALSE, notes = FALSE)
  c1_iv6_pop    <- coef(ab_iv6_pop)["fit_d_E_tm3"]
  c2_iv6_pop    <- coef(ab_iv6_pop)["d_infl_tm1"]
  gamma_ife_iv6_pop <- as.numeric(c2_iv6_pop / (c1_iv6_pop + c2_iv6_pop))
  V_ife_iv6_pop <- vcov(ab_iv6_pop)[c("fit_d_E_tm3", "d_infl_tm1"),
                                     c("fit_d_E_tm3", "d_infl_tm1")]
  grad_ife_iv6  <- c(-c2_iv6_pop / (c1_iv6_pop + c2_iv6_pop)^2,
                      c1_iv6_pop / (c1_iv6_pop + c2_iv6_pop)^2)
  names(grad_ife_iv6) <- c("fit_d_E_tm3", "d_infl_tm1")
  se_ife_iv6_pop <- as.numeric(sqrt(t(grad_ife_iv6) %*% V_ife_iv6_pop %*% grad_ife_iv6))

  # CS IV: levels IV, E_tm3 instrumented by E_tm6 (same df_pop sample)
  m_cs_iv_pop    <- feols(E_t ~ infl_tm1 | E_tm3 ~ E_tm6, data = df_pop,
                           cluster = ~a0010, warn = FALSE, notes = FALSE)
  a_cs_iv_pop    <- coef(m_cs_iv_pop)["fit_E_tm3"]
  b_cs_iv_pop    <- coef(m_cs_iv_pop)["infl_tm1"]
  denom_cs_iv    <- a_cs_iv_pop + b_cs_iv_pop
  gamma_cs_iv_pop <- as.numeric(b_cs_iv_pop / denom_cs_iv)
  V_cs_iv_pop    <- vcov(m_cs_iv_pop)[c("fit_E_tm3", "infl_tm1"), c("fit_E_tm3", "infl_tm1")]
  grad_cs_iv     <- c(-b_cs_iv_pop / denom_cs_iv^2, a_cs_iv_pop / denom_cs_iv^2)
  names(grad_cs_iv) <- c("fit_E_tm3", "infl_tm1")
  se_cs_iv_pop   <- sqrt(as.numeric(t(grad_cs_iv) %*% V_cs_iv_pop %*% grad_cs_iv))

  # CS OLS: levels OLS (same df_pop sample)
  m_cs_ols_pop    <- feols(E_t ~ infl_tm1 + E_tm3, data = df_pop,
                            cluster = ~a0010, warn = FALSE, notes = FALSE)
  a_cs_ols_pop    <- coef(m_cs_ols_pop)["E_tm3"]
  b_cs_ols_pop    <- coef(m_cs_ols_pop)["infl_tm1"]
  denom_cs_ols    <- a_cs_ols_pop + b_cs_ols_pop
  gamma_cs_ols_pop <- as.numeric(b_cs_ols_pop / denom_cs_ols)
  V_cs_ols_pop    <- vcov(m_cs_ols_pop)[c("E_tm3", "infl_tm1"), c("E_tm3", "infl_tm1")]
  grad_cs_ols     <- c(-b_cs_ols_pop / denom_cs_ols^2, a_cs_ols_pop / denom_cs_ols^2)
  names(grad_cs_ols) <- c("E_tm3", "infl_tm1")
  se_cs_ols_pop   <- sqrt(as.numeric(t(grad_cs_ols) %*% V_cs_ols_pop %*% grad_cs_ols))

  rev_att_fe_comp <- rbind(rev_att_fe_comp, data.frame(
    label         = "combined",
    split         = "population",
    is_first      = TRUE,
    gamma_cs_ols  = gamma_cs_ols_pop,
    se_cs_ols     = se_cs_ols_pop,
    p_cs_ols      = NA_real_,
    gamma_cs_iv   = gamma_cs_iv_pop,
    se_cs_iv      = se_cs_iv_pop,
    p_cs_iv       = NA_real_,
    gamma_gfe_ols = NA_real_,
    se_gfe_ols    = NA_real_,
    p_gfe_ols     = NA_real_,
    gamma_gfe_iv  = NA_real_,
    se_gfe_iv     = NA_real_,
    p_gfe_iv      = NA_real_,
    gamma_ife_iv6 = gamma_ife_iv6_pop,
    se_ife_iv6    = se_ife_iv6_pop,
    p_ife_iv6     = NA_real_,
    gamma_ife_iv  = gamma_ife_iv_pop,
    se_ife_iv     = se_ife_iv_pop,
    p_ife_iv      = NA_real_,
    n             = nrow(df_pop),
    individuals   = n_distinct(df_pop$a0010),
    c1_ife_iv     = as.numeric(c1_pop),
    se_c1_ife_iv  = sqrt(V_ife_iv_pop["fit_d_E_tm3", "fit_d_E_tm3"]),
    c2_ife_iv     = as.numeric(c2_pop),
    se_c2_ife_iv  = sqrt(V_ife_iv_pop["d_infl_tm1",  "d_infl_tm1"]),
    rho_ife_iv    = as.numeric(c1_pop + c2_pop),
    se_rho_ife_iv = sqrt(sum(V_ife_iv_pop)),
    p_rho_ife_iv  = NA_real_,
    implied_cost  = 2 * as.numeric(c1_pop) * as.numeric(c1_pop + c2_pop),
    se_implied_cost = {
      grad_ic <- c(2 * (2*as.numeric(c1_pop) + as.numeric(c2_pop)), 2 * as.numeric(c1_pop))
      as.numeric(sqrt(t(grad_ic) %*% V_ife_iv_pop %*% grad_ic))
    },
    p_cost_ife_iv = NA_real_,
    stringsAsFactors = FALSE
  ))

  # Population CS IV with country FE (for fe_comparison_cfe; uses full df_pop)
  m_cs_cfe_pop     <- feols(E_t ~ infl_tm1 + factor(a0020) | E_tm3 ~ E_tm6, data = df_pop,
                             cluster = ~a0010, warn = FALSE, notes = FALSE)
  a_cs_cfe_pop     <- coef(m_cs_cfe_pop)["fit_E_tm3"]
  b_cs_cfe_pop     <- coef(m_cs_cfe_pop)["infl_tm1"]
  denom_cs_cfe_pop <- a_cs_cfe_pop + b_cs_cfe_pop
  gamma_cs_cfe_pop <- as.numeric(b_cs_cfe_pop / denom_cs_cfe_pop)
  V_cs_cfe_pop     <- vcov(m_cs_cfe_pop)[c("fit_E_tm3", "infl_tm1"), c("fit_E_tm3", "infl_tm1")]
  grad_cs_cfe      <- c(-b_cs_cfe_pop / denom_cs_cfe_pop^2, a_cs_cfe_pop / denom_cs_cfe_pop^2)
  names(grad_cs_cfe) <- c("fit_E_tm3", "infl_tm1")
  se_cs_cfe_pop    <- sqrt(as.numeric(t(grad_cs_cfe) %*% V_cs_cfe_pop %*% grad_cs_cfe))

  rev_att_fe_comp_cfe <- rbind(rev_att_fe_comp_cfe, data.frame(
    label        = "combined",
    split        = "population",
    is_first     = TRUE,
    gamma_cs     = gamma_cs_cfe_pop,
    se_gamma_cs  = se_cs_cfe_pop,
    p_gamma_cs   = NA_real_,
    gamma_gfe    = NA_real_,
    se_gamma_gfe = NA_real_,
    p_gamma_gfe  = NA_real_,
    gamma_ife    = gamma_ife_iv_pop,
    se_gamma_ife = se_ife_iv_pop,
    p_gamma_ife  = NA_real_,
    n            = nrow(df_pop),
    individuals  = n_distinct(df_pop$a0010),
    stringsAsFactors = FALSE
  ))

  rm(df_pop,
     ab_iv_pop, c1_pop, c2_pop, V_ife_iv_pop, grad_ife_iv, gamma_ife_iv_pop, se_ife_iv_pop,
     ab_iv6_pop, c1_iv6_pop, c2_iv6_pop, V_ife_iv6_pop, grad_ife_iv6, gamma_ife_iv6_pop, se_ife_iv6_pop,
     m_cs_iv_pop, a_cs_iv_pop, b_cs_iv_pop, denom_cs_iv, gamma_cs_iv_pop, V_cs_iv_pop, grad_cs_iv, se_cs_iv_pop,
     m_cs_ols_pop, a_cs_ols_pop, b_cs_ols_pop, denom_cs_ols, gamma_cs_ols_pop, V_cs_ols_pop, grad_cs_ols, se_cs_ols_pop,
     m_cs_cfe_pop, a_cs_cfe_pop, b_cs_cfe_pop, denom_cs_cfe_pop,
     gamma_cs_cfe_pop, V_cs_cfe_pop, grad_cs_cfe, se_cs_cfe_pop)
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

  #### Revealed attention (unified: CS/GFE/IFE × OLS/IV on common sample) ####
  rev_att_fe_comp_res = conduct_rev_att_fe_comp(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    nm1_g <- paste0("fit_d_E_tm3_iiv_", lbl)
    nm2_g <- paste0("d_infl_tm1_iiv_",  lbl)
    c1_g  <- as.numeric(rev_att_fe_comp_res$beta_ife_iv[nm1_g])
    c2_g  <- as.numeric(rev_att_fe_comp_res$beta_ife_iv[nm2_g])
    V_g   <- rev_att_fe_comp_res$V_ife_iv[c(nm1_g, nm2_g), c(nm1_g, nm2_g)]
    rho_g <- c1_g + c2_g
    new_row = data.frame(
      label         = lbl,
      split         = split,
      is_first      = (i == 1),
      gamma_cs_ols  = rev_att_fe_comp_res$gamma_cs_ols[[lbl]],
      se_cs_ols     = rev_att_fe_comp_res$se_cs_ols[[lbl]],
      p_cs_ols      = if (i == 1) rev_att_fe_comp_res$p_cs_ols  else NA_real_,
      gamma_cs_iv   = rev_att_fe_comp_res$gamma_cs_iv[[lbl]],
      se_cs_iv      = rev_att_fe_comp_res$se_cs_iv[[lbl]],
      p_cs_iv       = if (i == 1) rev_att_fe_comp_res$p_cs_iv   else NA_real_,
      gamma_gfe_ols = rev_att_fe_comp_res$gamma_gfe_ols[[lbl]],
      se_gfe_ols    = rev_att_fe_comp_res$se_gfe_ols[[lbl]],
      p_gfe_ols     = if (i == 1) rev_att_fe_comp_res$p_gfe_ols else NA_real_,
      gamma_gfe_iv  = rev_att_fe_comp_res$gamma_gfe_iv[[lbl]],
      se_gfe_iv     = rev_att_fe_comp_res$se_gfe_iv[[lbl]],
      p_gfe_iv      = if (i == 1) rev_att_fe_comp_res$p_gfe_iv  else NA_real_,
      gamma_ife_iv6 = rev_att_fe_comp_res$gamma_ife_iv6[[lbl]],
      se_ife_iv6    = rev_att_fe_comp_res$se_ife_iv6[[lbl]],
      p_ife_iv6     = if (i == 1) rev_att_fe_comp_res$p_ife_iv6 else NA_real_,
      gamma_ife_iv  = rev_att_fe_comp_res$gamma_ife_iv[[lbl]],
      se_ife_iv     = rev_att_fe_comp_res$se_ife_iv[[lbl]],
      p_ife_iv      = if (i == 1) rev_att_fe_comp_res$p_ife_iv  else NA_real_,
      n             = rev_att_fe_comp_res$n[[lbl]],
      individuals   = rev_att_fe_comp_res$individuals[[lbl]],
      c1_ife_iv     = c1_g,
      se_c1_ife_iv  = sqrt(V_g[1, 1]),
      c2_ife_iv     = c2_g,
      se_c2_ife_iv  = sqrt(V_g[2, 2]),
      rho_ife_iv    = rho_g,
      se_rho_ife_iv = sqrt(sum(V_g)),
      p_rho_ife_iv  = if (i == 1) rev_att_fe_comp_res$p_rho_ife_iv  else NA_real_,
      implied_cost  = 2 * c1_g * rho_g,
      se_implied_cost = {
        grad_ic <- c(2 * (2*c1_g + c2_g), 2 * c1_g)
        as.numeric(sqrt(t(grad_ic) %*% V_g %*% grad_ic))
      },
      p_cost_ife_iv = if (i == 1) rev_att_fe_comp_res$p_cost_ife_iv else NA_real_,
      stringsAsFactors = FALSE
    )
    rev_att_fe_comp = rbind(rev_att_fe_comp, new_row)
  }

  #### Tenure robustness ####
  rev_att_tenure_res = conduct_rev_att_tenure(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl = split_labels[i]
    new_row = data.frame(
      label            = lbl,
      split            = split,
      is_first         = (i == 1),
      c1_const         = as.numeric(rev_att_tenure_res[paste0("c1_",    lbl), "const"]),
      se_c1_const      = as.numeric(rev_att_tenure_res[paste0("se_c1_", lbl), "const"]),
      c2_const         = as.numeric(rev_att_tenure_res[paste0("c2_",    lbl), "const"]),
      se_c2_const      = as.numeric(rev_att_tenure_res[paste0("se_c2_", lbl), "const"]),
      gamma_const      = as.numeric(rev_att_tenure_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
      se_gamma_const   = as.numeric(rev_att_tenure_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
      p_gamma_const    = if (i == 1) as.numeric(rev_att_tenure_res["p: all $\\gamma$ equal", "const"]) else NA_real_,
      FS_F_const       = as.numeric(rev_att_tenure_res[paste0("FS_F_", lbl), "const"]),
      n                = as.numeric(rev_att_tenure_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
      individuals      = as.numeric(rev_att_tenure_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
      stringsAsFactors = FALSE
    )
    rev_att_tenure = rbind(rev_att_tenure, new_row)
  }

  # 5y-intercept robustness — IFE baseline comes from the unified fe_comp result
  rev_att_5y_fe_res <- conduct_rev_att_5y(split, split_labels, data = df_for_split)
  for (i in seq_along(split_labels)) {
    lbl     <- split_labels[i]
    new_row <- data.frame(
      label               = lbl,
      split               = split,
      is_first            = (i == 1),
      gamma_ife           = rev_att_fe_comp_res$gamma_ife_iv[[lbl]],
      se_ife              = rev_att_fe_comp_res$se_ife_iv[[lbl]],
      p_ife               = if (i == 1) rev_att_fe_comp_res$p_ife_iv else NA_real_,
      gamma_5y_fe         = rev_att_5y_fe_res$gamma[[lbl]],
      se_5y_fe            = rev_att_5y_fe_res$se[[lbl]],
      p_5y_fe             = if (i == 1) rev_att_5y_fe_res$p else NA_real_,
      gamma_5y_full       = NA_real_,
      se_5y_full          = NA_real_,
      p_5y_full           = NA_real_,
      n_ife               = rev_att_fe_comp_res$n[[lbl]],
      individuals_ife     = rev_att_fe_comp_res$individuals[[lbl]],
      n_5y_fe             = rev_att_5y_fe_res$n[[lbl]],
      individuals_5y_fe   = rev_att_5y_fe_res$individuals[[lbl]],
      n_5y_full           = NA_real_,
      individuals_5y_full = NA_real_,
      stringsAsFactors    = FALSE
    )
    rev_att_5y <- rbind(rev_att_5y, new_row)
  }

  # Country FE comparison
  rev_att_fe_comp_cfe_res = conduct_rev_att_fe_comp_cfe(split, split_labels, data = df_for_split)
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

make_revealed_attention_tex_table(
  rev_att_fe_comp,
  min_obs = 3L,
  file    = file.path(base_output_path, "revealed_attention.tex")
)

make_rev_att_fe_comp_tex_table(
  rev_att_fe_comp,
  min_obs = 3L,
  file    = file.path(base_output_path, "fe_comp_revealed_attention.tex")
)

make_rev_att_me_tex_table(
  rev_att_fe_comp,
  min_obs = 3L,
  file    = file.path(base_output_path, "fe_comp_revealed_attention_me.tex")
)

make_self_rep_att_tex_table(
  self_rep_att,
  min_obs = 3L,
  file    = file.path(base_output_path, "self_reported_attention.tex")
)

# fe_comparison_cfe still uses the old 3-column structure — needs its own table function
# make_rev_att_fe_comp_tex_table(
#   rev_att_fe_comp_cfe,
#   caption    = "Revealed Attention: Fixed Effects Comparison, Controlling for Country Fixed Effects",
#   label      = "fe_comparison_cfe",
#   min_obs    = 3L,
#   file       = file.path(base_output_path, "fe_comparison_cfe.tex")
# )

# make_dropped_bins_tex_table(
#   dropped_bins_list,
#   file = file.path(base_output_path, "dropped_bins.tex")
# )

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

