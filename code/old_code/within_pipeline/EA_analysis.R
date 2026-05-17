
input_data_path      <- paste0(my_dir, "/input_data/ECB CES")
base_output_path     <- paste0(my_dir, "/output")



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
    exp_infl_5y_pf = e2020 # from wave 32 onward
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
    tenure = row_number(), # Tenure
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
      cbind(
        b5020 == 1,
        b5030 == 3,
        b5040 == 2,
        b5050 == 2
      ),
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
  select(
    a0010, a0030, self_assessed_att
  )


#### Load CPI Date ####
cpi_data <- read.csv(file.path(input_data_path, "prc_hicp_minr_page_linear_2_0.csv"))

cpi_data <- cpi_data %>%
  rename(a0020 := "geo",
         cpi := "OBS_VALUE") %>%
  group_by(a0020) %>%
  mutate(date = ym(TIME_PERIOD)) %>%
  arrange(date) %>%
  group_modify(~{

    df = .x

    ts_obj = ts(
      df$cpi,
      frequency = 12,
      start = c(year(min(df$date)), month(min(df$date)))
    )

    df$cpi_sa = as.numeric(final(seas(ts_obj)))

    df
  }) %>%
  mutate(
    a0030 = interval(lubridate::ym("2020-01"), date) %/% months(1) + 1,
    
    infl_t = (cpi_sa - dplyr::lag(cpi_sa, 3L))/dplyr::lag(cpi_sa, 3L) * 100, # qoq inflation
    infl_tm1 = dplyr::lag(infl_t, 1L), NA_real_,
  ) %>%
  ungroup() %>%
  filter(a0030 >= 1) %>%
  select(a0020, a0030, infl_t, infl_tm1) %>%
  arrange(a0020, a0030)



#### combine to one df ####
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
      educ_var == 2L, 1L,          # education: higher secondary (code 2) → secondary education (code 1),
      ifelse(educ_var == 3L, 2L,   # recode higher education from 3 → 2 to keep codes sequential
             educ_var))
  )

rm(df_udf, top_cb, rec_backg)


#### Prepare Data for Analysis ####
df_1st_filtered <- df_comb %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < winsor_lower | exp_infl_1y_pf > winsor_upper,
      NA_real_,
      exp_infl_1y_pf
    ),

    exp_infl = bring_to_qoq(exp_infl_1y_pf),

    lag_exp_infl = ifelse(
      a0030 - dplyr::lag(a0030, 3) == 3,
      dplyr::lag(exp_infl, 3L),
      NA_real_
    ),

    swing = abs(exp_infl - lag_exp_infl),

    FE_tm1 = infl_tm1 - lag_exp_infl
  ) %>%
  filter(!any(swing > swing_threshold, na.rm = TRUE)) %>%
  ungroup()

non_NA <- complete.cases(
  df_1st_filtered$exp_infl,
  df_1st_filtered$lag_exp_infl,
  df_1st_filtered$gender_var,
  df_1st_filtered$age_var,
  df_1st_filtered$educ_var
)

df_1st_filtered <- df_1st_filtered[non_NA,]

# compute for each individual individually demeaned variables and moments
df_1st_filtered <- df_1st_filtered %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  mutate(
    exp_infl_dm = exp_infl - mean(exp_infl, na.rm=TRUE),
    lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm=TRUE),
    FE_tm1_dm = FE_tm1 - mean(FE_tm1, na.rm=TRUE),
    sigma_tilde_pi_sq = var(lag_exp_infl_dm, na.rm = TRUE),
    sigma_tilde_fe_sq = var(FE_tm1_dm, na.rm = TRUE),
    cov_tilde_pi_tilde_fe = cov(lag_exp_infl_dm, FE_tm1_dm),
    Delta = sigma_tilde_pi_sq * sigma_tilde_fe_sq - cov_tilde_pi_tilde_fe^2
  ) %>%
  ungroup()


######### test lab AB ############

library(fixest)

# Build AH lookup from df_comb directly so E_tm6 only requires wave t-6 to exist
# (not an entire 4-wave block as in df_1st_filtered), fixing the 3-wave offset.
ah_lookup <- df_comb %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < winsor_lower | exp_infl_1y_pf > winsor_upper,
      NA_real_,
      exp_infl_1y_pf
    ),
    exp_infl = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(exp_infl), !is.na(gender_var), !is.na(age_var), !is.na(educ_var)) %>%
  select(a0010, a0030, exp_infl, infl_tm1)

# Rearranged FD equation (see anderson_hsiao.md):
#   Δ₃E_{i,t} = (β₁−β₂)·Δ₃E_{i,t-3}  +  β₂·Δ₃π_{t-1}  +  Δ₃u_{i,t}
#
# Joins on exact wave numbers — gap condition enforced by the join itself:
#   shift +3 → exp_infl/infl_tm1 at t-3   for lag_exp_infl, infl_tm4
#   shift +6 → exp_infl at t-6            for E_tm6 (FD regressor + instrument)

df_fd <- ah_lookup %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 3L,
                            lag_exp_infl = exp_infl, infl_tm4 = infl_tm1),
    by = c("a0010", "a0030" = "a0030_join")
  ) %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 6L, E_tm6 = exp_infl),
    by = c("a0010", "a0030" = "a0030_join")
  ) %>%
  mutate(
    d_E_t      = exp_infl     - lag_exp_infl,  # Δ₃E_{i,t}   [LHS]
    d_E_tm3    = lag_exp_infl - E_tm6,         # Δ₃E_{i,t-3} [endogenous]
    d_infl_tm1 = infl_tm1     - infl_tm4,      # Δ₃π_{t-1}   [exogenous]
    swing      = abs(d_E_t)
  ) %>%
  group_by(a0010) %>%
  filter(!any(swing > swing_threshold, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm6))

cat("AH sample size:", nrow(df_fd), "obs,", n_distinct(df_fd$a0010), "individuals\n")

# d_E_tm3 endogenous (Nickell bias), instrumented by lagged levels E_{t-6} and E_{t-9}
# d_infl_tm1 exogenous (π_{t-1} is already a regressor in the levels equation)
# E_{t-6} alone: exact identification; E_{t-9} adds overidentification
ab_iv <- feols(
  d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm6,
  data    = df_fd,
  cluster = ~a0010
)

summary(ab_iv, stage = 1:2)

# Recover γ: c1 = β₁ − β₂ = ρ(1−γ),  c2 = β₂ = ργ  →  γ = c2 / (c1 + c2)
c1       <- coef(ab_iv)["fit_d_E_tm3"]
c2       <- coef(ab_iv)["d_infl_tm1"]
gamma_ab <- c2 / (c1 + c2)
cat("c1 (β₁−β₂):", round(c1, 3), " c2 (β₂):", round(c2, 3), " gamma:", round(gamma_ab, 3), "\n")


##################################


# Check panel depth
plot_panel_depth(core, df_1st_filtered, base_output_path)

# Attention for different complete total-obs groups
att_by_compl_obs_group(df_1st_filtered, output_path = base_output_path)
att_by_compl_obs_group_ah(df_fd, output_path = base_output_path)

# Attrition by demographic split (robustness check, uses full pre-filter sample)
plot_attrition_by_split(df_1st_filtered, df_comb, base_output_path)



for (min_obs_loop in c(15)) { # c(12, 15, 18, 21)
  is_base          <- min_obs_loop == min_obs_fe
  loop_output_path <- {
    p <- file.path(base_output_path, paste0("min_obs_", min_obs_loop))
    dir.create(p, showWarnings = FALSE)
    p
  }
  df <- df_1st_filtered

  # filter for min obs
  df <- df %>%
    group_by(a0010) %>%
    filter(n() >= min_obs_loop) %>%
    ungroup()
  
  # plot obs per wave decomposed by country
  if (is_base) plot_obs_per_wave(df, loop_output_path)



  #### ANALYSIS ####
  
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
    gamma_const=numeric(), se_gamma_const=numeric(), p_gamma_const=numeric(), p_trend_const=numeric(),
    gamma_true_const=numeric(), se_gamma_true_const=numeric(), p_gamma_true_const=numeric(), p_trend_true_const=numeric(),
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
    gamma_const=numeric(), se_gamma_const=numeric(), p_gamma_const=numeric(), p_trend_const=numeric(),
    gamma_true_const=numeric(), se_gamma_true_const=numeric(), p_gamma_true_const=numeric(), p_trend_true_const=numeric(),
    n=numeric(), individuals=numeric(),
    stringsAsFactors=FALSE
  )
  
  moment_ident = data.frame(
    sigma_tilde_pi_sq=numeric(), sigma_tilde_fe_sq=numeric(), cov_tilde_pi_tilde_fe=numeric(), Delta=numeric(),
    empty_col=numeric(), round_to_0_5=numeric(), round_to_1=numeric(), round_to_2=numeric(), round_to_2_5=numeric(), round_to_5=numeric(), round_to_10=numeric(), round_to_20=numeric(),
    empty_col2=numeric(), hat_sigma_xi_sq=numeric(), hat_sigma_pi_sq=numeric(), hat_sigma_fe_sq=numeric(), hat_c=numeric()
  )

  rev_att_5y = data.frame(
    label=character(), split=character(), is_first=logical(),
    gamma_ife=numeric(), se_ife=numeric(), p_ife=numeric(), p_trend_ife=numeric(),
    gamma_5y_fe=numeric(), se_5y_fe=numeric(), p_5y_fe=numeric(), p_trend_5y_fe=numeric(),
    gamma_5y_full=numeric(), se_5y_full=numeric(), p_5y_full=numeric(), p_trend_5y_full=numeric(),
    n_ife=numeric(), individuals_ife=numeric(),
    n_5y_fe=numeric(), individuals_5y_fe=numeric(),
    n_5y_full=numeric(), individuals_5y_full=numeric(),
    stringsAsFactors=FALSE
  )


  #### Population-level estimate (no split, no weighting) ####
  {
    pop_mom <- df %>%
      distinct(a0010, sigma_tilde_pi_sq, sigma_tilde_fe_sq, cov_tilde_pi_tilde_fe, Delta) %>%
      summarise(
        sigma_tilde_pi_sq     = mean(sigma_tilde_pi_sq,     na.rm = TRUE),
        sigma_tilde_fe_sq     = mean(sigma_tilde_fe_sq,     na.rm = TRUE),
        cov_tilde_pi_tilde_fe = mean(cov_tilde_pi_tilde_fe, na.rm = TRUE),
        Delta                 = mean(Delta,                  na.rm = TRUE)
      )

    pop_hat_xi_sq <- df %>%
      distinct(a0010) %>%
      left_join(select(indiv_rounding, a0010, hat_sigma_xi_sq), by = "a0010") %>%
      summarise(hat_sigma_xi_sq = mean(hat_sigma_xi_sq, na.rm = TRUE)) %>%
      pull(hat_sigma_xi_sq)

    pop_hat_pi_sq <- pop_mom$sigma_tilde_pi_sq     - pop_hat_xi_sq
    pop_hat_fe_sq <- pop_mom$sigma_tilde_fe_sq     - pop_hat_xi_sq
    pop_hat_c     <- pop_mom$cov_tilde_pi_tilde_fe + pop_hat_xi_sq
  
    a_pop <- pop_hat_xi_sq * (pop_hat_fe_sq + pop_hat_c) / pop_mom$Delta
    b_pop <- pop_hat_xi_sq * (pop_hat_pi_sq + pop_hat_c) / pop_mom$Delta
  
    m_pop    <- lm(exp_infl_dm ~ 0 + lag_exp_infl_dm + FE_tm1_dm, data = df)
    beta_pop <- coef(m_pop)
    V_pop    <- vcovCL(m_pop, cluster = ~a0010)
  
    gamma_pop    <- beta_pop["FE_tm1_dm"] / beta_pop["lag_exp_infl_dm"]
    se_gamma_pop <- deltamethod(~x2/x1, beta_pop, V_pop)
  
    gamma_true_pop <- (beta_pop["FE_tm1_dm"] * (1 - a_pop) - b_pop * beta_pop["lag_exp_infl_dm"]) /
                      (beta_pop["lag_exp_infl_dm"] * (1 - b_pop) - a_pop * beta_pop["FE_tm1_dm"])
    se_true_pop    <- deltamethod(
      as.formula(paste0(
        "~(x2*(1-", a_pop, ")-", b_pop, "*x1)/",
        "(x1*(1-", b_pop, ")-", a_pop, "*x2)"
      )),
      beta_pop, V_pop
    )
  
    m_cs_pop    <- lm(exp_infl ~ lag_exp_infl + FE_tm1, data = df)
    beta_cs_pop <- coef(m_cs_pop)
    V_cs_pop    <- vcovCL(m_cs_pop, cluster = ~a0010)
    gamma_cs_pop <- beta_cs_pop["FE_tm1"] / beta_cs_pop["lag_exp_infl"]
    se_cs_pop    <- deltamethod(~x3/x2, beta_cs_pop, V_cs_pop)
  
    rev_att <- rbind(rev_att, data.frame(
      label               = "combined",
      split               = "population",
      is_first            = TRUE,
      gamma_const         = as.numeric(gamma_pop),
      se_gamma_const      = as.numeric(se_gamma_pop),
      p_gamma_const       = NA_real_,
      p_trend_const       = NA_real_,
      gamma_true_const    = as.numeric(gamma_true_pop),
      se_gamma_true_const = as.numeric(se_true_pop),
      p_gamma_true_const  = NA_real_,
      p_trend_true_const  = NA_real_,
      n                   = nrow(df),
      individuals         = length(unique(df$a0010)),
      stringsAsFactors    = FALSE
    ))
  
    rev_att_fe_comp <- rbind(rev_att_fe_comp, data.frame(
      label        = "combined",
      split        = "population",
      is_first     = TRUE,
      gamma_cs     = as.numeric(gamma_cs_pop),
      se_gamma_cs  = as.numeric(se_cs_pop),
      p_gamma_cs   = NA_real_,
      gamma_gfe    = NA_real_,
      se_gamma_gfe = NA_real_,
      p_gamma_gfe  = NA_real_,
      gamma_ife    = as.numeric(gamma_pop),
      se_gamma_ife = as.numeric(se_gamma_pop),
      p_gamma_ife  = NA_real_,
      n            = nrow(df),
      individuals  = length(unique(df$a0010)),
      stringsAsFactors = FALSE
    ))
  
    rm(pop_mom,
       pop_hat_xi_sq, pop_hat_pi_sq, pop_hat_fe_sq, pop_hat_c,
       a_pop, b_pop, m_pop, beta_pop, V_pop,
       gamma_pop, se_gamma_pop, gamma_true_pop, se_true_pop,
       m_cs_pop, beta_cs_pop, V_cs_pop, gamma_cs_pop, se_cs_pop)
  }

  for (split in splits){
    #### Within-bin weights (ceteris paribus reweighting) ####
    split_var <- paste0(split, "_var")
    split_labels <- unname(all_var_labels[[split_var]])
    cov_vars  <- setdiff(c("gender_var", "age_var", "quint_var", "educ_var"), split_var)
  
    df_wb_ind <- df %>%
      arrange(a0010, a0030) %>%
      group_by(a0010) %>%
      slice(1L) %>% # take first obs since properties are made to be constant over all obs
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
      mutate(wb_wgt = if_else(full_support, sum_n / (n_grp*length(split_labels)), NA_real_)) %>%
      mutate(
        Q1  = quantile(wb_wgt, 0.25, na.rm = TRUE),
        Q3  = quantile(wb_wgt, 0.75, na.rm = TRUE),
        IQR = Q3 - Q1,
        lower = Q1 - 3 * IQR,
        upper = Q3 + 3 * IQR
      ) %>%
      group_by(bin) %>%
      mutate(
        has_outlier = any(wb_wgt < lower | wb_wgt > upper, na.rm = TRUE),
        wb_wgt = if_else(has_outlier, NA_real_, wb_wgt)
      ) %>%
      ungroup()
  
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
  
    #### identification of moments via within-person rounding propensities ####
    rounding_by_group <- df_for_split %>%
      filter(!is.na(wb_wgt)) %>%
      group_by(a0010, !!sym(paste0(split, "_var"))) %>%
      summarise(wb_wgt = first(wb_wgt), .groups = "drop") %>%
      left_join(select(indiv_rounding, a0010, corr_0_5, corr_1, corr_2, corr_2_5,
                       corr_5, corr_10, corr_20, hat_sigma_xi_sq), by = "a0010") %>%
      group_by(!!sym(paste0(split, "_var"))) %>%
      summarise(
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
  
    summary_table <- df_for_split %>%
      filter(!is.na(wb_wgt)) %>%
      group_by(a0010, !!sym(paste0(split, "_var"))) %>%
      summarise(
        sigma_tilde_pi_sq     = first(sigma_tilde_pi_sq),
        sigma_tilde_fe_sq     = first(sigma_tilde_fe_sq),
        cov_tilde_pi_tilde_fe = first(cov_tilde_pi_tilde_fe),
        Delta                 = first(Delta),
        wb_wgt                = first(wb_wgt),
        .groups = "drop"
      ) %>%
      group_by(!!sym(paste0(split, "_var"))) %>%
      summarise(
        sigma_tilde_pi_sq     = weighted.mean(sigma_tilde_pi_sq,     w = wb_wgt, na.rm = TRUE),
        sigma_tilde_fe_sq     = weighted.mean(sigma_tilde_fe_sq,     w = wb_wgt, na.rm = TRUE),
        cov_tilde_pi_tilde_fe = weighted.mean(cov_tilde_pi_tilde_fe, w = wb_wgt, na.rm = TRUE),
        Delta                 = weighted.mean(Delta,                 w = wb_wgt, na.rm = TRUE),
        empty_col             = NA,
        .groups = "drop"
      ) %>%
      left_join(rounding_by_group, by = paste0(split, "_var")) %>%
      mutate(
        empty_col2      = NA_real_,
        hat_sigma_pi_sq = sigma_tilde_pi_sq - hat_sigma_xi_sq,
        hat_sigma_fe_sq = sigma_tilde_fe_sq - hat_sigma_xi_sq,
        hat_c           = cov_tilde_pi_tilde_fe + hat_sigma_xi_sq
      ) %>%
      select(sigma_tilde_pi_sq, sigma_tilde_fe_sq, cov_tilde_pi_tilde_fe, Delta,
             empty_col, corr_0_5, corr_1, corr_2, corr_2_5, corr_5, corr_10, corr_20,
             empty_col2, hat_sigma_xi_sq, hat_sigma_pi_sq, hat_sigma_fe_sq, hat_c) %>%
      as.data.frame()
  
    rownames(summary_table) <- split_labels
  
    moment_ident = rbind(moment_ident, round(summary_table, 2))
  
    struct_params <- setNames(
      lapply(split_labels, function(lbl) {
        xi  <- summary_table[[lbl, "hat_sigma_xi_sq"]]
        fe  <- summary_table[[lbl, "hat_sigma_fe_sq"]]
        pi_ <- summary_table[[lbl, "hat_sigma_pi_sq"]]
        c_  <- summary_table[[lbl, "hat_c"]]
        D   <- summary_table[[lbl, "Delta"]]
        list(
          a = xi * (fe + c_) / D,
          b = xi * (pi_ + c_) / D
        )
      }),
      split_labels
    )
  
    #### revealed attention estimates ####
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
        p_gamma_const       = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal",         "const"]) else NA_real_,
        p_trend_const       = if (i == 1) as.numeric(rev_att_res["p: linear trend $\\gamma$",     "const"]) else NA_real_,
  
        gamma_true_const    = as.numeric(rev_att_res[paste0("$\\gamma^*_\\text{", lbl, "}$"), "const"]),
        se_gamma_true_const = as.numeric(rev_att_res[paste0("se_$\\gamma^*_\\text{", lbl, "}$"), "const"]),
        p_gamma_true_const  = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma^*$ equal",       "const"]) else NA_real_,
        p_trend_true_const  = if (i == 1) as.numeric(rev_att_res["p: linear trend $\\gamma^*$",   "const"]) else NA_real_,
  
        n                   = as.numeric(rev_att_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
        individuals         = as.numeric(rev_att_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
        stringsAsFactors = FALSE
      )
      rev_att = rbind(rev_att, new_row)
    }

    # 5y-intercept robustness — FE sample (same obs and weights as baseline IFE)
    rev_att_5y_fe_res <- conduct_rev_att_5y(split, split_labels, data = df_for_split)
    for (i in seq_along(split_labels)) {
      lbl     <- split_labels[i]
      new_row <- data.frame(
        label               = lbl,
        split               = split,
        is_first            = (i == 1),
        gamma_ife           = as.numeric(rev_att_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
        se_ife              = as.numeric(rev_att_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
        p_ife               = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal",     "const"]) else NA_real_,
        p_trend_ife         = if (i == 1) as.numeric(rev_att_res["p: linear trend $\\gamma$", "const"]) else NA_real_,
        gamma_5y_fe         = rev_att_5y_fe_res$gamma[[lbl]],
        se_5y_fe            = rev_att_5y_fe_res$se[[lbl]],
        p_5y_fe             = if (i == 1) rev_att_5y_fe_res$p       else NA_real_,
        p_trend_5y_fe       = if (i == 1) rev_att_5y_fe_res$p_trend else NA_real_,
        gamma_5y_full       = NA_real_,
        se_5y_full          = NA_real_,
        p_5y_full           = NA_real_,
        p_trend_5y_full     = NA_real_,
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


    if (is_base) {
      # robustness tenure fixed effects
      rev_att_tenure_res <- conduct_rev_att_tenure(split, split_labels,
                                                   data = df_for_split,
                                                   struct_params = struct_params)
      for (i in seq_along(split_labels)) {
        lbl     <- split_labels[i]
        new_row <- data.frame(
          label               = lbl,
          split               = split,
          is_first            = (i == 1),
          gamma_const         = as.numeric(rev_att_tenure_res[paste0("$\\gamma_\\text{", lbl, "}$"), "const"]),
          se_gamma_const      = as.numeric(rev_att_tenure_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "const"]),
          p_gamma_const       = if (i == 1) as.numeric(rev_att_tenure_res["p: all $\\gamma$ equal",      "const"]) else NA_real_,
          p_trend_const       = if (i == 1) as.numeric(rev_att_tenure_res["p: linear trend $\\gamma$",   "const"]) else NA_real_,
          gamma_true_const    = as.numeric(rev_att_tenure_res[paste0("$\\gamma^*_\\text{", lbl, "}$"), "const"]),
          se_gamma_true_const = as.numeric(rev_att_tenure_res[paste0("se_$\\gamma^*_\\text{", lbl, "}$"), "const"]),
          p_gamma_true_const  = if (i == 1) as.numeric(rev_att_tenure_res["p: all $\\gamma^*$ equal",    "const"]) else NA_real_,
          p_trend_true_const  = if (i == 1) as.numeric(rev_att_tenure_res["p: linear trend $\\gamma^*$", "const"]) else NA_real_,
          n                   = as.numeric(rev_att_tenure_res[paste0("$n_\\text{", lbl, "}$"), "const"]),
          individuals         = as.numeric(rev_att_tenure_res[paste0("$\\text{individuals}_\\text{", lbl, "}$"), "const"]),
          stringsAsFactors    = FALSE
        )
        rev_att_tenure <- rbind(rev_att_tenure, new_row)
      }
    }
  
  
    #### revealed attention FE comparison ####
    rev_att_fe_comp_res = conduct_rev_att_fe_comp(split, split_labels, data = df_for_split)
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
  
  
    if (is_base) {
      # robustness country fixed effects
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
    }
  
  
    #### self assessed attention ####
    self_rep_att_res <- conduct_self_rep_att(split, split_labels, data = df_for_split)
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


  #### 5y-intercept robustness: full (pre-filter) sample ####
  {
    df_full <- df_1st_filtered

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
        mutate(
          Q1    = quantile(wb_wgt, 0.25, na.rm = TRUE),
          Q3    = quantile(wb_wgt, 0.75, na.rm = TRUE),
          IQR   = Q3 - Q1,
          lower = Q1 - 3 * IQR,
          upper = Q3 + 3 * IQR
        ) %>%
        group_by(bin) %>%
        mutate(
          has_outlier = any(wb_wgt < lower | wb_wgt > upper, na.rm = TRUE),
          wb_wgt      = if_else(has_outlier, NA_real_, wb_wgt)
        ) %>%
        ungroup() %>%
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
        rev_att_5y$p_5y_full[idx]           <- if (i == 1) rev_att_5y_full_res$p       else NA_real_
        rev_att_5y$p_trend_5y_full[idx]     <- if (i == 1) rev_att_5y_full_res$p_trend else NA_real_
        rev_att_5y$n_5y_full[idx]           <- rev_att_5y_full_res$n[[lbl]]
        rev_att_5y$individuals_5y_full[idx] <- rev_att_5y_full_res$individuals[[lbl]]
      }
    }
    rm(df_full)
  }


  #### Save results in .tex Tables ####
  
  make_rev_att_tex_table(
    rev_att,
    min_obs = min_obs_loop,
    file    = file.path(loop_output_path, "revealed_attention.tex")
  )
  
  if (is_base) make_moment_ident_tex_table(
    moment_ident,
    rev_att,
    file = file.path(loop_output_path, "descriptive_stat_for_estimation.tex")
  )
  
  make_self_rep_att_tex_table(
    self_rep_att,
    min_obs = min_obs_loop,
    file    = file.path(loop_output_path, "self_reported_attention.tex")
  )

  make_rev_att_fe_comp_tex_table(
    rev_att_fe_comp,
    min_obs = min_obs_loop,
    file    = file.path(loop_output_path, "fe_comparison.tex")
  )
  
  if (is_base) {
    make_rev_att_fe_comp_tex_table(
      rev_att_fe_comp_cfe,
      caption    = "Revealed Attention: Fixed Effects Comparison, Controlling for Country Fixed Effects",
      label      = paste0("fe_comparison_cfe_", min_obs_loop),
      min_obs    = min_obs_loop,
      country_fe = TRUE,
      file       = file.path(loop_output_path, "fe_comparison_cfe.tex")
    )
  
    make_dropped_bins_tex_table(
      dropped_bins_list,
      file = file.path(loop_output_path, "dropped_bins.tex")
    )
  
    make_rev_att_tex_table(
      rev_att_tenure,
      caption  = "Revealed Attention Estimates by Demographic Group, Controlling for Group-Specific Tenure Effects",
      label    = paste0("tenure_robustness_", min_obs_loop),
      min_obs  = min_obs_loop,
      file     = file.path(loop_output_path, "tenure_robustness.tex")
    )

    make_rev_att_5y_tex_table(
      rev_att_5y,
      min_obs = min_obs_loop,
      file    = file.path(loop_output_path, "intercept_5y_robustness.tex")
    )
  }

}


