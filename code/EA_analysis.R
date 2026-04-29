
input_data_path      <- paste0(my_dir, "/input_data/ECB CES")
base_output_path     <- paste0(my_dir, "/output")



#### Load Data ####
# core monthly
years <- 2020:2026

core_list <- list()
for (y in years) {
  file_path <- file.path(input_data_path, paste0("ecb.CES_data_", y, "_monthly.en.csv"))

  core_list[[as.character(y)]] <- read.csv(file_path)
}
core <- do.call(rbind, core_list)
rm(core_list, years, y)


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

# group assignment for quintile and age based on which it belonged to the most
df_udf <- df_udf %>%
  group_by(a0010) %>%
  mutate(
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
cpi_data <- read.csv(file.path(input_data_path, "cpi_data.csv"))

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
    a0020 = ifelse(a0020 == "EA19", "compl", a0020),
    infl_t = (cpi_sa - dplyr::lag(cpi_sa,3))/dplyr::lag(cpi_sa,3) * 100, # qoq inflation
    infl_tm1 = ifelse(a0020 == dplyr::lag(a0020, 1L), dplyr::lag(infl_t, 1L), NA_real_),
    infl_tm2 = ifelse(a0020 == dplyr::lag(a0020, 2L), dplyr::lag(infl_t, 2L), NA_real_),
    infl_tm3 = ifelse(a0020 == dplyr::lag(a0020, 3L), dplyr::lag(infl_t, 3L), NA_real_),
    sd_infl_tm1 = sqrt(apply(cbind(infl_tm1, infl_tm2, infl_tm3), 1, var))
  ) %>%
  ungroup() %>%
  filter(a0030 >= 1) %>%
  select(a0020, a0030, infl_t, infl_tm1, sd_infl_tm1) %>%
  arrange(a0020, a0030)



#### combine to one df ####
df <- df_udf %>%
  left_join(rec_backg, by = c("a0010")) %>%
  left_join(top_cb, by = c("a0010", "a0030")) %>%
  left_join(cpi_data, by = c("a0020", "a0030"))

rm(df_udf, top_cb, rec_backg)

# Collapse age: 71+ (code 4) → 50+ (code 3)
df <- df %>%
  mutate(age_var = factor(
    ifelse(as.integer(age_var) == 4L, 3L, as.integer(age_var)),
    levels = 1:3
  ))

# Collapse education: higher secondary (code 2) → secondary education (code 1),
# recode higher education from 3 → 2 to keep codes sequential
df <- df %>%
  mutate(educ_var = ifelse(educ_var == 2L, 1L, ifelse(educ_var == 3L, 2L, educ_var)))



#### Prepare Data for Analysis ####
df <- df %>%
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

    FE_tm1 = infl_tm1 - lag_exp_infl,

    infl_tm1_X_lag_exp_infl = infl_tm1 * lag_exp_infl,

    infl_tm1_X_FE_tm1 = infl_tm1 * FE_tm1,

    sd_infl_tm1_X_FE_tm1 = sd_infl_tm1 * FE_tm1

  ) %>%
  filter(!any(swing > swing_threshold, na.rm = TRUE)) %>%
  ungroup()

non_NA <- complete.cases(
  df$exp_infl,
  df$lag_exp_infl,
  df$gender_var,
  df$age_var,
  df$educ_var
)

df <- df[non_NA,]


# panel depth
panel_depth_df <- core %>%
  group_by(a0010) %>%
  summarise(n_waves = n(), .groups = "drop") %>%
  mutate(group = ifelse(
    a0010 %in% df$a0010,
    "at least one complete obs",
    "no complete obs"
  )
  ) %>%
  count(n_waves, group)

p <- panel_depth_df %>%
  ggplot(aes(x = n_waves, y = n, fill = group)) +
  geom_col(position = "stack", width = 0.8) +
  scale_x_continuous(
    breaks = c(1, seq(5, max(panel_depth_df$n_waves), by = 5))
  ) +
  scale_fill_manual(
    values = c("at least one complete obs" = "steelblue", "no complete obs" = "grey80"),
    breaks = c("at least one complete obs", "no complete obs")
  ) +
  labs(
    y = "respondents",
    x = "total waves participated in",
    fill = NULL
  ) +
  theme_minimal() +
  theme(legend.position = c(0.97, 0.97),
        legend.justification = c("right", "top"),
        legend.background = element_rect(fill = "white", colour = NA),
        axis.title = element_text(size = 14),
        axis.text  = element_text(size = 12))

ggsave(
  filename = file.path(base_output_path, "panel_depth.png"),
  plot = p,
  width = 6,
  height = 4,
  dpi = 300
)

rm(panel_depth_df, p)


#### MIN-OBS SENSITIVITY ####

conduct_min_obs_sensitivity(df, output_path = base_output_path,
                            chosen_min_obs = min_obs_fe, min_obs_range = 6:24)

df <- df %>%
  group_by(a0010) %>%
  filter(n() >= min_obs_fe) %>%
  mutate(
    exp_infl_dm = exp_infl - mean(exp_infl, na.rm=TRUE),
    lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm=TRUE),
    FE_tm1_dm = FE_tm1 - mean(FE_tm1, na.rm=TRUE),
    infl_tm1_X_lag_exp_infl_dm = infl_tm1_X_lag_exp_infl - mean(infl_tm1_X_lag_exp_infl, na.rm=TRUE),
    infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1 - mean(infl_tm1_X_FE_tm1, na.rm=TRUE),
    sd_infl_tm1_X_FE_tm1_dm = sd_infl_tm1_X_FE_tm1 - mean(sd_infl_tm1_X_FE_tm1, na.rm=TRUE),
    sigma_tilde_pi_sq = var(lag_exp_infl_dm, na.rm = TRUE),
    sigma_tilde_fe_sq = var(FE_tm1_dm, na.rm = TRUE),
    cov_tilde_pi_tilde_fe = cov(lag_exp_infl_dm, FE_tm1_dm),
    Delta = sigma_tilde_pi_sq * sigma_tilde_fe_sq - cov_tilde_pi_tilde_fe^2
  ) %>%
  ungroup()

rm(non_NA)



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
    c("secondary education", "higher education"),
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

self_rep_att = data.frame(
  label=character(), split=character(), is_first=logical(), is_ref=logical(),
  beta=numeric(), se_beta=numeric(),
  ame_1=numeric(), ame_2=numeric(), ame_3=numeric(),
  ame_4=numeric(), ame_5=numeric(),
  n=numeric(),
  stringsAsFactors=FALSE
)

moment_ident = data.frame(
  sigma_tilde_pi_sq=numeric(), sigma_tilde_fe_sq=numeric(), cov_tilde_pi_tilde_fe=numeric(), Delta=numeric(),
  empty_col=numeric(), round_to_0_5=numeric(), round_to_1=numeric(), round_to_2=numeric(), round_to_2_5=numeric(), round_to_5=numeric(), round_to_10=numeric(), round_to_20=numeric(),
  empty_col2=numeric(), hat_sigma_xi_sq=numeric(), hat_sigma_pi_sq=numeric(), hat_sigma_fe_sq=numeric(), hat_c=numeric()
)

for (split in splits){
  if (split == "gender") { split_labels = c("male", "female") }
  if (split == "age") { split_labels = c("18-34", "35-49", "50+") }
  if (split == "quint") { split_labels = c("Q1", "Q2", "Q3", "Q4", "Q5") }
  if (split == "educ") { split_labels = c("secondary education", "higher education") }

  # --- Within-bin weights (ceteris paribus reweighting) ---
  # Bins = Cartesian product of the three covariates NOT being split on.
  # Each individual is assigned to one bin based on their first observed wave.
  # Within each bin, upweight minority group / downweight majority so all groups
  # contribute equal total weight. Individuals in bins missing any group get NA
  # (excluded from estimation).
  split_var <- paste0(split, "_var")
  cov_vars  <- setdiff(c("gender_var", "age_var", "quint_var", "educ_var"), split_var)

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
    mutate(wb_wgt = if_else(full_support, sum_n / (n_grp*length(split_labels)), NA_real_)) %>%
    mutate(
      Q1  = quantile(wb_wgt, 0.25, na.rm = TRUE),
      Q3  = quantile(wb_wgt, 0.75, na.rm = TRUE),
      IQR = Q3 - Q1,
      lower = Q1 - 1.5 * IQR,
      upper = Q3 + 1.5 * IQR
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

  # Binder (2017): within-person rounding propensities aggregated via wb_wgt
  rounding_by_group <- df_for_split %>%
    filter(!is.na(wb_wgt)) %>%
    group_by(a0010, !!sym(paste0(split, "_var"))) %>%
    summarise(
      indiv_p_0_5  = mean(round_to_0_5,  na.rm = TRUE),
      indiv_p_1    = mean(round_to_1,    na.rm = TRUE),
      indiv_p_2    = mean(round_to_2,    na.rm = TRUE),
      indiv_p_2_5  = mean(round_to_2_5,  na.rm = TRUE),
      indiv_p_5    = mean(round_to_5,    na.rm = TRUE),
      indiv_p_10   = mean(round_to_10,   na.rm = TRUE),
      indiv_p_20   = mean(round_to_20,   na.rm = TRUE),
      wb_wgt       = first(wb_wgt),
      .groups = "drop"
    ) %>%
    group_by(!!sym(paste0(split, "_var"))) %>%
    summarise(
      round_to_0_5 = weighted.mean(indiv_p_0_5, w = wb_wgt, na.rm = TRUE),
      round_to_1   = weighted.mean(indiv_p_1,   w = wb_wgt, na.rm = TRUE),
      round_to_2   = weighted.mean(indiv_p_2,   w = wb_wgt, na.rm = TRUE),
      round_to_2_5 = weighted.mean(indiv_p_2_5, w = wb_wgt, na.rm = TRUE),
      round_to_5   = weighted.mean(indiv_p_5,   w = wb_wgt, na.rm = TRUE),
      round_to_10  = weighted.mean(indiv_p_10,  w = wb_wgt, na.rm = TRUE),
      round_to_20  = weighted.mean(indiv_p_20,  w = wb_wgt, na.rm = TRUE),
      .groups = "drop"
    )

  #### measurement error descriptive stats ####
  summary_table <- df %>%
    group_by(!!sym(paste0(split, "_var"))) %>%
    summarise(
      sigma_tilde_pi_sq     = mean(sigma_tilde_pi_sq, na.rm = TRUE),
      sigma_tilde_fe_sq     = mean(sigma_tilde_fe_sq, na.rm = TRUE),
      cov_tilde_pi_tilde_fe = mean(cov_tilde_pi_tilde_fe, na.rm = TRUE),
      Delta                 = mean(Delta, na.rm = TRUE),
      empty_col             = NA,
      .groups = "drop"
    ) %>%
    left_join(rounding_by_group, by = paste0(split, "_var")) %>%
    mutate(
      empty_col2      = NA_real_,
      hat_sigma_xi_sq = (round_to_0_5 - round_to_1 - round_to_2_5 + round_to_5) * (bring_to_qoq(0.5)^2/12) +
                        (round_to_1 - round_to_2 - round_to_5 + round_to_10) * (bring_to_qoq(1)^2/12) +
                        (round_to_2 - round_to_10) * (bring_to_qoq(2)^2/12) +
                        (round_to_2_5 - round_to_5) * (bring_to_qoq(2.5)^2/12) +
                        (round_to_5 - round_to_10) * (bring_to_qoq(5)^2/12) +
                        (round_to_10 - round_to_20) * (bring_to_qoq(10)^2/12) +
                        (round_to_20) * (bring_to_qoq(20)^2/12),
      hat_sigma_pi_sq = sigma_tilde_pi_sq - hat_sigma_xi_sq, 
      hat_sigma_fe_sq = sigma_tilde_fe_sq - hat_sigma_xi_sq,
      hat_c           = cov_tilde_pi_tilde_fe + hat_sigma_xi_sq
    ) %>%
    select(-!!sym(paste0(split, "_var"))) %>%
    as.data.frame()

  rownames(summary_table) <- split_labels

  moment_ident = rbind(moment_ident, round(summary_table, 2))

  #### build struct_params for bias correction ####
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

  #### main estimates ####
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


  #### FE comparison ####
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


make_rev_att_tex_table(
  rev_att,
  file = file.path(base_output_path, "revealed_attention.tex")
)

make_moment_ident_tex_table(
  moment_ident,
  rev_att,
  file = file.path(base_output_path, "descriptive_stat_for_estimation.tex")
)

make_self_rep_att_tex_table(
  self_rep_att,
  file = file.path(base_output_path, "self_reported_attention.tex")
)

make_rev_att_fe_comp_tex_table(
  rev_att_fe_comp,
  file = file.path(base_output_path, "fe_comparison.tex")
)

make_dropped_bins_tex_table(
  dropped_bins_list,
  file = file.path(base_output_path, "dropped_bins.tex")
)

