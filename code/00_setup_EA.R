
input_data_path      <- paste0(my_dir,'/input_data/ECB CES')
base_output_path     <- paste0(my_dir,'/output/group_diffs/EA')



#### Load Data ####
# core monthly
years <- 2020:2025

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
    )
  ) %>%
  mutate (
    gender_var = factor(a1020_prec),
    educ_var = factor(b2100_prec)
  ) %>%
  select(a0010, quiz_score, gender_var, educ_var)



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
  left_join(cpi_data, by = c("a0020", "a0030"))



#### Prepare Data for Analysis ####
df <- df %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  mutate(
    exp_infl_1y_pf = ifelse(exp_infl_1y_pf < winsor_lower | exp_infl_1y_pf > winsor_upper, NA_real_, exp_infl_1y_pf), # filter out outlier observations
    
    exp_infl = bring_to_qoq(exp_infl_1y_pf),
    
    lag_exp_infl = ifelse(a0030 - dplyr::lag(a0030, 3) == 3, dplyr::lag(exp_infl, 3L), NA_real_),
    
    swing = abs(exp_infl - lag_exp_infl),
    
    FE_tm1 = infl_tm1 - lag_exp_infl,
    
    infl_tm1_X_lag_exp_infl = infl_tm1 * lag_exp_infl,
    
    infl_tm1_X_FE_tm1 = infl_tm1 * FE_tm1,
    
    sd_infl_tm1_X_FE_tm1 = sd_infl_tm1 * FE_tm1,
  ) %>%
  filter(!any(swing > swing_threshold, na.rm = TRUE)) %>% # filter out individuals with to big swings
  ungroup()

non_NA <- complete.cases(
  df$exp_infl,
  df$lag_exp_infl,
  df$gender_var,
  df$age_var,
  df$educ_var
)

df <- df[non_NA,]


# create hist by nr of observations per individual
hist_df <- df %>%
  group_by(a0010) %>%
  summarise(n_obs = n(), .groups = "drop")

p <- hist_df %>%
  ungroup() %>%
  ggplot(aes(x = n_obs)) +
  geom_histogram(
    binwidth = 1,
    boundary = 0.5,
    closed = "left",
    fill = "grey80",
    color = "grey40"
  ) +
  geom_vline(xintercept=min_obs_fe-0.5, color="red", lty = 2) +
  scale_x_continuous(
    breaks = seq(floor(min(hist_df$n_obs)),
                 ceiling(max(hist_df$n_obs)),
                 by = 1)
  ) +
  labs(
    y = "respondents",
    x = "# of useable observations",
    title = NULL
  ) +
  theme_minimal()

ggsave(
  filename = file.path(base_output_path, "longitudinal_potential.png"),
  plot = p,
  width = 8,
  height = 5,
  dpi = 300
)

rm(hist_df, p)


df <- df %>%
  group_by(a0010) %>%
  filter(n() >= min_obs_fe) %>%
  mutate(
    exp_infl_dm = exp_infl - mean(exp_infl, na.rm=TRUE),
    lag_exp_infl_dm = lag_exp_infl - mean(lag_exp_infl, na.rm=TRUE),
    FE_tm1_dm = FE_tm1 - mean(FE_tm1, na.rm=TRUE),
    infl_tm1_X_lag_exp_infl_dm = infl_tm1_X_lag_exp_infl - mean(infl_tm1_X_lag_exp_infl, na.rm=TRUE),
    infl_tm1_X_FE_tm1_dm = infl_tm1_X_FE_tm1 - mean(infl_tm1_X_FE_tm1, na.rm=TRUE),
    sd_infl_tm1_X_FE_tm1_dm = sd_infl_tm1_X_FE_tm1 - mean(sd_infl_tm1_X_FE_tm1, na.rm=TRUE)
  ) %>%
  ungroup()

rm(non_NA)



#### ANALYSIS ####
splits = c("gender", "age", "quint", "educ") # potentially also country

for (split in splits){
  if (split == "country") { split_labels = c("Austria", "Belgium", "Germany", "Greece", "Spain", "Finland", "France", "Ireland", "Italy", "Netherlands", "Portugal") }
  if (split == "gender") { split_labels = c("male", "female") }
  if (split == "age") { split_labels = c("18-34", "35-49", "50-70", "71plus") }
  if (split == "quint") { split_labels = c("0-20", "20-40", "40-60", "60-80", "80-100") }
  if (split == "educ") { split_labels = c("lower secundary", "higher secundary", "higher education") }
  
  conduct_analysis(split, split_labels)
}

