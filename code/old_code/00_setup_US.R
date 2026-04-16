
input_data_path      <- paste0(my_dir,'/input_data/FED SCE')
base_output_path     <- paste0(my_dir,'/output/group_diffs/US')



#### Load Survey Data ####
block1 <- read_excel(file.path(input_data_path, "FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx"), skip = 1, col_types = "text")
block1 <- block1 %>% select(userid, date, weight, Q8v2part2, Q9bv2part2, Q32, Q33, Q34, Q36, Q47, `_REGION_CAT`)

block2 <- read_excel(file.path(input_data_path, "FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx"), skip = 1, col_types = "text")
block2 <- block2 %>% select(userid, date, weight, Q8v2part2, Q9bv2part2, Q32, Q33, Q34, Q36, Q47, `_REGION_CAT`)

block3 <- read_excel(file.path(input_data_path, "frbny-sce-public-microdata-latest.xlsx"), skip = 1, col_types = "text")
block3 <- block3 %>% select(userid, date, weight, Q8v2part2, Q9bv2part2, Q32, Q33, Q34, Q36, Q47, `_REGION_CAT`)

  
core <- rbind(block1, block2, block3) %>%
  rename(
    a0010 = userid,
    a0020 = `_REGION_CAT`,
    wgt = weight,
    exp_infl_1y_pf = Q8v2part2,
    exp_infl_3y_pf = Q9bv2part2
  ) %>%
  mutate(
    wgt = as.numeric(wgt),
    Q32 = as.numeric(Q32),
    Q33 = as.numeric(Q33),
    Q34 = as.numeric(Q34),
    Q36 = as.numeric(Q36),
    Q47 = as.numeric(Q47),
    exp_infl_1y_pf = as.numeric(exp_infl_1y_pf),
    exp_infl_3y_pf = as.numeric(exp_infl_3y_pf)
  )

rm(block1, block2, block3)
  

df_udf <- core %>%
  mutate(
    date = ym(as.character(date)),
    a0030 = lubridate::interval(lubridate::ym("2013-06"), date) %/% months(1) + 1,
    
    gender_var = case_when( # to be the same as ECB CES
      Q33 == 1 ~ 2,
      Q33 == 2 ~ 1,
      TRUE ~ NA_real_
    ),
    
    age_var = case_when(
      Q32 <= 34 ~ 1,
      Q32 > 34 & Q32 <= 49 ~ 2,
      Q32 > 49 & Q32 <= 70 ~ 3,
      Q32 > 70 ~ 4,
      TRUE ~ NA_real_
    ),
    
    educ_var = case_when(
      Q36 %in% c(1,2,3)     ~ 1, # secondary education
      Q36 %in% c(4,5,6,7,8) ~ 2, # higher education
      TRUE ~ NA_real_
    ),
    
    approx_income = case_when(
      Q47 == 1 ~ 7500,
      Q47 == 2 ~ 15000,
      Q47 == 3 ~ 25000,
      Q47 == 4 ~ 35000,
      Q47 == 5 ~ 45000,
      Q47 == 6 ~ 55000,
      Q47 == 7 ~ 67500,
      Q47 == 8 ~ 87500,
      Q47 == 9 ~ 125000,
      Q47 == 10 ~ 175000,
      Q47 == 11 ~ 225000,
      TRUE ~ NA_real_
    )
    
  ) %>%
  arrange(a0010, a0030) %>%
  group_by(a0010) %>%
  tidyr::fill(gender_var, age_var, educ_var, approx_income, .direction = "downup") %>%
  ungroup()



#### Load CPI Date ####
regions <- c("Midwest", "Northeast", "South", "West", "US")

cpi_list <- list()
for (region in regions){
  cpi_data <- read_excel(file.path(input_data_path, paste0("cpi_data_", region, ".xlsx")), skip = 10)
  
  cpi_data <- cpi_data %>%
    filter(
      Period != "M13",
      Period != "S01",
      Period != "S02"
    ) %>%
    mutate(
      month = stringr::str_extract(Period, "\\d+"),
      date = lubridate::ym(paste(Year, month)),
      a0030 = lubridate::interval(lubridate::ym("2013-06"), date) %/% months(1) + 1,
      a0020 = region,
      Value = ifelse(a0030 == 149, (lag(Value) + lead(Value)) / 2, Value)
    ) %>%
    rename(cpi = Value) %>%
    select(a0020, date, a0030, cpi) %>%
    arrange(date)
  
  cpi_list[[region]] <- cpi_data
}
cpi_data <- do.call(rbind, cpi_list)
rownames(cpi_data) <- NULL
rm(cpi_list, regions)

cpi_data <- cpi_data %>%
  group_by(a0020) %>%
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
    a0020 = ifelse(a0020 == "US", "compl", a0020),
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
  left_join(cpi_data, by = c("a0020", "a0030"))

rm(df_udf)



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
    sd_infl_tm1_X_FE_tm1_dm = sd_infl_tm1_X_FE_tm1 - mean(sd_infl_tm1_X_FE_tm1, na.rm=TRUE),
    sigma_tilde_pi_sq = var(lag_exp_infl_dm, na.rm = TRUE),
    sigma_tilde_fe_sq = var(FE_tm1_dm, na.rm = TRUE)
  ) %>%
  ungroup()

rm(non_NA)


#### ANALYSIS ####
splits = c("gender", "age", "educ") # potentially also region "quint"

for (split in splits){
  if (split == "region") { split_labels = c("Midwest", "Northeast", "South", "West") }
  if (split == "gender") { split_labels = c("male", "female") }
  if (split == "age") { split_labels = c("18-34", "35-49", "50-70", "71plus") }
  # if (split == "quint") { split_labels = c("under 50k", "50k to 100k", "over 100k") }
  if (split == "educ") { split_labels = c("at most secondary education", "higher education") }
  
  conduct_analysis(split, split_labels)
}
