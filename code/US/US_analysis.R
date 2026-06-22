#### Helper ####

bring_to_qoq <- function(x) {
  ((1 + x / 100)^(1 / 4) - 1) * 100
}


#### Load Survey Data (blocks 1–2, through 2019) ####

block1 <- read_excel(
  file.path(input_data_path, "FRBNY-SCE-Public-Microdata-Complete-13-16.xlsx"),
  skip = 1, col_types = "text"
) %>% select(userid, date, Q8v2part2, Q9_var)

block2 <- read_excel(
  file.path(input_data_path, "FRBNY-SCE-Public-Microdata-Complete-17-19.xlsx"),
  skip = 1, col_types = "text"
) %>% select(userid, date, Q8v2part2, Q9_var)

core <- rbind(block1, block2) %>%
  rename(
    a0010          = userid,
    exp_infl_1y_pf = Q8v2part2
  ) %>%
  mutate(
    date           = ym(as.character(date)),
    exp_infl_1y_pf = as.numeric(exp_infl_1y_pf),
    Q9_var         = as.numeric(Q9_var),
    a0030          = interval(ym("2013-06"), date) %/% months(1) + 1
  ) %>%
  arrange(a0010, a0030)

rm(block1, block2)

cat("Raw survey obs loaded:", nrow(core), "\n")


#### Load and Prepare National US CPI ####

cpi_raw <- read_excel(file.path(input_data_path, "cpi_data_US.xlsx"), skip = 10) %>%
  filter(!Period %in% c("M13", "S01", "S02")) %>%
  mutate(
    month = as.integer(sub("M", "", Period)),
    date  = lubridate::ym(paste(Year, month)),
    Value = as.numeric(Value)
  ) %>%
  arrange(date) %>%
  mutate(Value = ifelse(is.na(Value), (dplyr::lag(Value) + dplyr::lead(Value)) / 2, Value))

# Seasonal adjustment on the full history for quality, then filter to relevant range
ts_cpi     <- ts(cpi_raw$Value,
                 frequency = 12,
                 start = c(year(min(cpi_raw$date)), month(min(cpi_raw$date))))
cpi_raw$cpi_sa <- as.numeric(final(seas(ts_cpi)))
rm(ts_cpi)

cpi_data <- cpi_raw %>%
  mutate(
    a0030    = interval(ym("2013-06"), date) %/% months(1) + 1,
    infl_t   = (cpi_sa - dplyr::lag(cpi_sa, 3L)) / dplyr::lag(cpi_sa, 3L) * 100,
    infl_tm1 = dplyr::lag(infl_t, 1L)
  ) %>%
  filter(a0030 >= 1) %>%
  select(a0030, infl_tm1) %>%
  arrange(a0030)

rm(cpi_raw)


#### AH first-difference dataset ####

# ah_lookup: one row per valid (individual, wave) — requires non-NA E_t AND non-NA Q9_var.
# Q9_var (density variance from Q9) is the SCE analog of sigma_pi_sq.
ah_lookup <- core %>%
  mutate(
    exp_infl_1y_pf = ifelse(
      exp_infl_1y_pf < lob | exp_infl_1y_pf > upb,
      NA_real_, exp_infl_1y_pf
    ),
    E_t = bring_to_qoq(exp_infl_1y_pf)
  ) %>%
  filter(!is.na(E_t), !is.na(Q9_var)) %>%
  left_join(cpi_data, by = "a0030") %>%
  select(a0010, a0030, E_t, infl_tm1, Q9_var)

# Exact-wave joins so gap individuals are not discarded
df_fd <- ah_lookup %>%
  left_join(
    ah_lookup %>% transmute(a0010, a0030_join = a0030 + 3L,
                            E_tm3 = E_t, infl_tm4 = infl_tm1, Q9_var_tm3 = Q9_var),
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
    d_E_t      = E_t      - E_tm3,
    d_E_tm3    = E_tm3    - E_tm6,
    d_infl_tm1 = infl_tm1 - infl_tm4,
    swing      = abs(d_E_t)
  )

# Swing filter: drop entire individual if any |Δ₃E| > swt
df_fd <- df_fd %>%
  group_by(a0010) %>%
  filter(!any(swing > swt, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!is.na(d_E_t), !is.na(d_E_tm3), !is.na(d_infl_tm1), !is.na(E_tm9),
         !is.na(Q9_var_tm3))


#### AH estimation sample (cap at 18 obs per individual) ####

df_ah <- df_fd %>%
  group_by(a0010) %>%
  arrange(a0030) %>%
  slice_head(n = 18) %>%
  ungroup()


#### Quick-and-dirty overview ####

cat(sprintf(
  "\nAH estimation sample: %d obs, %d individuals\n",
  nrow(df_ah), n_distinct(df_ah$a0010)
))

cat(sprintf(
  "Q9_var_tm3 available: %d of %d obs  (mean = %.4f, annual %%^2)\n",
  sum(!is.na(df_ah$Q9_var_tm3)), nrow(df_ah),
  mean(df_ah$Q9_var_tm3, na.rm = TRUE)
))


#### Population AH-IV estimation (E_tm9 instrument, ME-free) ####

m_iv9 <- feols(
  d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + E_tm9,
  data = df_ah, cluster = ~a0010, warn = FALSE, notes = FALSE
)

c1 <- as.numeric(coef(m_iv9)["fit_d_E_tm3"])
c2 <- as.numeric(coef(m_iv9)["d_infl_tm1"])

gamma <- c2 / (c1 + c2)
rho   <- c1 + c2

f_stat <- tryCatch({
  val <- fitstat(m_iv9, "ivf")[[1L]][["stat"]]
  if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
}, error = function(e) NA_real_)

cat("\n--- Population estimate (AH-IV, E_tm9 instrument) ---\n")
cat(sprintf("  c_1    = %7.4f\n",  c1))
cat(sprintf("  c_2    = %7.4f\n",  c2))
cat(sprintf("  gamma  = %7.4f\n",  gamma))
cat(sprintf("  rho    = %7.4f\n",  rho))
cat(sprintf("  F-stat = %7.2f\n",  f_stat))
cat(sprintf("  n      = %7d\n",    nrow(df_ah)))
cat(sprintf("  inds   = %7d\n",    n_distinct(df_ah$a0010)))
cat("------------------------------------------------------\n")
