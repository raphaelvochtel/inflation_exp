
path_result_table = file.path(base_output_path, paste0("results_age.tex"))

ages        = c(1, 2, 3, 4)
split_labels = c("18-34", "35-49", "50-70", "71plus")

results <- matrix(NA, 27, 6)

rownames(results) <- c(
  "attention_18-34",  "se_attention_18-34",
  "attention_35-49",  "se_attention_35-49",
  "attention_50-70",  "se_attention_50-70",
  "attention_71plus", "se_attention_71plus",
  "p:same_attention",
  "slope_18-34",  "se_slope_18-34",
  "slope_35-49",  "se_slope_35-49",
  "slope_50-70",  "se_slope_50-70",
  "slope_71plus", "se_slope_71plus",
  "p:same_slope",
  "n_18-34",  "n_35-49",  "n_50-70",  "n_71plus",
  "ind_18-34", "ind_35-49", "ind_50-70", "ind_71plus",
  "SSR"
)

colnames(results) <- c(
  "split_intrcpt", "3y_intrcpt", "ind_FE",
  "split_intrcpt_wrch", "3y_intrcpt_wrch", "ind_FE_wrch"
)



#### Helper: joint Wald chi-squared test ####

wald_test <- function(H_fun, beta, V) {
  J     <- jacobian(H_fun, beta)
  if (is.null(dim(J))) J <- matrix(J, nrow = 1)
  cov_H <- J %*% V %*% t(J)
  H_val <- H_fun(beta)
  W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
  pchisq(W, df = length(H_val), lower.tail = FALSE)
}



#### Mutate interaction variables ####

df_split <- df %>%
  mutate(
    d_18_34  = ifelse(age_var == 1, 1, 0),
    d_35_49  = ifelse(age_var == 2, 1, 0),
    d_50_70  = ifelse(age_var == 3, 1, 0),
    d_71plus = ifelse(age_var == 4, 1, 0),

    lag_exp_infl_18_34  = lag_exp_infl * d_18_34,
    lag_exp_infl_35_49  = lag_exp_infl * d_35_49,
    lag_exp_infl_50_70  = lag_exp_infl * d_50_70,
    lag_exp_infl_71plus = lag_exp_infl * d_71plus,

    FE_tm1_18_34  = FE_tm1 * d_18_34,
    FE_tm1_35_49  = FE_tm1 * d_35_49,
    FE_tm1_50_70  = FE_tm1 * d_50_70,
    FE_tm1_71plus = FE_tm1 * d_71plus,

    infl_tm1_X_FE_tm1_18_34  = infl_tm1_X_FE_tm1 * d_18_34,
    infl_tm1_X_FE_tm1_35_49  = infl_tm1_X_FE_tm1 * d_35_49,
    infl_tm1_X_FE_tm1_50_70  = infl_tm1_X_FE_tm1 * d_50_70,
    infl_tm1_X_FE_tm1_71plus = infl_tm1_X_FE_tm1 * d_71plus
  )

df_3y_exp_split <- df_3y_exp %>%
  mutate(
    d_18_34  = ifelse(age_var == 1, 1, 0),
    d_35_49  = ifelse(age_var == 2, 1, 0),
    d_50_70  = ifelse(age_var == 3, 1, 0),
    d_71plus = ifelse(age_var == 4, 1, 0),

    exp_infl_3y_pf_18_34  = exp_infl_3y_pf * d_18_34,
    exp_infl_3y_pf_35_49  = exp_infl_3y_pf * d_35_49,
    exp_infl_3y_pf_50_70  = exp_infl_3y_pf * d_50_70,
    exp_infl_3y_pf_71plus = exp_infl_3y_pf * d_71plus,

    lag_exp_infl_18_34  = lag_exp_infl * d_18_34,
    lag_exp_infl_35_49  = lag_exp_infl * d_35_49,
    lag_exp_infl_50_70  = lag_exp_infl * d_50_70,
    lag_exp_infl_71plus = lag_exp_infl * d_71plus,

    FE_tm1_18_34  = FE_tm1 * d_18_34,
    FE_tm1_35_49  = FE_tm1 * d_35_49,
    FE_tm1_50_70  = FE_tm1 * d_50_70,
    FE_tm1_71plus = FE_tm1 * d_71plus,

    infl_tm1_X_FE_tm1_18_34  = infl_tm1_X_FE_tm1 * d_18_34,
    infl_tm1_X_FE_tm1_35_49  = infl_tm1_X_FE_tm1 * d_35_49,
    infl_tm1_X_FE_tm1_50_70  = infl_tm1_X_FE_tm1 * d_50_70,
    infl_tm1_X_FE_tm1_71plus = infl_tm1_X_FE_tm1 * d_71plus
  )

df_ind_FE_split <- df_ind_FE %>%
  mutate(
    d_18_34  = ifelse(age_var == 1, 1, 0),
    d_35_49  = ifelse(age_var == 2, 1, 0),
    d_50_70  = ifelse(age_var == 3, 1, 0),
    d_71plus = ifelse(age_var == 4, 1, 0),

    lag_exp_infl_dm_18_34  = lag_exp_infl_dm * d_18_34,
    lag_exp_infl_dm_35_49  = lag_exp_infl_dm * d_35_49,
    lag_exp_infl_dm_50_70  = lag_exp_infl_dm * d_50_70,
    lag_exp_infl_dm_71plus = lag_exp_infl_dm * d_71plus,

    FE_tm1_dm_18_34  = FE_tm1_dm * d_18_34,
    FE_tm1_dm_35_49  = FE_tm1_dm * d_35_49,
    FE_tm1_dm_50_70  = FE_tm1_dm * d_50_70,
    FE_tm1_dm_71plus = FE_tm1_dm * d_71plus,

    infl_tm1_X_FE_tm1_dm_18_34  = infl_tm1_X_FE_tm1_dm * d_18_34,
    infl_tm1_X_FE_tm1_dm_35_49  = infl_tm1_X_FE_tm1_dm * d_35_49,
    infl_tm1_X_FE_tm1_dm_50_70  = infl_tm1_X_FE_tm1_dm * d_50_70,
    infl_tm1_X_FE_tm1_dm_71plus = infl_tm1_X_FE_tm1_dm * d_71plus
  )

results[c("n_18-34",  "n_35-49",  "n_50-70",  "n_71plus"),  "split_intrcpt"] = c(sum(df_split$d_18_34), sum(df_split$d_35_49), sum(df_split$d_50_70), sum(df_split$d_71plus))
results[c("ind_18-34","ind_35-49","ind_50-70","ind_71plus"), "split_intrcpt"] = c(length(unique(df_split$a0010[df_split$d_18_34==1])), length(unique(df_split$a0010[df_split$d_35_49==1])), length(unique(df_split$a0010[df_split$d_50_70==1])), length(unique(df_split$a0010[df_split$d_71plus==1])))

results[c("n_18-34",  "n_35-49",  "n_50-70",  "n_71plus"),  "3y_intrcpt"] = c(sum(df_3y_exp_split$d_18_34), sum(df_3y_exp_split$d_35_49), sum(df_3y_exp_split$d_50_70), sum(df_3y_exp_split$d_71plus))
results[c("ind_18-34","ind_35-49","ind_50-70","ind_71plus"), "3y_intrcpt"] = c(length(unique(df_3y_exp_split$a0010[df_3y_exp_split$d_18_34==1])), length(unique(df_3y_exp_split$a0010[df_3y_exp_split$d_35_49==1])), length(unique(df_3y_exp_split$a0010[df_3y_exp_split$d_50_70==1])), length(unique(df_3y_exp_split$a0010[df_3y_exp_split$d_71plus==1])))

results[c("n_18-34",  "n_35-49",  "n_50-70",  "n_71plus"),  "ind_FE"] = c(sum(df_ind_FE_split$d_18_34), sum(df_ind_FE_split$d_35_49), sum(df_ind_FE_split$d_50_70), sum(df_ind_FE_split$d_71plus))
results[c("ind_18-34","ind_35-49","ind_50-70","ind_71plus"), "ind_FE"] = c(length(unique(df_ind_FE_split$a0010[df_ind_FE_split$d_18_34==1])), length(unique(df_ind_FE_split$a0010[df_ind_FE_split$d_35_49==1])), length(unique(df_ind_FE_split$a0010[df_ind_FE_split$d_50_70==1])), length(unique(df_ind_FE_split$a0010[df_ind_FE_split$d_71plus==1])))

results[, "split_intrcpt_wrch"] = results[, "split_intrcpt"]
results[, "3y_intrcpt_wrch"]    = results[, "3y_intrcpt"]
results[, "ind_FE_wrch"]        = results[, "ind_FE"]



#### 0t ####

##### standard model (no fixed effects) #####
m <- lm(exp_infl ~ 0 +
          d_18_34  + lag_exp_infl_18_34  + FE_tm1_18_34  +
          d_35_49  + lag_exp_infl_35_49  + FE_tm1_35_49  +
          d_50_70  + lag_exp_infl_50_70  + FE_tm1_50_70  +
          d_71plus + lag_exp_infl_71plus + FE_tm1_71plus,
        data = df_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

attention_18_34  = beta[3]/beta[2];   se_attention_18_34  = deltamethod(~ x3/x2,   beta, V)
attention_35_49  = beta[6]/beta[5];   se_attention_35_49  = deltamethod(~ x6/x5,   beta, V)
attention_50_70  = beta[9]/beta[8];   se_attention_50_70  = deltamethod(~ x9/x8,   beta, V)
attention_71plus = beta[12]/beta[11]; se_attention_71plus = deltamethod(~ x12/x11, beta, V)

H_fun <- function(b) c(b[6]/b[5]-b[3]/b[2], b[9]/b[8]-b[3]/b[2], b[12]/b[11]-b[3]/b[2])
p_val <- wald_test(H_fun, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention", "SSR"), "split_intrcpt"] = c(attention_18_34,  se_attention_18_34,
                                                           attention_35_49,  se_attention_35_49,
                                                           attention_50_70,  se_attention_50_70,
                                                           attention_71plus, se_attention_71plus,
                                                           p_val, SSR)


##### individual long term expectations #####
m <- lm(exp_infl ~ 0 +
          exp_infl_3y_pf_18_34  + lag_exp_infl_18_34  + FE_tm1_18_34  +
          exp_infl_3y_pf_35_49  + lag_exp_infl_35_49  + FE_tm1_35_49  +
          exp_infl_3y_pf_50_70  + lag_exp_infl_50_70  + FE_tm1_50_70  +
          exp_infl_3y_pf_71plus + lag_exp_infl_71plus + FE_tm1_71plus,
        data = df_3y_exp_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

attention_18_34  = beta[3]/beta[2];   se_attention_18_34  = deltamethod(~ x3/x2,   beta, V)
attention_35_49  = beta[6]/beta[5];   se_attention_35_49  = deltamethod(~ x6/x5,   beta, V)
attention_50_70  = beta[9]/beta[8];   se_attention_50_70  = deltamethod(~ x9/x8,   beta, V)
attention_71plus = beta[12]/beta[11]; se_attention_71plus = deltamethod(~ x12/x11, beta, V)

H_fun <- function(b) c(b[6]/b[5]-b[3]/b[2], b[9]/b[8]-b[3]/b[2], b[12]/b[11]-b[3]/b[2])
p_val <- wald_test(H_fun, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention", "SSR"), "3y_intrcpt"] = c(attention_18_34,  se_attention_18_34,
                                                        attention_35_49,  se_attention_35_49,
                                                        attention_50_70,  se_attention_50_70,
                                                        attention_71plus, se_attention_71plus,
                                                        p_val, SSR)


##### individual fixed effects #####
m <- lm(exp_infl_dm ~ 0 +
          lag_exp_infl_dm_18_34  + FE_tm1_dm_18_34  +
          lag_exp_infl_dm_35_49  + FE_tm1_dm_35_49  +
          lag_exp_infl_dm_50_70  + FE_tm1_dm_50_70  +
          lag_exp_infl_dm_71plus + FE_tm1_dm_71plus,
        data = df_ind_FE_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

attention_18_34  = beta[2]/beta[1]; se_attention_18_34  = deltamethod(~ x2/x1, beta, V)
attention_35_49  = beta[4]/beta[3]; se_attention_35_49  = deltamethod(~ x4/x3, beta, V)
attention_50_70  = beta[6]/beta[5]; se_attention_50_70  = deltamethod(~ x6/x5, beta, V)
attention_71plus = beta[8]/beta[7]; se_attention_71plus = deltamethod(~ x8/x7, beta, V)

H_fun <- function(b) c(b[4]/b[3]-b[2]/b[1], b[6]/b[5]-b[2]/b[1], b[8]/b[7]-b[2]/b[1])
p_val <- wald_test(H_fun, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention", "SSR"), "ind_FE"] = c(attention_18_34,  se_attention_18_34,
                                                    attention_35_49,  se_attention_35_49,
                                                    attention_50_70,  se_attention_50_70,
                                                    attention_71plus, se_attention_71plus,
                                                    p_val, SSR)



#### 0t wrch ####

mean_infl_tm1 <- mean(cpi_data$infl_tm1[cpi_data$a0020 == "EA19"])

##### standard model (no fixed effects) #####
m <- lm(exp_infl ~ 0 +
          d_18_34  + lag_exp_infl_18_34  + FE_tm1_18_34  + infl_tm1_X_FE_tm1_18_34  +
          d_35_49  + lag_exp_infl_35_49  + FE_tm1_35_49  + infl_tm1_X_FE_tm1_35_49  +
          d_50_70  + lag_exp_infl_50_70  + FE_tm1_50_70  + infl_tm1_X_FE_tm1_50_70  +
          d_71plus + lag_exp_infl_71plus + FE_tm1_71plus + infl_tm1_X_FE_tm1_71plus,
        data = df_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

# level
attention_18_34  = beta[3]/beta[2]   + beta[4]/beta[2]   * mean_infl_tm1
attention_35_49  = beta[7]/beta[6]   + beta[8]/beta[6]   * mean_infl_tm1
attention_50_70  = beta[11]/beta[10] + beta[12]/beta[10] * mean_infl_tm1
attention_71plus = beta[15]/beta[14] + beta[16]/beta[14] * mean_infl_tm1

se_attention_18_34  = deltamethod(~ x3/x2   + (x4/x2)   * mean_infl_tm1, beta, V)
se_attention_35_49  = deltamethod(~ x7/x6   + (x8/x6)   * mean_infl_tm1, beta, V)
se_attention_50_70  = deltamethod(~ x11/x10 + (x12/x10) * mean_infl_tm1, beta, V)
se_attention_71plus = deltamethod(~ x15/x14 + (x16/x14) * mean_infl_tm1, beta, V)

# slope
slope_18_34  = beta[4]/beta[2];   se_slope_18_34  = deltamethod(~ x4/x2,   beta, V)
slope_35_49  = beta[8]/beta[6];   se_slope_35_49  = deltamethod(~ x8/x6,   beta, V)
slope_50_70  = beta[12]/beta[10]; se_slope_50_70  = deltamethod(~ x12/x10, beta, V)
slope_71plus = beta[16]/beta[14]; se_slope_71plus = deltamethod(~ x16/x14, beta, V)

# test same attention (at mean inflation)
H_fun_attn <- function(b) c(
  (b[7]/b[6]   + b[8]/b[6]   * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1),
  (b[11]/b[10] + b[12]/b[10] * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1),
  (b[15]/b[14] + b[16]/b[14] * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1)
)
p_val_attn <- wald_test(H_fun_attn, beta, V)

# test same slope
H_fun_slope <- function(b) c(b[8]/b[6]-b[4]/b[2], b[12]/b[10]-b[4]/b[2], b[16]/b[14]-b[4]/b[2])
p_val_slope <- wald_test(H_fun_slope, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention",
          "slope_18-34",  "se_slope_18-34",
          "slope_35-49",  "se_slope_35-49",
          "slope_50-70",  "se_slope_50-70",
          "slope_71plus", "se_slope_71plus",
          "p:same_slope",
          "SSR"), "split_intrcpt_wrch"] = c(attention_18_34,  se_attention_18_34,
                                            attention_35_49,  se_attention_35_49,
                                            attention_50_70,  se_attention_50_70,
                                            attention_71plus, se_attention_71plus,
                                            p_val_attn,
                                            slope_18_34,  se_slope_18_34,
                                            slope_35_49,  se_slope_35_49,
                                            slope_50_70,  se_slope_50_70,
                                            slope_71plus, se_slope_71plus,
                                            p_val_slope,
                                            SSR)


##### individual long term expectations #####
m <- lm(exp_infl ~ 0 +
          exp_infl_3y_pf_18_34  + lag_exp_infl_18_34  + FE_tm1_18_34  + infl_tm1_X_FE_tm1_18_34  +
          exp_infl_3y_pf_35_49  + lag_exp_infl_35_49  + FE_tm1_35_49  + infl_tm1_X_FE_tm1_35_49  +
          exp_infl_3y_pf_50_70  + lag_exp_infl_50_70  + FE_tm1_50_70  + infl_tm1_X_FE_tm1_50_70  +
          exp_infl_3y_pf_71plus + lag_exp_infl_71plus + FE_tm1_71plus + infl_tm1_X_FE_tm1_71plus,
        data = df_3y_exp_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

# level
attention_18_34  = beta[3]/beta[2]   + beta[4]/beta[2]   * mean_infl_tm1
attention_35_49  = beta[7]/beta[6]   + beta[8]/beta[6]   * mean_infl_tm1
attention_50_70  = beta[11]/beta[10] + beta[12]/beta[10] * mean_infl_tm1
attention_71plus = beta[15]/beta[14] + beta[16]/beta[14] * mean_infl_tm1

se_attention_18_34  = deltamethod(~ x3/x2   + (x4/x2)   * mean_infl_tm1, beta, V)
se_attention_35_49  = deltamethod(~ x7/x6   + (x8/x6)   * mean_infl_tm1, beta, V)
se_attention_50_70  = deltamethod(~ x11/x10 + (x12/x10) * mean_infl_tm1, beta, V)
se_attention_71plus = deltamethod(~ x15/x14 + (x16/x14) * mean_infl_tm1, beta, V)

# slope
slope_18_34  = beta[4]/beta[2];   se_slope_18_34  = deltamethod(~ x4/x2,   beta, V)
slope_35_49  = beta[8]/beta[6];   se_slope_35_49  = deltamethod(~ x8/x6,   beta, V)
slope_50_70  = beta[12]/beta[10]; se_slope_50_70  = deltamethod(~ x12/x10, beta, V)
slope_71plus = beta[16]/beta[14]; se_slope_71plus = deltamethod(~ x16/x14, beta, V)

# test same attention
H_fun_attn <- function(b) c(
  (b[7]/b[6]   + b[8]/b[6]   * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1),
  (b[11]/b[10] + b[12]/b[10] * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1),
  (b[15]/b[14] + b[16]/b[14] * mean_infl_tm1) - (b[3]/b[2] + b[4]/b[2] * mean_infl_tm1)
)
p_val_attn <- wald_test(H_fun_attn, beta, V)

# test same slope
H_fun_slope <- function(b) c(b[8]/b[6]-b[4]/b[2], b[12]/b[10]-b[4]/b[2], b[16]/b[14]-b[4]/b[2])
p_val_slope <- wald_test(H_fun_slope, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention",
          "slope_18-34",  "se_slope_18-34",
          "slope_35-49",  "se_slope_35-49",
          "slope_50-70",  "se_slope_50-70",
          "slope_71plus", "se_slope_71plus",
          "p:same_slope",
          "SSR"), "3y_intrcpt_wrch"] = c(attention_18_34,  se_attention_18_34,
                                         attention_35_49,  se_attention_35_49,
                                         attention_50_70,  se_attention_50_70,
                                         attention_71plus, se_attention_71plus,
                                         p_val_attn,
                                         slope_18_34,  se_slope_18_34,
                                         slope_35_49,  se_slope_35_49,
                                         slope_50_70,  se_slope_50_70,
                                         slope_71plus, se_slope_71plus,
                                         p_val_slope,
                                         SSR)


##### individual fixed effects #####
m <- lm(exp_infl_dm ~ 0 +
          lag_exp_infl_dm_18_34  + FE_tm1_dm_18_34  + infl_tm1_X_FE_tm1_dm_18_34  +
          lag_exp_infl_dm_35_49  + FE_tm1_dm_35_49  + infl_tm1_X_FE_tm1_dm_35_49  +
          lag_exp_infl_dm_50_70  + FE_tm1_dm_50_70  + infl_tm1_X_FE_tm1_dm_50_70  +
          lag_exp_infl_dm_71plus + FE_tm1_dm_71plus + infl_tm1_X_FE_tm1_dm_71plus,
        data = df_ind_FE_split)

SSR  = sum(resid(m)^2)

beta = m$coefficients
V    = vcovCL(m, cluster = ~ a0010)

# level
attention_18_34  = beta[2]/beta[1] + beta[3]/beta[1]   * mean_infl_tm1
attention_35_49  = beta[5]/beta[4] + beta[6]/beta[4]   * mean_infl_tm1
attention_50_70  = beta[8]/beta[7] + beta[9]/beta[7]   * mean_infl_tm1
attention_71plus = beta[11]/beta[10] + beta[12]/beta[10] * mean_infl_tm1

se_attention_18_34  = deltamethod(~ x2/x1   + (x3/x1)   * mean_infl_tm1, beta, V)
se_attention_35_49  = deltamethod(~ x5/x4   + (x6/x4)   * mean_infl_tm1, beta, V)
se_attention_50_70  = deltamethod(~ x8/x7   + (x9/x7)   * mean_infl_tm1, beta, V)
se_attention_71plus = deltamethod(~ x11/x10 + (x12/x10) * mean_infl_tm1, beta, V)

# slope
slope_18_34  = beta[3]/beta[1];   se_slope_18_34  = deltamethod(~ x3/x1,   beta, V)
slope_35_49  = beta[6]/beta[4];   se_slope_35_49  = deltamethod(~ x6/x4,   beta, V)
slope_50_70  = beta[9]/beta[7];   se_slope_50_70  = deltamethod(~ x9/x7,   beta, V)
slope_71plus = beta[12]/beta[10]; se_slope_71plus = deltamethod(~ x12/x10, beta, V)

# test same attention
H_fun_attn <- function(b) c(
  (b[5]/b[4]   + b[6]/b[4]   * mean_infl_tm1) - (b[2]/b[1] + b[3]/b[1] * mean_infl_tm1),
  (b[8]/b[7]   + b[9]/b[7]   * mean_infl_tm1) - (b[2]/b[1] + b[3]/b[1] * mean_infl_tm1),
  (b[11]/b[10] + b[12]/b[10] * mean_infl_tm1) - (b[2]/b[1] + b[3]/b[1] * mean_infl_tm1)
)
p_val_attn <- wald_test(H_fun_attn, beta, V)

# test same slope
H_fun_slope <- function(b) c(b[6]/b[4]-b[3]/b[1], b[9]/b[7]-b[3]/b[1], b[12]/b[10]-b[3]/b[1])
p_val_slope <- wald_test(H_fun_slope, beta, V)

results[c("attention_18-34",  "se_attention_18-34",
          "attention_35-49",  "se_attention_35-49",
          "attention_50-70",  "se_attention_50-70",
          "attention_71plus", "se_attention_71plus",
          "p:same_attention",
          "slope_18-34",  "se_slope_18-34",
          "slope_35-49",  "se_slope_35-49",
          "slope_50-70",  "se_slope_50-70",
          "slope_71plus", "se_slope_71plus",
          "p:same_slope",
          "SSR"), "ind_FE_wrch"] = c(attention_18_34,  se_attention_18_34,
                                     attention_35_49,  se_attention_35_49,
                                     attention_50_70,  se_attention_50_70,
                                     attention_71plus, se_attention_71plus,
                                     p_val_attn,
                                     slope_18_34,  se_slope_18_34,
                                     slope_35_49,  se_slope_35_49,
                                     slope_50_70,  se_slope_50_70,
                                     slope_71plus, se_slope_71plus,
                                     p_val_slope,
                                     SSR)


# make_tex_table(results, split_labels, file = path_result_table)
