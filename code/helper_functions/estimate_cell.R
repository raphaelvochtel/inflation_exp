# One Anderson-Hsiao IV estimate on one sample (population or one group):
#   d_E_t ~ 0 + d_infl_tm1 [+ controls] | d_E_tm3 ~ 0 + <instrument>, SEs clustered two-way by individual (a0010) and by the
#   column `cl_wave` set in the survey scripts (EA: country-wave cell, since the regressor varies by country and wave;
#   US: wave, national CPI): shocks to expectations and the aggregate regressor are common within such a cell.
# Returns a one-row data frame: c1, c2 (+ SEs and covariance), gamma = c2/(c1+c2), rho = c1+c2 (delta-method SEs),
# first-stage F, n, individuals. Failed estimations (too few observations / singular) return NA estimates.
estimate_cell <- function(df_g, instrument, controls = NULL, cluster = ~a0010 + cl_wave) {
  na_row <- data.frame(c1 = NA_real_, se_c1 = NA_real_, c2 = NA_real_, se_c2 = NA_real_, cov_c1c2 = NA_real_,
                       gamma = NA_real_, se_gamma = NA_real_, rho = NA_real_, se_rho = NA_real_,
                       f_stat = NA_real_, n = nrow(df_g), individuals = n_distinct(df_g$a0010))

  fml <- as.formula(paste0("d_E_t ~ 0 + d_infl_tm1",
                           if (length(controls)) paste0(" + ", paste(controls, collapse = " + ")),
                           " | d_E_tm3 ~ 0 + ", instrument))
  m <- tryCatch(feols(fml, data = df_g, cluster = cluster, warn = FALSE, notes = FALSE),
                error = function(e) NULL)
  if (is.null(m)) return(na_row)

  nm <- c("fit_d_E_tm3", "d_infl_tm1")
  c1 <- as.numeric(coef(m)[nm[1L]])
  c2 <- as.numeric(coef(m)[nm[2L]])
  V  <- vcov(m)[nm, nm]
  g  <- c(-c2, c1) / (c1 + c2)^2

  data.frame(
    c1 = c1, se_c1 = sqrt(V[1L, 1L]), c2 = c2, se_c2 = sqrt(V[2L, 2L]), cov_c1c2 = V[1L, 2L],
    gamma = c2 / (c1 + c2), se_gamma = sqrt(as.numeric(t(g) %*% V %*% g)),
    rho = c1 + c2, se_rho = sqrt(sum(V)),
    f_stat = tryCatch({
      val <- fitstat(m, "ivwald")[[1L]][["stat"]]   # first-stage Wald F with the model's clustered vcov ("ivf" is the classical F)
      if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
    }, error = function(e) NA_real_),
    n = nrow(df_g), individuals = n_distinct(df_g$a0010)
  )
}
