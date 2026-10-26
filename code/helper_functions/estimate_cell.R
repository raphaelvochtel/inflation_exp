# One Anderson-Hsiao IV estimate on one sample (the population or one unit such as a country):
#   d_E_t ~ 0 + d_infl_tm1 [+ controls] | d_E_tm3 ~ 0 + <instrument>, SEs clustered two-way by individual (a0010) and by the
#   column `cl_wave` set in the survey scripts (EA: country-wave cell, since the regressor varies by country and wave;
#   US: wave, national CPI): shocks to expectations and the aggregate regressor are common within such a cell.
# Returns a one-row data frame (see ah_row()). Failed estimations (too few observations / singular) return NA estimates.
# The two groups of a binary split are NOT estimated with this function but jointly with estimate_stacked().
estimate_cell <- function(df_g, instrument, controls = NULL, cluster = ~a0010 + cl_wave) {
  n   <- nrow(df_g)
  ind <- n_distinct(df_g$a0010)

  fml <- as.formula(paste0("d_E_t ~ 0 + d_infl_tm1",
                           if (length(controls)) paste0(" + ", paste(controls, collapse = " + ")),
                           " | d_E_tm3 ~ 0 + ", instrument))
  m <- tryCatch(feols(fml, data = df_g, cluster = cluster, warn = FALSE, notes = FALSE),
                error = function(e) NULL)
  if (is.null(m)) return(ah_row(NA_real_, NA_real_, matrix(NA_real_, 2L, 2L), NA_real_, n, ind))

  nm <- c("fit_d_E_tm3", "d_infl_tm1")
  f_stat <- tryCatch({
    val <- fitstat(m, "ivwald")[[1L]][["stat"]]   # first-stage Wald F with the model's clustered vcov ("ivf" is the classical F)
    if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
  }, error = function(e) NA_real_)
  ah_row(as.numeric(coef(m)[nm[1L]]), as.numeric(coef(m)[nm[2L]]), vcov(m)[nm, nm], f_stat, n, ind)
}
