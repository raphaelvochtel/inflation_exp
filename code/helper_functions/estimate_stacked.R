# Anderson-Hsiao IV for BOTH groups of a binary split in ONE stacked, fully interacted regression (no intercepts):
#   d_E_t = sum_g 1{g} * (c1^g * d_E_tm3 + c2^g * d_infl_tm1 [+ b^g * controls]) + u,   d_E_tm3 instrumented by 1{g} * <instrument>.
# The groups are disjoint and every term is interacted with the group indicator, so the point estimates and the within-group
# blocks of the covariance matrix equal those of two separate regressions (estimate_cell()); the stacked fit additionally gives the
# cross-group covariance (common wave shocks under the two-way clustering), which the test of equal group estimates needs.
#   d2        rows of both groups; group  integer vector (1 / 2) aligned with d2
#   cluster   one-sided formula of the cluster variables (columns of d2)
# Returns list(rows = two-row data frame in the format of ah_row() (group 1, group 2),
#              V    = 4 x 4 clustered covariance matrix of (c1^1, c2^1, c1^2, c2^2)).
# F = first-stage cluster-robust Wald F of the group's own instrument (fitstat "ivwald", one stat per endogenous regressor).
# Failed estimation: NA rows and NA matrix.
estimate_stacked <- function(d2, group, instrument, controls = NULL, cluster = ~a0010 + cl_wave) {
  n   <- tabulate(group, 2L)
  ind <- vapply(1:2, function(g) n_distinct(d2$a0010[group == g]), integer(1L))
  na_rows <- bind_rows(lapply(1:2, function(g)
    ah_row(NA_real_, NA_real_, matrix(NA_real_, 2L, 2L), NA_real_, n[g], ind[g])))
  fail <- list(rows = na_rows, V = matrix(NA_real_, 4L, 4L))

  # stacked variables: <role>_g1, <role>_g2 (role: E endogenous, Z instrument, P inflation change, C<k> controls)
  src <- c(E = "d_E_tm3", Z = instrument, P = "d_infl_tm1",
           if (length(controls)) setNames(controls, paste0("C", seq_along(controls))))
  d   <- as.data.frame(d2[, unique(c("d_E_t", all.vars(cluster))), drop = FALSE])
  for (g in 1:2) for (v in names(src)) d[[paste0(v, "_g", g)]] <- (group == g) * d2[[src[[v]]]]

  exog <- c(paste0("P_g", 1:2),
            if (length(controls)) as.vector(outer(paste0("C", seq_along(controls)), paste0("_g", 1:2), paste0)))
  fml  <- as.formula(paste0("d_E_t ~ 0 + ", paste(exog, collapse = " + "),
                            " | E_g1 + E_g2 ~ 0 + Z_g1 + Z_g2"))
  m <- tryCatch(feols(fml, data = d, cluster = cluster, warn = FALSE, notes = FALSE), error = function(e) NULL)
  if (is.null(m)) return(fail)

  nm <- c("fit_E_g1", "P_g1", "fit_E_g2", "P_g2")   # = c1^1, c2^1, c1^2, c2^2
  if (!all(nm %in% names(coef(m)))) return(fail)
  V  <- vcov(m)[nm, nm]
  fs <- tryCatch(fitstat(m, "ivwald"), error = function(e) NULL)
  f_of <- function(g) tryCatch({
    k   <- grep(paste0("E_g", g, "$"), names(fs))   # list names end with the endogenous variable
    val <- fs[[if (length(k) == 1L) k else g]][["stat"]]
    if (is.null(val) || !length(val)) NA_real_ else as.numeric(val)
  }, error = function(e) NA_real_)

  th <- as.numeric(coef(m)[nm])
  list(rows = bind_rows(lapply(1:2, function(g) {
         i <- 2L * g - 1L
         ah_row(th[i], th[i + 1L], V[i:(i + 1L), i:(i + 1L)], f_of(g), n[g], ind[g])
       })),
       V = unname(V))
}
