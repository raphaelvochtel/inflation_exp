# One-row result of an Anderson-Hsiao IV estimate: c1, c2 (+ SEs and covariance), gamma = c2/(c1+c2), rho = c1+c2
# (delta-method SEs from the 2 x 2 covariance matrix V of (c1, c2)), first-stage F, n, individuals.
# NA inputs (failed estimation) give an NA row. Used by estimate_cell() and estimate_stacked().
ah_row <- function(c1, c2, V, f_stat, n, individuals) {
  g <- c(-c2, c1) / (c1 + c2)^2
  data.frame(
    c1 = c1, se_c1 = sqrt(V[1L, 1L]), c2 = c2, se_c2 = sqrt(V[2L, 2L]), cov_c1c2 = V[1L, 2L],
    gamma = c2 / (c1 + c2), se_gamma = sqrt(as.numeric(t(g) %*% V %*% g)),
    rho = c1 + c2, se_rho = sqrt(sum(V)),
    f_stat = f_stat, n = n, individuals = individuals
  )
}
