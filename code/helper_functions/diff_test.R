# Test of equality of an estimate across two mutually exclusive groups (independent estimates, so no covariance term).
# Returns c(diff = x1 - x2, z, p) with a two-sided normal p-value.
diff_test <- function(x1, se1, x2, se2) {
  d <- x1 - x2
  z <- d / sqrt(se1^2 + se2^2)
  c(diff = d, z = z, p = 2 * pnorm(-abs(z)))
}
