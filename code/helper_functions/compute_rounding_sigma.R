# Rounding-based stand-in for sigma_pi^2 (robustness), following the rounding logic of Binder (2017): a respondent who
# rounds the 12m-ahead point forecast to a coarse grid is presumed less certain about future inflation. Per individual,
# the share of non-zero answers divisible by each grid value (0.5, 1, 2, 2.5, 5, 10, 20) is corrected for double counting
# across grid levels; the implied variance is the uniform-interval variance sum_g corr_g * (qoq(g)^2 / 12).
# NOTE: reinterpretation of the individual rounding-propensity / implied-variance computation of the pre-decomposition
# pipeline (there a measurement-error variance for AH-IV bias correction) -- to be flagged as such in the text. Rounding
# also correlates with numeracy, which could drive lambda_tilde rather than sigma_pi^2.
# pf: raw (unwinsorized) point forecasts of the individuals of the estimation sample, annual %: a0010, x.
# Returns one row per individual: raw (p_*) and corrected (corr_*) propensities and sigma_pi_sq_i (the stand-in).
compute_rounding_sigma <- function(pf) {
  pf %>%
    transmute(
      a0010,
      round_to_0_5 = ifelse(x != 0 & x %% 0.5 == 0, 1, 0),
      round_to_1   = ifelse(x != 0 & x %% 1   == 0, 1, 0),
      round_to_2   = ifelse(x != 0 & x %% 2   == 0, 1, 0),
      round_to_2_5 = ifelse(x != 0 & x %% 2.5 == 0, 1, 0),
      round_to_5   = ifelse(x != 0 & x %% 5   == 0, 1, 0),
      round_to_10  = ifelse(x != 0 & x %% 10  == 0, 1, 0),
      round_to_20  = ifelse(x != 0 & x %% 20  == 0, 1, 0)
    ) %>%
    group_by(a0010) %>%
    summarise(
      p_0_5 = mean(round_to_0_5, na.rm = TRUE),
      p_1   = mean(round_to_1,   na.rm = TRUE),
      p_2   = mean(round_to_2,   na.rm = TRUE),
      p_2_5 = mean(round_to_2_5, na.rm = TRUE),
      p_5   = mean(round_to_5,   na.rm = TRUE),
      p_10  = mean(round_to_10,  na.rm = TRUE),
      p_20  = mean(round_to_20,  na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      # corrected propensities remove double counting (a value divisible by 10 is also divisible by 5, 2, 1, 0.5)
      corr_0_5 = p_0_5 - p_1   - p_2_5 + p_5,
      corr_1   = p_1   - p_2   - p_5   + p_10,
      corr_2   = p_2   - p_10,
      corr_2_5 = p_2_5 - p_5,
      corr_5   = p_5   - p_10,
      corr_10  = p_10  - p_20,
      corr_20  = p_20,
      sigma_pi_sq_i = corr_0_5 * (bring_to_qoq(0.5)^2 / 12) +
                      corr_1   * (bring_to_qoq(1)^2   / 12) +
                      corr_2   * (bring_to_qoq(2)^2   / 12) +
                      corr_2_5 * (bring_to_qoq(2.5)^2 / 12) +
                      corr_5   * (bring_to_qoq(5)^2   / 12) +
                      corr_10  * (bring_to_qoq(10)^2  / 12) +
                      corr_20  * (bring_to_qoq(20)^2  / 12)
    ) %>%
    filter(!is.na(sigma_pi_sq_i))
}

# Answer-level counterpart of the stand-in, for the pigeonhole bootstrap of its group means (sigma_pigeonhole(stat = "mean")).
# The corrected propensities are linear in the rounding indicators, so a respondent's stand-in is the mean over his / her
# non-missing answers of z = uniform-interval variance qoq(g)^2 / 12 of the coarsest grid g the answer lies on (0 for an answer of
# 0 or off the grid); the weighted mean over the answers of the drawn cells is the stand-in recomputed in a bootstrap draw.
# pf: a0010, x (as for compute_rounding_sigma()) plus any further columns (the cell column is added by the caller).
# Returns pf without missing answers and the answer-level variance `sigma_round_obs`.
rounding_sigma_obs <- function(pf) {
  pf <- pf[!is.na(pf$x), ]
  on <- function(k) as.numeric(pf$x != 0 & pf$x %% k == 0)
  i0_5 <- on(0.5); i1 <- on(1); i2 <- on(2); i2_5 <- on(2.5); i5 <- on(5); i10 <- on(10); i20 <- on(20)
  pf$sigma_round_obs <-
    (i0_5 - i1 - i2_5 + i5) * (bring_to_qoq(0.5)^2 / 12) +
    (i1 - i2 - i5 + i10)    * (bring_to_qoq(1)^2   / 12) +
    (i2 - i10)              * (bring_to_qoq(2)^2   / 12) +
    (i2_5 - i5)             * (bring_to_qoq(2.5)^2 / 12) +
    (i5 - i10)              * (bring_to_qoq(5)^2   / 12) +
    (i10 - i20)             * (bring_to_qoq(10)^2  / 12) +
    i20                     * (bring_to_qoq(20)^2  / 12)
  pf
}
