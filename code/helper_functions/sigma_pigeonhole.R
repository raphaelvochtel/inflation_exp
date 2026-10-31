# Two-way pigeonhole bootstrap for the group means of sigma_pi^2 (mean over respondents of the respondent's median of the
# observation-level predictive variances). Same dependence structure as the two-way clustering of the AH-IV estimates:
# respondents and survey-wave cells (`cl_wave`: EA country-wave cell, US wave) are resampled independently with replacement;
# observation (i, t) enters with weight a_i * b_t (a_i, b_t = draw counts of respondent i and cell t). Every draw recomputes the
# weighted respondent medians and the group means; respondents with weight 0 drop out of that draw (Owen 2007; Menzel 2021).
#   sigma_raw  one row per raw observation: a0010, cl_wave, sigma_pi_sq_qoq (element `raw` of compute_sigma_ind())
#   cell_ids   list with one vector of respondent ids per cell (population, groups, ...)
#   B, seed    number of draws (master: B_sigma) and seed; the global RNG state is restored afterwards
#   value, stat  observation-level column and per-respondent statistic: the default (median of sigma_pi_sq_qoq) is the bin-based
#              sigma; stat = "mean" with value = "sigma_round_obs" (rounding_sigma_obs()) is the rounding-based stand-in, whose
#              respondent value is a mean over the answers, so a draw takes the weighted mean over the answers of the drawn cells
# Returns list(se = SD of the bootstrap draws per cell, draws = B x cells matrix of bootstrapped group means).
sigma_pigeonhole <- function(sigma_raw, cell_ids, B = B_sigma, seed = boot_seed,
                             value = "sigma_pi_sq_qoq", stat = c("median", "mean")) {
  stat <- match.arg(stat)
  if (exists(".Random.seed", envir = globalenv())) {
    old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  }
  set.seed(seed)

  ids <- sort(unique(sigma_raw$a0010))
  cl  <- sort(unique(sigma_raw$cl_wave))
  N   <- length(ids)
  G   <- length(cl)
  o   <- order(match(sigma_raw$a0010, ids), sigma_raw[[value]])          # rows sorted by respondent, then by value
  ii  <- match(sigma_raw$a0010, ids)[o]
  gi  <- match(sigma_raw$cl_wave, cl)[o]
  v   <- sigma_raw[[value]][o]
  last  <- cumsum(tabulate(ii, N))
  first <- c(0L, last[-N])                                               # row offset before each respondent's first row
  member <- vapply(cell_ids, function(x) as.numeric(ids %in% x), numeric(N))

  draws <- matrix(NA_real_, B, length(cell_ids))
  for (r in seq_len(B)) {
    a    <- tabulate(sample.int(N, N, replace = TRUE), N)
    b    <- tabulate(sample.int(G, G, replace = TRUE), G)
    w    <- b[gi]
    cs   <- cumsum(w)
    base <- c(0, cs)[first + 1L]                                         # cumulative weight before the respondent
    tot  <- cs[last] - base
    if (stat == "median") {
      ok   <- which(w > 0 & cs - base[ii] >= tot[ii] / 2)                # weighted (lower) median: first row reaching half
      pick <- ok[!duplicated(ii[ok])]
      mf   <- rep(NA_real_, N)
      mf[ii[pick]] <- v[pick]
    } else {
      cz <- cumsum(w * v)
      mf <- ifelse(tot > 0, (cz[last] - c(0, cz)[first + 1L]) / tot, NA_real_)   # weighted mean over the drawn cells' answers
    }
    aw   <- a * !is.na(mf)
    mf[is.na(mf)] <- 0
    draws[r, ] <- crossprod(member, aw * mf) / crossprod(member, aw)
  }
  list(se = apply(draws, 2L, sd, na.rm = TRUE), draws = draws)
}
