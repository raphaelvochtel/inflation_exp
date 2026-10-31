# Full estimation block: population row + both groups of every binary split, for each instrument.
#   df         estimation sample (AH variables + group variables with codes 1 / 2)
#   sigma_ind  individual sigma_pi^2 (columns a0010, sigma_pi_sq_i); group sigma = mean over the group's individuals
#   splits     split names (`<split>_var` must be a column of df); NULL / character(0): population row only
#   instruments  named character vector, names = spec labels (iv9 = main, iv6 = "false" iv6 on the same sample)
#   controls   additional exogenous regressors (e.g. "d_log_tenure")
#   sigma_raw  raw observation-level variances with a `cl_wave` column; with sigma_se = "pigeonhole" (master) the SEs of the group
#              means of sigma and their covariance come from the two-way pigeonhole bootstrap, otherwise sd / sqrt(n) (independent groups)
#   sigma_value, sigma_stat  observation-level column of sigma_raw and per-respondent statistic of the bootstrap (sigma_pigeonhole());
#              default: median of the bin-based sigma_pi_sq_qoq; rounding stand-in: "sigma_round_obs" and "mean"
#   cluster   one-sided formula of the cluster variables of the IV standard errors (default: two-way, individual and `cl_wave`);
#              `~a0010` = individual only (then leave sigma_raw = NULL: respondents independent, naive SEs of sigma, consistent
#              with the clustering)
# The population row is a single IV regression (estimate_cell()); the two groups of a split are estimated JOINTLY in one stacked,
# fully interacted IV regression (estimate_stacked(): same estimates as two separate regressions, plus the cross-group covariance).
# lambda = 2 * c1 * (c1 + c2) * sigma; delta-method SE from the clustered c1, c2 covariance plus the variance of sigma
# (se_sigma), with zero covariance between sigma and (c1, c2) assumed.
# nu = perceived innovation variance sigma_nu^2 = sigma * (1 - c1 * (c1 + c2)) (Riccati fixed point sigma = rho^2 (1 - gamma) sigma +
#      sigma_nu^2 with rho^2 (1 - gamma) = c1 (c1 + c2); holds for any gamma, needs no optimality; at optimal attention it equals
#      sigma - lambda / 2), eps = implied signal-noise variance sigma_eps^2 = sigma * (1 - gamma) / gamma = sigma * c1 / c2. Same
#      delta method / zero-covariance assumption as lambda; negative nu if rho^2 (1 - gamma) > 1, eps blows up as c2 -> 0.
# Returns list(est = long data frame (spec, split, label, group, estimates ...),
#              tests = per (spec, split): d_<x> = group 1 - group 2 for x in gamma, rho, c1, c2, lambda, sigma, nu, eps, and for
#                      x in gamma, rho, sigma, lambda, nu, eps the SE of the difference (se_d_<x>) and the two-sided normal p-value p_<x>.
#              The SE of d_gamma, d_rho, d_lambda, d_nu, d_eps uses the joint clustered covariance matrix of (c1^1, c2^1, c1^2, c2^2)
#              from the stacked fit (delta method); d_lambda, d_nu, d_eps and d_sigma add the covariance matrix of the two group means
#              of sigma.)
estimate_spec <- function(df, sigma_ind, splits = binary_splits, labels = binary_labels,
                          instruments = c(iv9 = "E_tm9", iv6 = "E_tm6"), controls = NULL,
                          population = TRUE, sigma_raw = NULL, cluster = ~a0010 + cl_wave,
                          sigma_value = "sigma_pi_sq_qoq", sigma_stat = "median") {
  cells <- list()
  if (population)
    cells[[1L]] <- list(split = "population", label = "combined", group = NA_integer_, d = df)
  for (s in splits) {
    sv  <- paste0(s, "_var")
    lab <- unname(labels[[sv]])
    stopifnot(length(lab) == 2L)   # binary splits only
    for (i in seq_along(lab))
      cells[[length(cells) + 1L]] <- list(split = s, label = lab[i], group = i,
                                          d = df[!is.na(df[[sv]]) & df[[sv]] == i, ])
  }

  boot <- if (identical(sigma_se, "pigeonhole") && !is.null(sigma_raw))
    sigma_pigeonhole(sigma_raw, lapply(cells, function(cl) unique(cl$d$a0010)), value = sigma_value, stat = sigma_stat) else NULL

  # AH-IV estimates of every cell (one row each) and, per split, the 4 x 4 joint covariance matrix of the stacked fit
  fits <- lapply(instruments, function(ins) {
    rows <- vector("list", length(cells))
    Vs   <- list()
    if (population) rows[[1L]] <- estimate_cell(df, ins, controls, cluster)
    for (s in splits) {
      sv <- paste0(s, "_var")
      d2 <- df[!is.na(df[[sv]]), ]
      st <- estimate_stacked(d2, d2[[sv]], ins, controls, cluster)
      ci <- which(vapply(cells, function(cl) identical(cl$split, s), logical(1L)))
      rows[ci] <- list(st$rows[1L, ], st$rows[2L, ])
      Vs[[s]]  <- st$V
    }
    list(rows = rows, V = Vs)
  })

  est <- bind_rows(lapply(names(instruments), function(sp) {
    bind_rows(lapply(seq_along(cells), function(ci) {
      cl    <- cells[[ci]]
      r     <- fits[[sp]]$rows[[ci]]
      sg    <- sigma_ind$sigma_pi_sq_i[sigma_ind$a0010 %in% cl$d$a0010]
      sigma <- mean(sg)
      se_sigma <- if (is.null(boot)) sd(sg) / sqrt(length(sg)) else boot$se[ci]
      V     <- matrix(c(r$se_c1^2, r$cov_c1c2, r$cov_c1c2, r$se_c2^2), 2L)
      gl    <- c(2 * (2 * r$c1 + r$c2) * sigma, 2 * r$c1 * sigma)
      gn    <- c(-(2 * r$c1 + r$c2) * sigma, -r$c1 * sigma)      # gradient of nu in (c1, c2)
      ge    <- c(sigma / r$c2, -r$c1 * sigma / r$c2^2)           # gradient of eps in (c1, c2)
      cbind(
        data.frame(spec = sp, split = cl$split, label = cl$label, group = cl$group,
                   stringsAsFactors = FALSE),
        r[c("c1", "se_c1", "c2", "se_c2", "cov_c1c2", "gamma", "se_gamma", "rho", "se_rho", "f_stat")],
        data.frame(sigma = sigma, se_sigma = se_sigma,
                   lambda    = 2 * r$c1 * (r$c1 + r$c2) * sigma,
                   se_lambda = sqrt(as.numeric(t(gl) %*% V %*% gl) + (2 * r$c1 * (r$c1 + r$c2) * se_sigma)^2),
                   nu        = sigma * (1 - r$c1 * (r$c1 + r$c2)),
                   se_nu     = sqrt(as.numeric(t(gn) %*% V %*% gn) + ((1 - r$c1 * (r$c1 + r$c2)) * se_sigma)^2),
                   eps       = sigma * r$c1 / r$c2,
                   se_eps    = sqrt(as.numeric(t(ge) %*% V %*% ge) + (r$c1 / r$c2 * se_sigma)^2)),
        r[c("n", "individuals")]
      )
    }))
  }))

  # Group 1 - group 2 differences. Parameter vector (c1^1, c2^1, c1^2, c2^2, sigma^1, sigma^2); covariance matrix =
  # blockdiag(joint IV covariance of the stacked fit, covariance of the two group means of sigma); zero covariance between
  # sigma and the IV coefficients assumed (as in se_lambda).
  tests <- bind_rows(lapply(names(instruments), function(sp) {
    bind_rows(lapply(splits, function(s) {
      ci <- which(vapply(cells, function(cl) identical(cl$split, s), logical(1L)))
      e  <- est[est$spec == sp & est$split == s, ]
      e  <- e[order(e$group), ]
      a  <- e[1L, ]; b <- e[2L, ]
      Vs <- if (is.null(boot)) diag(e$se_sigma^2, 2L) else cov(boot$draws[, ci], use = "pairwise.complete.obs")
      Vf <- matrix(0, 6L, 6L)
      Vf[1:4, 1:4] <- fits[[sp]]$V[[s]]
      Vf[5:6, 5:6] <- Vs
      dgam <- function(r) c(-r$c2, r$c1) / (r$c1 + r$c2)^2
      dlam <- function(r) c(2 * (2 * r$c1 + r$c2) * r$sigma, 2 * r$c1 * r$sigma)
      dnu  <- function(r) c(-(2 * r$c1 + r$c2) * r$sigma, -r$c1 * r$sigma)
      deps <- function(r) c(r$sigma / r$c2, -r$c1 * r$sigma / r$c2^2)
      grad <- list(
        gamma  = c(dgam(a), -dgam(b), 0, 0),
        rho    = c(1, 1, -1, -1, 0, 0),
        sigma  = c(0, 0, 0, 0, 1, -1),
        lambda = c(dlam(a), -dlam(b), 2 * a$c1 * (a$c1 + a$c2), -2 * b$c1 * (b$c1 + b$c2)),
        nu     = c(dnu(a), -dnu(b), 1 - a$c1 * (a$c1 + a$c2), -(1 - b$c1 * (b$c1 + b$c2))),
        eps    = c(deps(a), -deps(b), a$c1 / a$c2, -b$c1 / b$c2)
      )
      out <- data.frame(spec = sp, split = s, stringsAsFactors = FALSE)
      for (x in c("gamma", "rho", "c1", "c2", "lambda", "sigma", "nu", "eps")) out[[paste0("d_", x)]] <- e[[x]][1L] - e[[x]][2L]
      for (x in names(grad)) {
        se_d <- sqrt(as.numeric(t(grad[[x]]) %*% Vf %*% grad[[x]]))
        out[[paste0("se_d_", x)]] <- se_d
        out[[paste0("p_", x)]]    <- 2 * pnorm(-abs(out[[paste0("d_", x)]] / se_d))
      }
      out
    }))
  }))

  list(est = est, tests = tests)
}
