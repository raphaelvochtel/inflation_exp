# Full estimation block: population row + every group of every (binary) split, for each instrument.
#   df         estimation sample (AH variables + group variables with codes 1 / 2)
#   sigma_ind  individual sigma_pi^2 (columns a0010, sigma_pi_sq_i); group sigma = mean over the group's individuals
#   splits     split names (`<split>_var` must be a column of df); NULL / character(0): population row only
#   instruments  named character vector, names = spec labels (iv9 = main, iv6 = "false" iv6 on the same sample)
#   controls   additional exogenous regressors (e.g. "d_log_tenure")
#   sigma_raw  raw observation-level variances with a `cl_wave` column; with sigma_se = "pigeonhole" (master) the SEs of the group
#              means of sigma and of their differences come from the two-way pigeonhole bootstrap, otherwise sd / sqrt(n)
# lambda = 2 * c1 * (c1 + c2) * sigma; delta-method SE from the clustered c1, c2 covariance plus the variance of sigma
# (se_sigma), with zero covariance between sigma and (c1, c2) assumed.
# Returns list(est = long data frame (spec, split, label, group, estimates ...),
#              tests = per (spec, split): d_<x> = group 1 - group 2, x in gamma, rho, c1, c2, lambda, sigma, and p_sigma).
# No p-values for the AH-IV quantities: with wave clustering the group estimates are correlated (common wave shocks), so the
# zero-covariance difference test is invalid; a valid test needs a stacked, fully interacted IV system.
estimate_spec <- function(df, sigma_ind, splits = binary_splits, labels = binary_labels,
                          instruments = c(iv9 = "E_tm9", iv6 = "E_tm6"), controls = NULL,
                          population = TRUE, sigma_raw = NULL) {
  cells <- list()
  if (population)
    cells[[1L]] <- list(split = "population", label = "combined", group = NA_integer_, d = df)
  for (s in splits) {
    sv  <- paste0(s, "_var")
    lab <- unname(labels[[sv]])
    for (i in seq_along(lab))
      cells[[length(cells) + 1L]] <- list(split = s, label = lab[i], group = i,
                                          d = df[!is.na(df[[sv]]) & df[[sv]] == i, ])
  }

  boot <- if (identical(sigma_se, "pigeonhole") && !is.null(sigma_raw))
    sigma_pigeonhole(sigma_raw, lapply(cells, function(cl) unique(cl$d$a0010))) else NULL

  est <- bind_rows(lapply(names(instruments), function(sp) {
    bind_rows(lapply(seq_along(cells), function(ci) {
      cl    <- cells[[ci]]
      r     <- estimate_cell(cl$d, instruments[[sp]], controls)
      sg    <- sigma_ind$sigma_pi_sq_i[sigma_ind$a0010 %in% cl$d$a0010]
      sigma <- mean(sg)
      se_sigma <- if (is.null(boot)) sd(sg) / sqrt(length(sg)) else boot$se[ci]
      V     <- matrix(c(r$se_c1^2, r$cov_c1c2, r$cov_c1c2, r$se_c2^2), 2L)
      gl    <- c(2 * (2 * r$c1 + r$c2) * sigma, 2 * r$c1 * sigma)
      cbind(
        data.frame(spec = sp, split = cl$split, label = cl$label, group = cl$group,
                   stringsAsFactors = FALSE),
        r[c("c1", "se_c1", "c2", "se_c2", "cov_c1c2", "gamma", "se_gamma", "rho", "se_rho", "f_stat")],
        data.frame(sigma = sigma, se_sigma = se_sigma,
                   lambda    = 2 * r$c1 * (r$c1 + r$c2) * sigma,
                   se_lambda = sqrt(as.numeric(t(gl) %*% V %*% gl) + (2 * r$c1 * (r$c1 + r$c2) * se_sigma)^2)),
        r[c("n", "individuals")]
      )
    }))
  }))

  tests <- bind_rows(lapply(names(instruments), function(sp) {
    bind_rows(lapply(splits, function(s) {
      e <- est[est$spec == sp & est$split == s, ]
      e <- e[order(e$group), ]
      if (nrow(e) != 2L) return(NULL)
      sv    <- paste0(s, "_var")
      sig_g <- df %>%
        distinct(a0010, g = .data[[sv]]) %>%
        filter(!is.na(g)) %>%
        inner_join(sigma_ind, by = "a0010")
      p_sigma <- if (n_distinct(sig_g$g) == 2L)
        anova(lm(sigma_pi_sq_i ~ factor(g), data = sig_g))[1, "Pr(>F)"] else NA_real_
      out <- data.frame(spec = sp, split = s, stringsAsFactors = FALSE)
      for (x in list(c("gamma", "se_gamma"), c("rho", "se_rho"), c("c1", "se_c1"),
                     c("c2", "se_c2"), c("lambda", "se_lambda"))) {
        out[[paste0("d_", x[1L])]] <- e[[x[1L]]][1L] - e[[x[1L]]][2L]
      }
      out$d_sigma <- e$sigma[1L] - e$sigma[2L]
      if (!is.null(boot)) {   # bootstrap SE of the difference (group means are correlated through common waves)
        ci   <- which(vapply(cells, function(cl) identical(cl$split, s), logical(1L)))
        se_d <- sd(boot$draws[, ci[2L]] - boot$draws[, ci[1L]], na.rm = TRUE)
        out$se_d_sigma <- se_d
        p_sigma <- 2 * pnorm(-abs(out$d_sigma / se_d))
      }
      out$p_sigma <- p_sigma
      out
    }))
  }))

  list(est = est, tests = tests)
}
