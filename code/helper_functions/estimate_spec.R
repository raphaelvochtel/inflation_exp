# Full estimation block: population row + every group of every (binary) split, for each instrument.
#   df         estimation sample (AH variables + group variables with codes 1 / 2)
#   sigma_ind  individual sigma_pi^2 (columns a0010, sigma_pi_sq_i); group sigma = mean over the group's individuals
#   splits     split names (`<split>_var` must be a column of df); NULL / character(0): population row only
#   instruments  named character vector, names = spec labels (iv9 = main, iv6 = "false" iv6 on the same sample)
#   controls   additional exogenous regressors (e.g. "d_log_tenure")
# lambda = 2 * c1 * (c1 + c2) * sigma (sigma treated as a plug-in constant, delta-method SE from the c1, c2 covariance).
# Returns list(est = long data frame (spec, split, label, group, estimates ...),
#              tests = per (spec, split): d_<x> = group 1 - group 2 and p_<x>, x in gamma, rho, c1, c2, lambda, sigma).
estimate_spec <- function(df, sigma_ind, splits = binary_splits, labels = binary_labels,
                          instruments = c(iv9 = "E_tm9", iv6 = "E_tm6"), controls = NULL,
                          population = TRUE) {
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

  est <- bind_rows(lapply(names(instruments), function(sp) {
    bind_rows(lapply(cells, function(cl) {
      r     <- estimate_cell(cl$d, instruments[[sp]], controls)
      sg    <- sigma_ind$sigma_pi_sq_i[sigma_ind$a0010 %in% cl$d$a0010]
      sigma <- mean(sg)
      se_sigma <- sd(sg) / sqrt(length(sg))
      V     <- matrix(c(r$se_c1^2, r$cov_c1c2, r$cov_c1c2, r$se_c2^2), 2L)
      gl    <- c(2 * (2 * r$c1 + r$c2) * sigma, 2 * r$c1 * sigma)
      cbind(
        data.frame(spec = sp, split = cl$split, label = cl$label, group = cl$group,
                   stringsAsFactors = FALSE),
        r[c("c1", "se_c1", "c2", "se_c2", "cov_c1c2", "gamma", "se_gamma", "rho", "se_rho", "f_stat")],
        data.frame(sigma = sigma, se_sigma = se_sigma,
                   lambda    = 2 * r$c1 * (r$c1 + r$c2) * sigma,
                   se_lambda = sqrt(as.numeric(t(gl) %*% V %*% gl))),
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
        dt <- diff_test(e[[x[1L]]][1L], e[[x[2L]]][1L], e[[x[1L]]][2L], e[[x[2L]]][2L])
        out[[paste0("d_", x[1L])]] <- dt[["diff"]]
        out[[paste0("p_", x[1L])]] <- dt[["p"]]
      }
      out$d_sigma <- e$sigma[1L] - e$sigma[2L]
      out$p_sigma <- p_sigma
      out
    }))
  }))

  list(est = est, tests = tests)
}
