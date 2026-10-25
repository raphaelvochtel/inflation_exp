# Wave-level mean and predictive variance of each row of `bins` (columns a0010, a0030 and the bin columns of `spec`),
# law of total variance:  V_i = sum_b p_b (mu_b - mubar)^2 + sum_b p_b s2_b, with bracket locations/spreads from
# bin_cell_moments(). Rows with all-NA bins or less than 50 points of total mass are dropped (NA).
bin_variance_mixture <- function(bins, cells, spec) {
  bind_rows(lapply(names(spec), function(nm) {
    sp <- spec[[nm]]; ce <- cells[[nm]]
    d  <- bins[bins$a0030 >= sp$wave_min & bins$a0030 <= sp$wave_max, ]
    if (!nrow(d)) return(NULL)
    P   <- as.matrix(d[, sp$cols])
    tot <- rowSums(P, na.rm = TRUE)
    ok  <- rowSums(!is.na(P)) > 0 & tot >= 50
    P[is.na(P)] <- 0
    P   <- P / ifelse(ok, tot, NA_real_)
    wi  <- match(d$a0030, ce$waves)
    L   <- ce$loc[wi, , drop = FALSE]
    S   <- ce$spr[wi, , drop = FALSE]
    mu  <- rowSums(P * L)
    data.frame(a0010 = d$a0010, a0030 = d$a0030, mu = mu,
               v = rowSums(P * (L - mu)^2) + rowSums(P * S))
  }))
}
