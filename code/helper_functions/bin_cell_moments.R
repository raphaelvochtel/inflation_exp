# Per regime: matrices (rows = waves, cols = brackets) of the within-bracket location and spread that replace
# bracket midpoints. `pf` has columns a0030 and x (annual point forecast, within bounds), pooled across respondents.
# Cells with fewer than n_min forecasts fall back to the (transformed) midpoint with a uniform within-bracket
# variance w^2/12. Open brackets: median and (IQR/1.349)^2 instead of mean/variance.
# scale: "qoq" (model scale) or "ann"; spec: bracket system (bin_spec_ea / bin_spec_us).
bin_cell_moments <- function(pf, scale = c("qoq", "ann"), n_min, spec) {
  scale <- match.arg(scale)
  tr    <- if (scale == "qoq") bring_to_qoq else identity
  lapply(spec, function(sp) {
    nb <- length(sp$mid)
    d  <- pf[pf$a0030 >= sp$wave_min & pf$a0030 <= sp$wave_max, ]
    waves <- sort(unique(d$a0030))
    d$br <- if (is.null(sp$assign)) assign_bracket(d$x, sp$mag) else sp$assign(d$x)
    d$v  <- tr(d$x)
    cells <- d %>%
      group_by(a0030, br) %>%
      summarise(n = n(), m = mean(v), md = median(v), s2 = var(v), iqr = IQR(v), .groups = "drop")
    cells <- expand.grid(a0030 = waves, br = seq_len(nb)) %>%
      left_join(cells, by = c("a0030", "br")) %>%
      mutate(
        n   = coalesce(n, 0L),
        fb  = n < n_min,
        opn = br %in% c(1L, nb),
        loc = ifelse(opn, md, m),
        spr = ifelse(opn, (iqr / 1.349)^2, s2),
        mid = sp$mid[br],
        w   = sp$width[br],
        loc = ifelse(fb, tr(mid), loc),
        spr = ifelse(fb, (tr(mid + w / 2) - tr(mid - w / 2))^2 / 12, spr)
      )
    mk <- function(col) matrix(cells[[col]], nrow = length(waves), ncol = nb)
    list(waves = waves, loc = mk("loc"), spr = mk("spr"), fb = mk("fb"), n = mk("n"))
  })
}
