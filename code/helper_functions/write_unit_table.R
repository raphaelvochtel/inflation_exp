# Joint table of the country (EA) / region (US) robustness: one column per unit, EA columns left, US columns right.
#   unit_ea, unit_us: estimate_by_unit() output (spec iv9, split "population", column `unit`)
write_unit_table <- function(unit_ea, unit_us, period_ea, period_us, file, caption, label, note = NULL) {
  mk <- function(est, top, period) lapply(unique(est$unit), function(u)
    list(top = top, header = u, row = est[est$unit == u, ][1L, ], period = period))
  cols <- c(mk(unit_ea, "EA", period_ea), mk(unit_us, "US", period_us))
  make_joint_tex_table(cols, file = file, caption = caption, label = label, note = note, resize = TRUE)
}
