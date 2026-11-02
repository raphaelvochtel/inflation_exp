# Joint table of the country robustness: one column per EA country (DE, IT, FR, ES, Rest of EA), the US national
# population estimate as the last column.
#   unit_ea: estimate_by_unit() output (spec iv9, split "population", column `unit`)
#   est_us:  long US estimates of the main specification (estimate_spec()$est restricted to iv9), for the EA sample period
#            (res_US$eaperiod); its population row is the US column
write_unit_table <- function(unit_ea, est_us, period_ea, period_us, file, caption, label, note = NULL, placement = "!ht") {
  ea <- lapply(unique(unit_ea$unit), function(u)
    list(top = "EA", header = u, row = unit_ea[unit_ea$unit == u, ][1L, ], period = period_ea))
  us <- list(top = "US", header = "National",
             row = est_us[est_us$split == "population" & est_us$label == "combined", ][1L, ], period = period_us)
  make_joint_tex_table(c(ea, list(us)), file = file, caption = caption, label = label, note = note, resize = "fill",   # scaled to the line width (TRUE only shrinks and sets the font to 8pt)
                       placement = placement)
}
