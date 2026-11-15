# Bracket systems of the probabilistic bin questions (annual %). Used for sigma_pi^2, see compute_sigma_ind.R and bin_cell_moments.R.
# mid / width are annual-% fallback values; open brackets use the width of the adjacent bracket.
# A spec may carry its own `assign` function (x -> bracket index) instead of the magnitude rule of assign_bracket().

# CES (EA): brackets defined on the magnitude |x|, closed at the lower magnitude edge; exact 0 belongs to [0,2).
#   8 brackets (waves <= 30):  >=8 | [4,8) | [2,4) | [0,2) | (-2,0) | (-4,-2] | (-8,-4] | <=-8                   (C1150)
#   10 brackets (waves >= 31): >=12 | [8,12) | [4,8) | [2,4) | [0,2) | (-2,0) | (-4,-2] | (-8,-4] | (-12,-8] | <=-12 (C1152)
bin_spec_ea <- list(
  b8  = list(wave_min = 0L,  wave_max = 30L,   cols = paste0("c1150_", 1:8),
             mag = c(0, 2, 4, 8),
             mid = c(10, 6, 3, 1, -1, -3, -6, -10),
             width = c(4, 4, 2, 2, 2, 2, 4, 4)),
  b10 = list(wave_min = 31L, wave_max = 1000L, cols = paste0("c1152_", 1:10),
             mag = c(0, 2, 4, 8, 12),
             mid = c(14, 10, 6, 3, 1, -1, -3, -6, -10, -14),
             width = c(4, 4, 4, 2, 2, 2, 2, 4, 4, 4))
)

# SCE (US): density question Q9, ten bins in % probability. Same ten brackets as C1152 but closed at the lower
# edge also for negative values ([-2,0), [-4,-2), ...), verified against the point forecasts.
bin_spec_us <- list(
  b10 = list(wave_min = 0L, wave_max = 1000L, cols = paste0("Q9_bin", 1:10),
             mid   = c(14, 10, 6, 3, 1, -1, -3, -6, -10, -14),
             width = c(4, 4, 4, 2, 2, 2, 2, 4, 4, 4),
             assign = function(x) 10L - findInterval(x, c(-12, -8, -4, -2, 0, 2, 4, 8, 12)))
)
