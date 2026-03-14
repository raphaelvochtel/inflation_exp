interpolated_percentile <- function(current_data, percentile_value) {
  current_data <- current_data[order(current_data$value), ]
  vecUnique_vals <- unique(current_data$value)
  vecMass <- numeric(length(vecUnique_vals))
  
  for (ww in seq_along(vecUnique_vals)) {
    aux_mass <- which(current_data$value == vecUnique_vals[ww])
    vecMass[ww] <- sum(current_data$weight[aux_mass]) / sum(current_data$weight)
  }
  
  vecMid_Distribution <- cumsum(vecMass) - 0.5 * vecMass
  index_closest <- which.min(abs(vecMid_Distribution - percentile_value))
  
  if (vecMid_Distribution[index_closest] < percentile_value) {
    index_second_closest <- index_closest + 1
    
    if (index_second_closest > length(vecUnique_vals)) {
      percentile_result <- vecUnique_vals[index_closest] # if index_second_closest is out of the available index-range, interpolation is not possible
    } else {
      percentile_result <- vecUnique_vals[index_closest] +
        (vecUnique_vals[index_second_closest] - vecUnique_vals[index_closest]) *
        (percentile_value - vecMid_Distribution[index_closest]) /
        (vecMid_Distribution[index_second_closest] - vecMid_Distribution[index_closest])
    }
    
  } else {
    index_second_closest <- index_closest - 1
    
    if (index_second_closest < 1) {
      percentile_result <- vecUnique_vals[index_closest] # if index_second_closest is out of the available index-range, interpolation is not possible
    } else {
      percentile_result <- vecUnique_vals[index_second_closest] +
        (vecUnique_vals[index_closest] - vecUnique_vals[index_second_closest]) *
        (percentile_value - vecMid_Distribution[index_second_closest]) /
        (vecMid_Distribution[index_closest] - vecMid_Distribution[index_second_closest])
    }
  }
  
  return(percentile_result)
}
