weighted_percentile <- function(values, weights, probs = c(0.02, 0.98)) {
  temp_df <- tibble(value = values, weight = weights) %>%
    arrange(value) %>%
    mutate(cum_weight = cumsum(weight) / sum(weight))
  
  cut_off_values <- sapply(probs, function(p) {
    index <- which(temp_df$cum_weight >= p)[1]
    temp_df$value[index]
  })
  
  return(cut_off_values)
}