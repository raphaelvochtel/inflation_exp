unify_brackets <- function(current_data, variable) {
  if (variable == "c6020") {
    sign_ind_variable = "c6010"
    bracket_variable = "c6030"
  }
  if (variable == "c6120") {
    sign_ind_variable = "c6110"
    bracket_variable = "c6130"
  }
  
  helper_df <- current_data %>%
    select(a0010, a0020, a0030, wgt, all_of(variable), all_of(sign_ind_variable), all_of(bracket_variable))
  
  
  # assign brackets to all valid values (excluding -999 and 0)
  helper_df <- helper_df %>%
    mutate(
      bracket = case_when(
        !!sym(variable) == -999 ~ NA_real_,  # exclude missing
        
        !!sym(variable) < -20                    ~ -7,
        !!sym(variable) >= -20 & !!sym(variable) <= -16 ~ -6,
        !!sym(variable) >= -15 & !!sym(variable) <= -11 ~ -5,
        !!sym(variable) >= -10 & !!sym(variable) <= -7  ~ -4,
        !!sym(variable) >= -6  & !!sym(variable) <= -4  ~ -3,
        !!sym(variable) >= -3  & !!sym(variable) <= -2  ~ -2,
        !!sym(variable) > -2  & !!sym(variable) < 0     ~ -1,
        
        !!sym(variable) > 20                    ~ 7,
        !!sym(variable) >= 16 & !!sym(variable) <= 20  ~ 6,
        !!sym(variable) >= 11 & !!sym(variable) <= 15  ~ 5,
        !!sym(variable) >= 7  & !!sym(variable) <= 10  ~ 4,
        !!sym(variable) >= 4  & !!sym(variable) <= 6   ~ 3,
        !!sym(variable) >= 2  & !!sym(variable) <= 3   ~ 2,
        !!sym(variable) > 0   & !!sym(variable) < 2    ~ 1,
        
        TRUE ~ NA_real_
      )
    )
  
  
  # compute weighted medians by bracket, country, and wave using interpolated_percentile
  bracket_medians <- helper_df %>%
    filter(!is.na(bracket)) %>%
    group_by(a0020, a0030, bracket) %>%
    summarise(
      median_value = interpolated_percentile(
        data.frame(value = !!sym(variable), weight = wgt),
        0.5
      ),
      .groups = "drop"
    )
  
  border_bracket_medians <- bracket_medians %>%
    filter(bracket %in% c(-7, 7)) %>%
    group_by(a0020, bracket) %>%
    summarise(
      median_of_medians = median(median_value, na.rm = TRUE),
      .groups = "drop"
    )
  
  bracket_medians <- bracket_medians %>%
    left_join(border_bracket_medians, by = c("a0020", "bracket")) %>%
    mutate(
      median_value = ifelse(!is.na(median_of_medians), median_of_medians, median_value)
    ) %>%
    select(-median_of_medians)
  
  
  # classify each bracket response to the sign-correct bracket
  helper_df <- helper_df %>%
    mutate(
      signed_bracket = case_when(
        !!sym(variable) == -999 & !!sym(sign_ind_variable) %in% c(1, 3) ~ !!sym(bracket_variable),
        !!sym(variable) == -999 & !!sym(sign_ind_variable) %in% c(2, 4) ~ -!!sym(bracket_variable),
        TRUE ~ NA_real_
      )
    )
  
  
  # merge bracket median to the corresponding brackets
  helper_df <- helper_df %>%
    left_join(
      bracket_medians,
      by = c("a0020", "a0030", "signed_bracket" = "bracket")
    ) %>%
    mutate(
      answer = ifelse(!!sym(variable) == -999, median_value, !!sym(variable))
    ) %>%
    select(a0010, a0030, answer)
  
  result <- current_data %>%
    left_join(helper_df, by = c("a0010", "a0030")) %>%
    select(-all_of(variable), -all_of(bracket_variable)) %>%
    rename(!!variable := answer)
  
  return(result)
}