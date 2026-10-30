# Binary group variables (codes 1 / 2, see binary_labels) for each individual.
#   gender_var: 1 male, 2 female | age_var: 1 = <50 (age groups 1-2), 2 = 50+ (groups 3-4) |
#   educ_var: 1 = no college, 2 = college (third education group) | quint_var: income group (1 = bottom two quintiles,
#   2 = top two, NA = middle quintile: not in the income split)
# ind_demog: one row per individual with a0010, gender_var, age_var, educ_var (raw codes; a quint_var column and any
# further columns such as a0020 are passed through / replaced); income_half: data frame a0010, quint_var (1 / 2).
make_binary_demog <- function(ind_demog, income_half) {
  ind_demog %>%
    select(-any_of("quint_var")) %>%
    left_join(income_half %>% select(a0010, quint_var), by = "a0010") %>%
    mutate(
      gender_var = as.integer(as.character(gender_var)),
      age_var    = as.integer(as.integer(as.character(age_var)) >= 3L) + 1L,
      educ_var   = as.integer(educ_var == 3L) + 1L
    )
}
