# Constants of the binary group definitions (identical for EA and US).
#   gender: male / female | age: < 50 / 50+ | income: bottom two / top two quintiles (middle quintile not in the split) |
#   education: no college / college (ISCED 5-8 in the CES, associate degree or above in the SCE)
# Group codes in the estimation data are the integers 1 and 2 (names of the label vectors).
binary_splits <- c("gender", "age", "quint", "educ")

binary_labels <- list(
  gender_var = c("1" = "male",       "2" = "female"),
  age_var    = c("1" = "<50",        "2" = "50+"),
  quint_var  = c("1" = "low income", "2" = "high income"),
  educ_var   = c("1" = "no college", "2" = "college")
)

# Contrasts of the gamma-difference plots: a - b with the labels of binary_labels; plot labels = the group labels of the tables
joint_contrasts <- list(
  gender = list(a = "male",        b = "female",     name = "male – female"),
  age    = list(a = "50+",         b = "<50",        name = "50+ – <50"),
  quint  = list(a = "high income", b = "low income", name = "high – low income"),
  educ   = list(a = "college",     b = "no college", name = "college – no college")
)

# Panel titles used in plots / tables
cov_labels_map <- c(
  gender_var = "Gender",
  age_var    = "Age",
  quint_var  = "Income",
  educ_var   = "Education"
)
