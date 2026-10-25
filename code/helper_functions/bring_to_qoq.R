# Annual (year-on-year) rate in % -> quarterly rate in %
bring_to_qoq <- function(x) {
  ((1 + x / 100)^(1 / 4) - 1) * 100
}
