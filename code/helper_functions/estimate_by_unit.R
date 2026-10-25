# Population-level estimates separately within each unit (EA: country, US: Census region) -- checks that the
# decomposition is not confounded by the composition of the sample across countries / regions.
#   unit_var  column of df identifying the unit (a0020)
#   units     unit codes to estimate; rest: label of an extra column "all other units" (NULL = none)
# Returns the long est format of estimate_spec() (split = "population") plus a column `unit`.
estimate_by_unit <- function(df, sigma_ind, unit_var, units, rest = NULL, instruments = c(iv9 = "E_tm9")) {
  cols <- if (is.null(rest)) units else c(units, rest)
  bind_rows(lapply(cols, function(u) {
    d <- if (!is.null(rest) && u == rest) df[!(df[[unit_var]] %in% units), ] else df[df[[unit_var]] == u, ]
    out <- estimate_spec(d, sigma_ind, splits = character(0), instruments = instruments)$est
    out$unit <- u
    out
  }))
}
