# First and last entry wave of the income window of entry wave m (SCE income groups): len entry months starting with m
# ("forward", the choice in the master) or ending with m ("trailing"). Waves outside the data are simply not in the window,
# so it is shorter at the edge of the sample (forward: the last len-1 waves; trailing: the first len-1 waves, where wave 1
# also holds the stock of respondents already in the panel at the start).
# m: entry wave | window: "forward" or "trailing" | len: window length in entry months. Returns c(first, last).
income_window_bounds <- function(m, window = income_window, len = income_window_len) {
  switch(window,
         forward  = c(m, m + len - 1),
         trailing = c(m - len + 1, m),
         stop("income_window must be \"forward\" or \"trailing\""))
}
