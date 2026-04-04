conduct_analysis <- function(split, split_labels){
  
  N <- length(split_labels)
  splits <- 1:length(split_labels)
  
  ##### Build results matrix #####
  
  rn <- c(
    paste0("$\\gamma_\\text{",      split_labels, "}$"),
    paste0("se_$\\gamma_\\text{",   split_labels, "}$"),
    "p: all $\\gamma$ equal",
    paste0("$\\text{slope}_\\text{",    split_labels, "}$"),
    paste0("se_$\\text{slope}_\\text{", split_labels, "}$"),
    "p: all slopes equal",
    paste0("$n_\\text{",   split_labels, "}$"),
    paste0("$\\text{individuals}_\\text{", split_labels, "}$"),
    "$SSR$"
  )
  cn <- c("const", "wrch")
  
  results <- matrix(NA, length(rn), length(cn), dimnames = list(rn, cn))
  
  
  ##### Helper: joint Wald chi-squared test #####
  
  wald_test <- function(H_fun, beta, V) {
    J     <- jacobian(H_fun, beta)
    if (is.null(dim(J))) J <- matrix(J, nrow = 1)
    cov_H <- J %*% V %*% t(J)
    H_val <- H_fun(beta)
    W     <- as.numeric(t(H_val) %*% solve(cov_H) %*% H_val)
    pchisq(W, df = length(H_val), lower.tail = FALSE)
  }
  
  
  ##### Mutate interaction variables #####
  
  df_split <- df
  
  for (i in splits) {
    lbl <- split_labels[i]

    df_split <- df_split %>% mutate(
      !!paste0("d_", lbl)                     := ifelse(!!sym(paste0(split, "_var")) == i, 1, 0),
      !!paste0("lag_exp_infl_dm_", lbl)       := lag_exp_infl_dm *      !!sym(paste0("d_", lbl)),
      !!paste0("FE_tm1_dm_", lbl)             := FE_tm1_dm *            !!sym(paste0("d_", lbl)),
      !!paste0("infl_tm1_X_FE_tm1_dm_", lbl)  := infl_tm1_X_FE_tm1_dm * !!sym(paste0("d_", lbl))
    )
  }
  
  
  ##### Observation counts #####
  
  results[paste0("$n_\\text{",   split_labels, "}$"), "const"] <- sapply(split_labels, function(lbl) sum(df_split[[paste0("d_", lbl)]]))
  results[paste0("$\\text{individuals}_\\text{", split_labels, "}$"), "const"] <- sapply(split_labels, function(lbl) length(unique(df_split$a0010[df_split[[paste0("d_", lbl)]] == 1])))
  
  results[, "wrch"]        <- results[, "const"]
  
  
  ##### const #####
  terms <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"))))
  
  m    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms, collapse = " + "))), data = df_split)
  SSR  <- sum(resid(m)^2)
  beta <- m$coefficients
  V    <- vcovCL(m, cluster = ~ a0010)
  
  attn    <- numeric(N)
  se_attn <- numeric(N)
  for (i in 1:N) {
    lag_pos <- 2*i - 1; FE_pos <- 2*i
    attn[i]    <- beta[FE_pos] / beta[lag_pos]
    se_attn[i] <- deltamethod(as.formula(paste0("~ x", FE_pos, " / x", lag_pos)), beta, V)
  }
  
  H_fun <- function(b) sapply(2:N, function(i) b[2*i] / b[2*i-1] - b[2] / b[1])
  p_val <- wald_test(H_fun, beta, V)
  
  results[paste0("$\\gamma_\\text{",      split_labels, "}$"), "const"] <- attn
  results[paste0("se_$\\gamma_\\text{",   split_labels, "}$"), "const"] <- se_attn
  results["p: all $\\gamma$ equal",                      "const"] <- p_val
  results["$SSR$",                                       "const"] <- SSR
  
  
  ##### wrch #####
  
  mean_infl_tm1 <- mean(cpi_data$infl_tm1[cpi_data$a0020 == "compl"])
  
  terms <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"),
      paste0("`infl_tm1_X_FE_tm1_dm_", lbl, "`"))))
  
  m    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms, collapse = " + "))), data = df_split)
  SSR  <- sum(resid(m)^2)
  beta <- m$coefficients
  V    <- vcovCL(m, cluster = ~ a0010)
  
  attn     <- numeric(N); se_attn  <- numeric(N)
  slope    <- numeric(N); se_slope <- numeric(N)
  for (i in 1:N) {
    lag_pos <- 3*i - 2; FE_pos <- 3*i - 1; int_pos <- 3*i
    attn[i]    <- beta[FE_pos]/beta[lag_pos] + beta[int_pos]/beta[lag_pos] * mean_infl_tm1
    se_attn[i] <- deltamethod(as.formula(paste0("~ x", FE_pos, "/x", lag_pos, " + x", int_pos, "/x", lag_pos, " * ", mean_infl_tm1)), beta, V)
    slope[i]    <- beta[int_pos] / beta[lag_pos]
    se_slope[i] <- deltamethod(as.formula(paste0("~ x", int_pos, " / x", lag_pos)), beta, V)
  }
  
  H_fun_attn  <- function(b) sapply(2:N, function(i)
    (b[3*i-1]/b[3*i-2] + b[3*i]/b[3*i-2] * mean_infl_tm1) -
      (b[2]/b[1]         + b[3]/b[1]         * mean_infl_tm1))
  H_fun_slope <- function(b) sapply(2:N, function(i) b[3*i]/b[3*i-2] - b[3]/b[1])
  
  p_val_attn  <- wald_test(H_fun_attn,  beta, V)
  p_val_slope <- wald_test(H_fun_slope, beta, V)
  
  results[paste0("$\\gamma_\\text{",      split_labels, "}$"), "wrch"] <- attn
  results[paste0("se_$\\gamma_\\text{",   split_labels, "}$"), "wrch"] <- se_attn
  results[paste0("$\\text{slope}_\\text{",    split_labels, "}$"), "wrch"] <- slope
  results[paste0("se_$\\text{slope}_\\text{", split_labels, "}$"), "wrch"] <- se_slope
  results["p: all $\\gamma$ equal",                      "wrch"] <- p_val_attn
  results["p: all slopes equal",                         "wrch"] <- p_val_slope
  results["$SSR$",                                       "wrch"] <- SSR
  
  
  
  ##### make tex. table #####
  
  make_tex_table(results, file = paste0(base_output_path, "/", split, ".tex"))
  
}
