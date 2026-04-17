# Linear attention ("wrch") model — removed 2026-04-17
# This block was part of conduct_rev_att() in hf_Conduct_Analysis.R
# and the corresponding columns in EA_analysis.R and hf_make_tex_table.R.
#
# The model adds an interaction term (infl_tm1 * FE_tm1) to allow attention
# to vary linearly with inflation.  gamma is evaluated at the mean of infl_tm1
# (from the "compl" EA-aggregate CPI series).


# ---- results matrix additions (in conduct_rev_att, rn / cn) -----------------
#
# Additional row names (add to rn):
#   paste0("$\\text{slope}_\\text{",    split_labels, "}$"),
#   paste0("se_$\\text{slope}_\\text{", split_labels, "}$"),
#   "p: all slopes equal",
#
# Additional column (add to cn):
#   cn <- c("const", "wrch")
#
# Copy const counts to wrch before the const block runs:
#   results[, "wrch"] <- results[, "const"]


# ---- wrch estimation block (insert after the const block) -------------------

  ##### wrch #####

  mean_infl_tm1 <- mean(cpi_data$infl_tm1[cpi_data$a0020 == "compl"])

  terms <- unlist(lapply(split_labels, function(lbl)
    c(paste0("`lag_exp_infl_dm_", lbl, "`"),
      paste0("`FE_tm1_dm_", lbl, "`"),
      paste0("`infl_tm1_X_FE_tm1_dm_", lbl, "`"))))

  m    <- lm(as.formula(paste("exp_infl_dm ~ 0 +", paste(terms, collapse = " + "))), data = df_est, weights = wb_wgt)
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

  results[paste0("$\\gamma_\\text{",      split_labels, "}$"),     "wrch"] <- attn
  results[paste0("se_$\\gamma_\\text{",   split_labels, "}$"),     "wrch"] <- se_attn
  results[paste0("$\\text{slope}_\\text{",    split_labels, "}$"), "wrch"] <- slope
  results[paste0("se_$\\text{slope}_\\text{", split_labels, "}$"), "wrch"] <- se_slope
  results["p: all $\\gamma$ equal",                                "wrch"] <- p_val_attn
  results["p: all slopes equal",                                   "wrch"] <- p_val_slope


# ---- EA_analysis.R: rev_att data frame columns (removed from init + new_row) -
#
# In rev_att initialisation:
#   gamma_wrch  = numeric(), se_gamma_wrch  = numeric(), p_gamma_wrch  = numeric(),
#   slope_wrch  = numeric(), se_slope_wrch  = numeric(), p_slope_wrch  = numeric(),
#
# In new_row construction:
#   gamma_wrch          = as.numeric(rev_att_res[paste0("$\\gamma_\\text{", lbl, "}$"), "wrch"]),
#   se_gamma_wrch       = as.numeric(rev_att_res[paste0("se_$\\gamma_\\text{", lbl, "}$"), "wrch"]),
#   p_gamma_wrch        = if (i == 1) as.numeric(rev_att_res["p: all $\\gamma$ equal", "wrch"]) else NA_real_,
#   slope_wrch          = as.numeric(rev_att_res[paste0("$\\text{slope}_\\text{", lbl, "}$"), "wrch"]),
#   se_slope_wrch       = as.numeric(rev_att_res[paste0("se_$\\text{slope}_\\text{", lbl, "}$"), "wrch"]),
#   p_slope_wrch        = if (i == 1) as.numeric(rev_att_res["p: all slopes equal", "wrch"]) else NA_real_,


# ---- hf_make_tex_table.R: make_rev_att_tex_table columns (removed) ----------
#
# In tab construction:
#   gamma_wrch   = mapply(make_coef, rev_att$gamma_wrch, rev_att$se_gamma_wrch),
#   p_gamma_wrch = ifelse(rev_att$is_first, fmt_p(rev_att$p_gamma_wrch), ""),
#   slope_wrch   = mapply(make_coef, rev_att$slope_wrch, rev_att$se_slope_wrch),
#   p_slope_wrch = ifelse(rev_att$is_first, fmt_p(rev_att$p_slope_wrch), ""),
#
# In col.names (removed 4 entries):
#   "$\\gamma$", "p-value", "$\\text{slope}$", "p-value",   # linear attention cols
#
# In add_header_above (removed):
#   "linear attention" = 4,
#
# align changed from rep("c", 10) to rep("c", 6)
