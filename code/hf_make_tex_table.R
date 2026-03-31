make_tex_table <- function(results, digits_coef = 3, file = NULL) {
  
  N  <- length(split_labels)
  cn <- colnames(results)

  tab      <- as.data.frame(results, stringsAsFactors = FALSE)
  tab$stat <- rownames(results)

  ########################################################
  # helper: combine estimate + SE into \makecell
  ########################################################

  make_coef <- function(beta, se) {
    if (is.na(beta) || is.na(se)) return("")
    tval  <- abs(beta / se)
    stars <- ifelse(tval > 2.58, "***",
               ifelse(tval > 1.96, "**",
                 ifelse(tval > 1.64, "*", "")))
    paste0(
      "\\makecell{",
      sprintf(paste0("%.", digits_coef, "f"), beta), stars,
      " \\\\ (",
      sprintf(paste0("%.", digits_coef, "f"), se),
      ")}"
    )
  }

  combine_pair <- function(coef_row, se_row) {
    if (!(coef_row %in% tab$stat) || !(se_row %in% tab$stat)) return()
    beta <- as.numeric(tab[tab$stat == coef_row, cn])
    se_v <- as.numeric(tab[tab$stat == se_row,   cn])
    new  <- mapply(make_coef, beta, se_v)
    tab[tab$stat == coef_row, cn] <<- new
    tab <<- tab[tab$stat != se_row, ]
  }

  for (lbl in split_labels) {
    combine_pair(paste0("$\\gamma_\\text{", lbl, "}$"), paste0("se_$\\gamma_\\text{", lbl, "}$"))
    combine_pair(paste0("$\\text{slope}_\\text{", lbl, "}$"), paste0("se_$\\text{slope}_\\text{", lbl, "}$"))
  }
  

  ########################################################
  # p-value formatting
  ########################################################

  p_rows <- grep("^p:", tab$stat)

  for (i in p_rows) {
    vals <- as.numeric(tab[i, cn])
    tab[i, cn] <-
      ifelse(is.na(vals), "",
        ifelse(vals < 0.001, "$<$0.001", sprintf("%.3f", vals)))
  }

  ########################################################
  # integer formatting (n, ind, SSR)
  ########################################################
  
  int_rows <- c(paste0("$n_\\text{", split_labels, "}$"),
                paste0("$\\text{individuals}_\\text{", split_labels, "}$"),
                "$SSR$")

  for (r in int_rows) {
    if (!(r %in% tab$stat)) next
    vals <- as.numeric(tab[tab$stat == r, cn])
    tab[tab$stat == r, cn] <-
      ifelse(is.na(vals), "",
             formatC(vals, format = "f", big.mark = ",", digits = 0))
  }

  ########################################################
  # NA cleanup
  ########################################################

  tab[cn] <- lapply(tab[cn], function(x) ifelse(is.na(x), "", x))

  ########################################################
  # row names + drop stat column
  ########################################################

  rownames(tab) <- tab$stat
  tab$stat      <- NULL

  ########################################################
  # hline row indices (computed from actual row names)
  ########################################################

  final_rns         <- rownames(tab)
  hline_before_pval <- which(final_rns %in% c("p: all $\\gamma$ equal", "p: all slopes equal")) - 1
  hline_after_gamma <- which(final_rns == "p: all $\\gamma$ equal")
  hline_after_slope <- which(final_rns == "p: all slopes equal")
  hline_after_n     <- which(final_rns == paste0("$n_\\text{",   last(split_labels), "}$"))
  hine_after_ind    <- which(final_rns == paste0("$\\text{individuals}_\\text{", last(split_labels), "}$"))

  ########################################################
  # kable
  ########################################################

  caption_map <- c(gender = "Gender", age = "Age",
                   quint  = "Income Quintile", educ = "Education")
  cap <- if (split %in% names(caption_map)) caption_map[[split]] else split

  k <- kableExtra::kbl(
    tab,
    format    = "latex",
    booktabs  = TRUE,
    escape    = FALSE,
    caption   = cap,
    linesep=c("", "", "", "", ""),
    col.names = c("", "Baseline", "3y Intercept", "Ind. FE",
                  "Baseline (wrch)", "3y Intercept (wrch)", "Ind. FE (wrch)"),
    align     = c("l", rep("c", length(cn)))
  ) |>
    kableExtra::kable_styling(latex_options = "hold_position")
  
  if (length(hline_before_pval) > 0)
    k <- k |> kableExtra::row_spec(hline_before_pval,
                                   extra_latex_after = "\\addlinespace")

  if (length(hline_after_gamma) > 0)
    k <- k |> kableExtra::row_spec(hline_after_gamma,
                                   extra_latex_after = "\\addlinespace\\addlinespace") # can add \\hline in between

  if (length(hline_after_slope) > 0)
    k <- k |> kableExtra::row_spec(hline_after_slope,
                                   extra_latex_after = "\\addlinespace\\addlinespace") # can add \\hline in between
  
  if (length(hline_after_n) > 0)
    k <- k |> kableExtra::row_spec(hline_after_n,
                                   extra_latex_after = "\\addlinespace")
  
  if (length(hine_after_ind) > 0)
    k <- k |> kableExtra::row_spec(hine_after_ind,
                                   extra_latex_after = "\\addlinespace")

  if (!is.null(file)) cat(k, file = file)

  invisible(k)
}
