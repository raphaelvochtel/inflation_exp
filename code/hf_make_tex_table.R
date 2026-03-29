make_threshold_table <- function(M,
                                 split,
                                 digits_coef = 3,
                                 digits_share = 2,
                                 file = NULL){
  
  tab <- as.data.frame(M, stringsAsFactors = FALSE)
  tab$stat <- rownames(M)
  model_names <- colnames(M)
  
  ########################################################
  # helper
  ########################################################
  
  make_coef <- function(beta, se){
    
    if (is.na(beta) | is.na(se)) return("")
    
    tval <- abs(beta/se)
    
    stars <- ifelse(tval > 2.58,"***",
                    ifelse(tval > 1.96,"**",
                           ifelse(tval > 1.64,"*","")))
    
    paste0(
      "\\makecell{",
      sprintf(paste0("%.",digits_coef,"f"), beta),
      stars,
      " \\\\ (",
      sprintf(paste0("%.",digits_coef,"f"), se),
      ")}"
    )
  }
  
  ########################################################
  # combine coef + se
  ########################################################
  
  combine_pair <- function(coef, se){
    
    if(!(coef %in% tab$stat)) return(NULL)
    
    beta <- as.numeric(tab[tab$stat==coef, model_names])
    se_v <- as.numeric(tab[tab$stat==se, model_names])
    
    new <- mapply(make_coef, beta, se_v)
    
    tab[tab$stat==coef, model_names] <<- new
    tab <<- tab[tab$stat!=se, ]
  }
  
  pairs <- list(
    c("slope_1","SE_slope_1"),
    c("slope_2","SE_slope_2"),
    c("slope_3","SE_slope_3"),
    c("gamma_1","SE_gamma_1"),
    c("gamma_2","SE_gamma_2"),
    c("gamma_3","SE_gamma_3")
  )
  
  for(p in pairs) combine_pair(p[1],p[2])
  
  ########################################################
  # shares formatting
  ########################################################
  
  share_rows <- grep("share$", tab$stat)
  
  for(i in share_rows){
    
    vals <- as.numeric(tab[i, model_names])
    
    tab[i, model_names] <-
      ifelse(is.na(vals),
             "",
             sprintf(paste0("%.",digits_share,"f"), vals))
  }
  
  ########################################################
  # p-values
  ########################################################
  
  p_rows <- grep("^p:", tab$stat)
  
  for(i in p_rows){
    
    vals <- as.numeric(tab[i, model_names])
    
    tab[i, model_names] <-
      ifelse(is.na(vals),
             "",
             ifelse(vals < .001,
                    "$<$0.001",
                    sprintf("%.3f", vals)))
  }
  
  ########################################################
  # best model bold
  ########################################################
  
  if("best_model" %in% tab$stat){
    
    i <- which(tab$stat=="best_model")
    
    tab[i, model_names] <-
      ifelse(tab[i, model_names]=="X",
             "\\textbf{X}",
             "")
  }
  
  ########################################################
  # format big numbers
  ########################################################
  
  format_big <- function(x){
    ifelse(is.na(x), "",
           formatC(as.numeric(x),
                   format = "f",
                   big.mark = ",",
                   digits = 0))
  }
  
  big_rows <- c("individuals", "n obs", "T obs", "SSR", "BIC")
  
  idx <- which(tab$stat %in% big_rows)
  
  for(i in idx){
    tab[i, model_names] <- format_big(tab[i, model_names])
  }
  
  ########################################################
  # labels
  ########################################################
  
  label_map <- function(x){
    
    out <- switch(x,
                  
                  "pi_bar_1"="$\\bar\\pi_1$",
                  "pi_bar_1_CI_95"="$CI_{0.95}(\\bar\\pi_1)$",
                  "pi_bar_2"="$\\bar\\pi_2$",
                  "pi_bar_2_CI_95"="$CI_{0.95}(\\bar\\pi_2)$",
                  
                  "gamma_1"="$\\gamma_1$",
                  "gamma_2"="$\\gamma_2$",
                  "gamma_3"="$\\gamma_3$",
                  
                  "slope_1"="Slope 1",
                  "slope_2"="Slope 2",
                  "slope_3"="Slope 3",
                  
                  "p:slope const"="p: all slopes equal",
                  
                  "p:gamma const"="p: all $\\gamma$ equal",
                  
                  "individuals"="Individuals",
                  "n_obs"="Observations",
                  "n_1 share"="$n_1$ share",
                  "n_2 share"="$n_2$ share",
                  "n_3 share"="$n_3$ share",
                  "T_1 share"="$T_1$ share",
                  "T_2 share"="$T_2$ share",
                  "T_3 share"="$T_3$ share",
                  "BIC"="BIC",
                  "SSR"="SSR",
                  "best_model"="Best model",
                  
                  NULL
    )
    
    if(!is.null(out)) return(out)
    
    if(grepl("_", x)){
      return(x)
    } else {
      return(gsub("_","\\\\_",x))
    }
  }
  
  rownames(tab) <- sapply(tab$stat,label_map)
  tab$stat <- NULL
  
  ########################################################
  # NA cleanup
  ########################################################
  
  tab[model_names] <- lapply(tab[model_names],
                             function(x) ifelse(is.na(x),"",x))
  
  ########################################################
  # latex
  ########################################################
  
  k <- kableExtra::kbl(
    tab,
    format="latex",
    booktabs=TRUE,
    linesep=c("", "", "", "", ""),
    escape=FALSE,
    caption=paste0(split_labels[split]),
    col.names=c("", "0t", "0t wrch", "1t", "1t wrch", "2t", "2t wrch"),
    align=rep("c",length(model_names))
  ) |>
    kableExtra::kable_styling(latex_options="hold_position") |>
    row_spec(c(4,8,12,21), extra_latex_after = "\\addlinespace") |>
    row_spec(c(4,8,12,21), extra_latex_after = "\\hline") |>
    row_spec(c(4,8,12,21), extra_latex_after = "\\addlinespace")
    
  
  if(!is.null(file)) cat(k,file=file)
  
  return(k)
}