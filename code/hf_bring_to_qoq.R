bring_to_qoq <- function(x){
  x_qoq = ((1+x/100)^(1/4)-1) * 100
  return(x_qoq)
}

bring_to_hyohy <- function(x){
  x_hyohy = ((1+x/100)^(1/2)-1) * 100
  return(x_hyohy)
}