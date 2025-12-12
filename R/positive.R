#' Test si une matrice est définie positive
#' @param A matrice
#' @return TRUE ou FALSE
is_pos_def <- function(A) {
  if (nrow(A) != ncol(A)) {
    stop("A doit etre une matrice carrée")
  }
  ev <- eigen(A)$values
  return(all(ev > 0))
}
