#' Vérifie si une matrice est hermitienne
#' @param A matrice complexe
#' @return TRUE ou FALSE
is_hermitian <- function(A) {
  all(A == Conj(t(A)))
}

