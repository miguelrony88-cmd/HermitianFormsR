#' Calcule les valeurs propres d'une matrice hermitienne
#' @param A matrice
#' @return valeurs propres
eigen_hermitian <- function(A) {
  if(!is_hermitian(A)) {
    stop("Matrice non hermitienne")
  }
  eigen(A)
}
