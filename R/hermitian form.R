#' Calcule la forme hermitienne z*Az
#' @param A matrice
#' @param z vecteur complexe
#' @return un réel
hermitian_form <- function(A, z) {
  if (ncol(A) != length(z)) {
  stop("Dimensions non conformes : A doit avoir le meme nombre de colonnes que la longueur de z")
}
z_ct <- Conj(t(z))
return(z_ct %*% A %*% z)
}
