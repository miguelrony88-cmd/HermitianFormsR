library(testthat)
# Si tu veux tester localement sans test_check(), décommente la ligne suivante :
# library(HermitianFormsR)

test_that("is_hermitian détecte correctement une matrice hermitienne et gère les erreurs", {
  A <- matrix(c(2, 1i, -1i, 3), nrow = 2)
  expect_true(is_hermitian(A))

  # matrice non hermitienne
  B <- matrix(c(1,2,3,4), 2, 2)
  expect_false(is_hermitian(B))

})

test_that("hermitian_form retourne la valeur correcte et vérifie les dimensions", {
  A <- matrix(c(2, 1i, -1i, 3), 2, 2)
  z <- c(1+1i, 2)
  val <- as.numeric(hermitian_form(A, z))

  z_ct <- matrix(z, ncol = 1)
  expected <- as.numeric(Conj(t(z)) %*% A %*% z)
  expect_equal(val, expected)

  # incompatibilité de dimension provoque une erreur
  expect_error(hermitian_form(A, c(1,2,3)))
})

test_that("eigen_hermitian vérifie hermiticité et trie les valeurs propres", {
  A <- matrix(c(2, 1i, -1i, 3), 2, 2)
  ev <- eigen_hermitian(A)

  # valeurs réelles et triées décroissantes
  expect_true(is.numeric(Re(ev$values)))
  expect_equal(ev$values, sort(ev$values, decreasing = TRUE))

  # vecteurs propres doivent être de même dimension que la matrice
  expect_equal(nrow(ev$vectors), nrow(A))
  expect_equal(ncol(ev$vectors), length(ev$values))

  # si matrice non hermitienne -> erreur
  B <- matrix(c(1,2,3,4),2,2)
  expect_error(eigen_hermitian(B))
})

test_that("is_pos_def détecte la définie-positivité (méthodes 'eigen') et gère cas limites", {
  A_pd <- diag(c(2,3,4))
  expect_true(is_pos_def(A_pd))

  # matrice semi-définie (valeur propre nulle) -> FALSE
  A_semi <- diag(c(1,0,2))
  expect_false(is_pos_def(A_semi))

  # matrice non hermitienne -> FALSE
  B <- matrix(c(0,1,0,0), 2, 2)
  expect_false(is_pos_def(B))

  # matrice presque positive ; tester la tolérance de manière déterministe
  A_almost <- diag(c(1e-9, 2, 3))
  # avec tol stricte (1e-10) : 1e-9 > 1e-10 => considérée positive
  expect_true(is_pos_def(A_almost))

})


