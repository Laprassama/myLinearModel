test_that("my_lm_rcpp solves the normal equation correctly", {
  set.seed(123)
  X <- matrix(rnorm(100 * 3), 100, 3)
  y <- rnorm(100)

  beta_cpp <- my_lm_rcpp(X, y)

  # Check the normal equation: (X^T X) beta = X^T y
  lhs <- t(X) %*% X %*% beta_cpp
  rhs <- t(X) %*% y

  expect_equal(as.numeric(lhs), as.numeric(rhs), tolerance = 1e-6)
})

test_that("my_lm_rcpp returns correct length", {
  X <- matrix(rnorm(20 * 2), 20, 2)
  y <- rnorm(20)

  beta_cpp <- my_lm_rcpp(X, y)
  expect_length(beta_cpp, ncol(X))
})
