test_that("my_lm computes correct coefficients", {
  set.seed(123)
  X <- matrix(rnorm(100 * 3), 100, 3)
  beta_true <- c(1.5, -2, 0.5)
  y <- X %*% beta_true + rnorm(100)

  fit <- my_lm(X, y)
  fit_lm <- lm(y ~ X - 1)

  expect_equal(
    as.numeric(fit$beta),
    unname(coef(fit_lm)),
    tolerance = 1e-4
  )
})


test_that("my_lm returns correct output structure", {
  X <- matrix(rnorm(50 * 2), 50, 2)
  y <- rnorm(50)

  fit <- my_lm(X, y)

  expect_true(is.list(fit))
  expect_true(all(c("beta","fitted","residuals","sigma2") %in% names(fit)))

  expect_equal(length(fit$beta), ncol(X))
  expect_equal(length(fit$fitted), nrow(X))
  expect_equal(length(fit$residuals), nrow(X))
})

test_that("my_lm residuals compute correctly", {
  X <- matrix(rnorm(30 * 2), 30, 2)
  y <- rnorm(30)

  fit <- my_lm(X, y)

  expect_equal(fit$residuals, y - fit$fitted)
})

test_that("my_lm sigma2 is computed correctly", {
  X <- matrix(rnorm(40 * 2), 40, 2)
  y <- rnorm(40)
  fit <- my_lm(X, y)

  # manual calculation
  res <- y - fit$fitted
  sigma_expected <- sum(res^2) / (40 - 2)

  expect_equal(fit$sigma2, sigma_expected)
})
