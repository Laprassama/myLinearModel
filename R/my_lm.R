#' Simple Linear Regression (Normal Equation)
#'
#' This function implements a basic linear regression model using the
#'   normal equation:
#'
#'   beta_hat = (X^T X)^{-1} X^T y.
#'
#' @param X A numeric matrix of predictors with dimensions n x p.
#' @param y A numeric response vector of length n.
#'
#' @return A list containing:
#'   \item{beta}{Estimated regression coefficients (p x 1 vector).}
#'   \item{fitted}{Fitted values X %*% beta (n x 1 vector).}
#'   \item{residuals}{Residuals y - fitted.}
#'   \item{sigma2}{Estimated error variance.}
#'
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 3), 100, 3)
#' beta_true <- c(1, 2, -1)
#' y <- X %*% beta_true + rnorm(100)
#'
#' fit <- my_lm(X, y)
#' fit$beta
#'
#' @export
my_lm <- function(X, y) {
  X <- as.matrix(X)
  y <- as.numeric(y)

  # compute (X^T X) and (X^T y)
  XtX <- t(X) %*% X
  Xty <- t(X) %*% y

  # solve for beta
  beta <- solve(XtX, Xty)

  # fitted values and residuals
  fitted <- X %*% beta
  residuals <- y - fitted

  # estimate sigma^2
  n <- nrow(X)
  p <- ncol(X)
  sigma2 <- sum(residuals^2) / (n - p)

  list(
    beta = beta,
    fitted = fitted,
    residuals = residuals,
    sigma2 = sigma2
  )
}
