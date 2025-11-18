#' @useDynLib myLinearModel, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @export
my_lm_rcpp <- function(X, y) {
  .Call('_myLinearModel_my_lm_rcpp_cpp', PACKAGE = 'myLinearModel', X, y)
}
