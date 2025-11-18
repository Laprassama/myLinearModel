#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector my_lm_rcpp_cpp(NumericMatrix X, NumericVector y) {
  int n = X.nrow();
  int p = X.ncol();

  // Compute XtX (p x p)
  NumericMatrix XtX(p, p);
  for (int i = 0; i < p; i++) {
    for (int j = 0; j < p; j++) {
      double sum = 0.0;
      for (int k = 0; k < n; k++) {
        sum += X(k, i) * X(k, j);
      }
      XtX(i, j) = sum;
    }
  }

  // Compute Xty
  NumericVector Xty(p);
  for (int i = 0; i < p; i++) {
    double sum = 0.0;
    for (int k = 0; k < n; k++) {
      sum += X(k, i) * y[k];
    }
    Xty[i] = sum;
  }

  // Solve for beta
  Function solve("solve");
  NumericVector beta = solve(XtX, Xty);

  return beta;
}
