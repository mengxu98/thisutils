#include <Rcpp.h>
#include <cmath>

// [[Rcpp::export(rng = false)]]
SEXP sparse_row_moments_impl(Rcpp::S4 x) {
  const Rcpp::IntegerVector dims = x.slot("Dim");
  const Rcpp::IntegerVector row_index = x.slot("i");
  const Rcpp::NumericVector values = x.slot("x");
  Rcpp::NumericVector sum(dims[0]), squares(dims[0]);
  for (R_xlen_t k = 0; k < values.size(); ++k) {
    const int row = row_index[k];
    const double value = values[k];
    if (!std::isfinite(value)) return R_NilValue;
    const volatile double squared = value * value;
    sum[row] += value;
    squares[row] += squared;
  }
  return Rcpp::List::create(sum, squares);
}
