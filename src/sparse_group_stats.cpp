#include <Rcpp.h>
#include <cmath>

// [[Rcpp::export(rng = false)]]
Rcpp::List sparse_group_stats_impl(Rcpp::S4 x, Rcpp::IntegerVector group,
                                   int n_groups, bool use_expm1) {
  const Rcpp::IntegerVector dim = x.slot("Dim");
  const Rcpp::IntegerVector p = x.slot("p");
  const Rcpp::IntegerVector i = x.slot("i");
  const Rcpp::NumericVector values = x.slot("x");
  const int rows = dim[0];
  const int cols = dim[1];
  if (group.size() != cols) {
    Rcpp::stop("Group codes must match the number of columns");
  }
  if (p.size() != static_cast<R_xlen_t>(cols) + 1 || p[0] != 0 ||
      p[cols] != values.size() || i.size() != values.size()) {
    Rcpp::stop("Invalid compressed-column storage");
  }

  Rcpp::NumericMatrix sums(rows, n_groups);
  Rcpp::NumericMatrix detected(rows, n_groups);
  double* const sums_ptr = sums.begin();
  double* const detected_ptr = detected.begin();

  for (int col = 0; col < cols; ++col) {
    if ((col & 4095) == 0) {
      Rcpp::checkUserInterrupt();
    }
    const int code = group[col];
    if (code < 1 || code > n_groups) {
      Rcpp::stop("Invalid group code");
    }
    const int start = p[col];
    const int end = p[col + 1];
    if (start < 0 || end < start || end > values.size()) {
      Rcpp::stop("Invalid compressed-column storage");
    }
    const R_xlen_t offset = static_cast<R_xlen_t>(code - 1) * rows;
    for (int k = start; k < end; ++k) {
      const double value = values[k];
      const int row = i[k];
      if (row < 0 || row >= rows) {
        Rcpp::stop("Invalid compressed-column row index");
      }
      if (!std::isfinite(value) || value < 0.0) {
        Rcpp::stop("x must contain only finite, non-negative values");
      }
      if (value > 0.0) {
        const R_xlen_t index = offset + row;
        sums_ptr[index] += use_expm1 ? std::expm1(value) : value;
        detected_ptr[index] += 1.0;
      }
    }
  }
  const Rcpp::List input_names = x.slot("Dimnames");
  SEXP row_names = input_names[0];
  if (!Rf_isNull(row_names)) {
    const Rcpp::List output_names = Rcpp::List::create(row_names, R_NilValue);
    sums.attr("dimnames") = output_names;
    detected.attr("dimnames") = output_names;
  }
  return Rcpp::List::create(Rcpp::Named("sum") = sums,
                            Rcpp::Named("detected") = detected);
}
