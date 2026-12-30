#include <Rcpp.h>
#include <cmath>

// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector sparse_nnz_impl(Rcpp::S4 x, bool by_row,
                                    bool positive_only) {
  const Rcpp::IntegerVector dim = x.slot("Dim");
  const Rcpp::IntegerVector p = x.slot("p");
  const Rcpp::IntegerVector i = x.slot("i");
  const Rcpp::NumericVector values = x.slot("x");
  const int rows = dim[0];
  const int cols = dim[1];
  if (p.size() != static_cast<R_xlen_t>(cols) + 1 || p[0] != 0 ||
      p[cols] != values.size() || i.size() != values.size()) {
    Rcpp::stop("Invalid compressed-column storage");
  }

  const int* const pp = p.begin();
  const int* const ip = i.begin();
  const double* const vp = values.begin();

  Rcpp::NumericVector out(by_row ? rows : cols, 0.0);
  double* const op = out.begin();

  if (by_row) {
    for (int col = 0; col < cols; ++col) {
      if ((col & 4095) == 0) {
        Rcpp::checkUserInterrupt();
      }
      const int start = pp[col];
      const int end = pp[col + 1];
      if (start < 0 || end < start || end > values.size()) {
        Rcpp::stop("Invalid compressed-column storage");
      }
      for (int k = start; k < end; ++k) {
        const int row = ip[k];
        if (row < 0 || row >= rows) {
          Rcpp::stop("Invalid compressed-column row index");
        }
        const double v = vp[k];
        if (R_IsNA(v) || R_IsNaN(v)) {
          op[row] = NA_REAL;
        } else if (!R_IsNA(op[row])) {
          if (positive_only ? (v > 0.0) : (v != 0.0)) {
            op[row] += 1.0;
          }
        }
      }
    }
  } else {
    for (int col = 0; col < cols; ++col) {
      if ((col & 4095) == 0) {
        Rcpp::checkUserInterrupt();
      }
      const int start = pp[col];
      const int end = pp[col + 1];
      if (start < 0 || end < start || end > values.size()) {
        Rcpp::stop("Invalid compressed-column storage");
      }
      double count = 0.0;
      bool has_na = false;
      for (int k = start; k < end; ++k) {
        const double v = vp[k];
        if (R_IsNA(v) || R_IsNaN(v)) {
          has_na = true;
          break;
        }
        if (positive_only ? (v > 0.0) : (v != 0.0)) {
          count += 1.0;
        }
      }
      op[col] = has_na ? NA_REAL : count;
    }
  }

  const Rcpp::List input_names = x.slot("Dimnames");
  SEXP nm = input_names[by_row ? 0 : 1];
  if (!Rf_isNull(nm)) {
    out.attr("names") = nm;
  }
  return out;
}
