#' @title Sparse matrix top-k selection
#'
#' @description
#' For each column or row of a sparse `dgCMatrix`, extract the top `k` matrix
#' elements and their indices. By default, unstored positions participate with
#' their matrix value of zero. For column-wise selection, this gives the same
#' semantics as [dense_topk()].
#'
#' @md
#' @param x A `dgCMatrix` (or something coercible to one).
#' @param k Number of top entries to retain per column or row. Must be a positive
#'   integer.
#' @param by Direction of selection: `"col"` ranks row entries independently
#'   within each column, while `"row"` ranks column entries independently within
#'   each row.
#' @param decreasing Whether to sort in decreasing order (largest values
#'   first). Default is `TRUE`.
#' @param include_implicit_zeros Whether unstored sparse positions participate
#'   as zeros. The default, `TRUE`, gives ordinary matrix semantics. Set to
#'   `FALSE` to rank only stored entries; for that use case, prefer the more
#'   explicit [sparse_topk_stored()].
#'
#' @return A list with two components:
#' \describe{
#'   \item{idx}{Integer matrix of 1-based indices into the opposite dimension.}
#'   \item{value}{Numeric matrix of corresponding values.}
#' }
#' Both matrices have `ncol(x)` rows when `by = "col"` and `nrow(x)` rows
#' when `by = "row"`.
#'
#' @export
#'
#' @examples
#' m <- Matrix::rsparsematrix(10, 20, density = 0.3)
#' sparse_topk(m, k = 3, by = "col")
#' sparse_topk(m, k = 3, by = "row")
sparse_topk <- function(
  x,
  k,
  by = c("col", "row"),
  decreasing = TRUE,
  include_implicit_zeros = TRUE
) {
  x <- as_dgc_matrix(x)
  k <- validate_positive_int_scalar(k, "k")
  validate_logical_scalar(decreasing, "decreasing")
  validate_logical_scalar(include_implicit_zeros, "include_implicit_zeros")
  by <- match.arg(by)
  if (identical(by, "row")) {
    x <- as_dgc_matrix(Matrix::t(x))
  }
  sparse_topk_by_column(
    mat = x,
    k = k,
    decreasing = decreasing,
    include_implicit_zeros = include_implicit_zeros
  )
}

#' @title Stored sparse entries top-k selection
#'
#' @description
#' For each column or row of a sparse `dgCMatrix`, rank only explicitly stored
#' entries. Unstored zeros never become candidates. This is useful for sparse
#' adjacency matrices, where stored entries represent graph edges rather than
#' samples from a full numeric matrix.
#'
#' @md
#' @inheritParams sparse_topk
#'
#' @return A list with `idx` and `value` matrices as described in
#'   [sparse_topk()]. Groups with fewer than `k` stored entries are padded
#'   with `NA` in both matrices.
#'
#' @export
#'
#' @examples
#' graph <- Matrix::sparseMatrix(
#'   i = c(1, 3, 2), j = c(1, 1, 2), x = c(1, 3, -2),
#'   dims = c(3, 2)
#' )
#' sparse_topk_stored(graph, k = 2, by = "col")
sparse_topk_stored <- function(
  x,
  k,
  by = c("col", "row"),
  decreasing = TRUE
) {
  sparse_topk(
    x = x,
    k = k,
    by = by,
    decreasing = decreasing,
    include_implicit_zeros = FALSE
  )
}

#' @title Dense matrix top-k selection
#'
#' @description
#' For each column or row of a dense numeric matrix, extract the top `k`
#' elements and their indices. The default returns the largest values; set
#' `decreasing = FALSE` to retain the smallest values, as in nearest-neighbor
#' selection from a distance matrix.
#'
#' @md
#' @param x A numeric matrix (or something coercible to one).
#' @param k Number of entries to retain per column or row. Must be a positive
#'   integer.
#' @param by Direction of selection: `"col"` ranks row entries independently
#'   within each column, while `"row"` ranks column entries independently within
#'   each row.
#' @param decreasing Whether to sort in decreasing order (largest values
#'   first). Default is `TRUE`.
#'
#' @return A list with two components:
#' \describe{
#'   \item{idx}{Integer matrix of 1-based indices into the opposite dimension.}
#'   \item{value}{Numeric matrix of corresponding values.}
#' }
#' Both matrices have `ncol(x)` rows when `by = "col"` and `nrow(x)` rows
#' when `by = "row"`.
#'
#' @export
#'
#' @examples
#' m <- matrix(stats::rnorm(100), nrow = 10)
#' dense_topk(m, k = 3, by = "col")
#' dense_topk(m, k = 3, by = "row")
#' dense_topk(m, k = 3, by = "col", decreasing = FALSE)
dense_topk <- function(
  x,
  k,
  by = c("col", "row"),
  decreasing = TRUE
) {
  k <- validate_positive_int_scalar(k, "k")
  validate_logical_scalar(decreasing, "decreasing")
  if (!is.matrix(x)) {
    x <- as.matrix(x)
  }
  storage.mode(x) <- "double"
  by <- match.arg(by)
  if (identical(by, "row")) {
    x <- t(x)
  }
  dense_topk_by_column(
    mat = x,
    k = k,
    decreasing = decreasing
  )
}
