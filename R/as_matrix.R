#' @title Convert matrix into dense/sparse matrix
#'
#' @md
#' @param x A matrix.
#' @param return_sparse Whether to output a sparse matrix.
#' Default is `FALSE`.
#'
#' @return
#' A dense or sparse matrix.
#'
#' @export
#'
#' @examples
#' m <- simulate_sparse_matrix(
#'   1000, 1000,
#'   decimal = 3
#' )
#'
#' a <- as_matrix(m)
#' a[1:5, 1:5]
#'
#' b <- as_matrix(m, return_sparse = TRUE)
#' b[1:5, 1:5]
as_matrix <- function(
  x,
  return_sparse = FALSE
) {
  if (
    isS4(x) &&
      !inherits(x, "sparseMatrix") &&
      methods::canCoerce(x, "dgCMatrix")
  ) {
    if (return_sparse) {
      return(methods::as(x, "dgCMatrix"))
    }
    return(as.matrix(x))
  }
  if (!inherits(x, "sparseMatrix")) {
    if (return_sparse) {
      return(
        Matrix::Matrix(x, sparse = TRUE, dimnames = dimnames(x))
      )
    }
  } else if (return_sparse) {
    return(x)
  }

  return(
    Matrix::as.matrix(x)
  )
}

#' @title Coerce a matrix-like object to `dgCMatrix`
#'
#' @md
#' @param x A dense matrix, sparse `Matrix`, data frame, or S4 matrix coercible
#'   to `dgCMatrix`.
#'
#' @return A `dgCMatrix` object.
#'
#' @export
#'
#' @examples
#' as_dgc_matrix(matrix(c(1, 0, 2, 0), nrow = 2))
as_dgc_matrix <- function(x) {
  if (inherits(x, "dgCMatrix")) {
    return(x)
  }
  if (isS4(x) && !inherits(x, "Matrix") && methods::canCoerce(x, "dgCMatrix")) {
    return(methods::as(x, "dgCMatrix"))
  }
  if (!inherits(x, "sparseMatrix")) {
    x <- Matrix::Matrix(as_matrix(x), sparse = TRUE)
  }
  if (inherits(x, "dgCMatrix")) {
    return(x)
  }

  x <- methods::as(x, "generalMatrix")
  x <- methods::as(x, "dMatrix")
  methods::as(x, "CsparseMatrix")
}
