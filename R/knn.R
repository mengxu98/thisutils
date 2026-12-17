#' @title Find nearest neighbors
#'
#' @description
#' Find nearest neighbors within a reference matrix or from a query matrix to a
#' reference matrix using `BiocNeighbors`. Standardizes matrix coercion,
#' distance metric, and self-neighbor removal.
#'
#' @md
#' @param reference Numeric reference matrix with observations in rows.
#' @param query Optional numeric query matrix with the same number of columns.
#' @param k Number of nearest neighbors to return.
#' @param metric Distance metric: `"euclidean"` or `"cosine"`.
#' @param exclude_self Whether to remove self-neighbors when `query` is `NULL`.
#' @param cores Number of CPU threads, normalized with [detect_cores()].
#'
#' @return A list with integer matrix `idx` and numeric matrix `dist`.
#'
#' @export
find_knn <- function(
  reference,
  query = NULL,
  k,
  metric = c("euclidean", "cosine"),
  exclude_self = FALSE,
  cores = 1L
) {
  check_r("BiocNeighbors", install = FALSE, verbose = FALSE, strict = TRUE)
  validate_logical_scalar(exclude_self, "exclude_self")
  k <- validate_positive_int_scalar(k, "k")
  cores <- detect_cores(max_threads = cores)
  metric <- match.arg(metric)
  distance <- switch(metric, euclidean = "Euclidean", cosine = "Cosine")
  kmknn_param <- get_namespace_fun("BiocNeighbors", "KmknnParam")
  reference <- as.matrix(reference)
  storage.mode(reference) <- "double"
  if (is.null(query)) {
    find_knn_fn <- get_namespace_fun("BiocNeighbors", "findKNN")
    knn <- find_knn_fn(
      reference,
      k = k,
      BNPARAM = kmknn_param(distance = distance),
      num.threads = cores
    )
  } else {
    query_knn_fn <- get_namespace_fun("BiocNeighbors", "queryKNN")
    query <- as.matrix(query)
    storage.mode(query) <- "double"
    if (ncol(reference) != ncol(query)) {
      log_message(
        "{.arg reference} and {.arg query} must have the same number of columns",
        message_type = "error"
      )
    }
    knn <- query_knn_fn(
      X = reference,
      query = query,
      k = k,
      BNPARAM = kmknn_param(distance = distance),
      num.threads = cores
    )
  }
  list(idx = knn[["index"]], dist = knn[["distance"]])
}
