#' @title Collapse sparse matrix rows by group
#'
#' @md
#' @param x A sparse matrix.
#' @param group A vector defining the output row groups.
#'
#' @return A sparse matrix with rows collapsed by `group`.
#'
#' @export
#' @examples
#' mat <- Matrix::Matrix(
#'   matrix(c(1, 0, 2, 0, 3, 4), nrow = 3, byrow = TRUE),
#'   sparse = TRUE
#' )
#' collapse_sparse_rows(mat, c("g1", "g1", "g2"))
collapse_sparse_rows <- function(x, group) {
  if (length(group) != nrow(x)) {
    log_message(
      "{.arg group} length must match the number of rows of {.arg x}",
      message_type = "error"
    )
  }

  group <- as.character(group)
  keep <- !is.na(group) & nzchar(group)
  x <- x[keep, , drop = FALSE]
  group <- group[keep]

  levels_use <- unique(group)
  matrix_summary <- Matrix::summary(x)
  i_new <- match(group[matrix_summary$i], levels_use)

  Matrix::sparseMatrix(
    i = i_new,
    j = matrix_summary$j,
    x = matrix_summary$x,
    dims = c(length(levels_use), ncol(x)),
    dimnames = list(levels_use, colnames(x))
  )
}

#' @title Sum matrix columns by group
#'
#' @md
#' @param x A numeric matrix or a two-dimensional matrix object that supports
#'   multiplication by a sparse Matrix.
#' @param groups A vector of non-missing, non-empty group labels, one per
#'   column of `x`. Labels are converted to character.
#'
#' @return A matrix object with one column per group in first-appearance order.
#'   Row names are preserved. Sparse Matrix input gives sparse output, and
#'   missing matrix values propagate within their group.
#' @export
#'
#' @examples
#' x <- matrix(1:6, nrow = 2)
#' sum_columns_by_group(x, c("b", "a", "b"))
sum_columns_by_group <- function(x, groups) {
  UseMethod("sum_columns_by_group")
}

#' @rdname sum_columns_by_group
#' @export
sum_columns_by_group.default <- function(x, groups) {
  if (length(dim(x)) != 2L) {
    log_message("{.arg x} must be a matrix", message_type = "error")
  }
  groups <- as.character(groups)
  if (length(groups) != ncol(x) || anyNA(groups) || any(!nzchar(groups))) {
    log_message(
      "{.arg groups} must contain one non-missing, non-empty label per column of {.arg x}",
      message_type = "error"
    )
  }
  group_levels <- unique(groups)
  membership <- Matrix::sparseMatrix(
    i = seq_along(groups),
    j = match(groups, group_levels),
    x = 1,
    dims = c(ncol(x), length(group_levels)),
    dimnames = list(colnames(x), group_levels)
  )
  out <- x %*% membership
  rownames(out) <- rownames(x)
  colnames(out) <- group_levels
  out
}

#' @title Average matrix columns by group
#'
#' @md
#' @inheritParams sum_columns_by_group
#'
#' @return A matrix object with one column per group in first-appearance order,
#'   containing column-wise group means. Row names are preserved.
#' @export
#'
#' @examples
#' x <- matrix(1:6, nrow = 2)
#' mean_columns_by_group(x, c("b", "a", "b"))
mean_columns_by_group <- function(x, groups) {
  UseMethod("mean_columns_by_group")
}

#' @rdname mean_columns_by_group
#' @export
mean_columns_by_group.default <- function(x, groups) {
  sums <- sum_columns_by_group(x, groups)
  groups <- as.character(groups)
  group_levels <- unique(groups)
  sizes <- tabulate(match(groups, group_levels), nbins = length(group_levels))
  if (inherits(sums, "dgCMatrix")) {
    sums@x <- sums@x / rep(sizes, diff(sums@p))
    return(sums)
  }
  sweep(as.matrix(sums), 2L, sizes, "/")
}

#' @title Count non-zero entries per row
#'
#' @md
#' @param x A dense or sparse matrix.
#' @param positive_only Whether to count only strictly positive entries (`> 0`).
#'   When `FALSE`, counts all non-zero stored entries (`!= 0`). Default is `TRUE`.
#'
#' @return A named numeric vector of non-zero entry counts per row.
#' @export
#'
#' @examples
#' row_nnz(Matrix::Matrix(matrix(c(0, 1, -2, 3), nrow = 2), sparse = TRUE))
row_nnz <- function(x, positive_only = TRUE) {
  UseMethod("row_nnz")
}

#' @rdname row_nnz
#' @export
row_nnz.default <- function(x, positive_only = TRUE) {
  if (inherits(x, "dgCMatrix")) {
    return(sparse_nnz_impl(
      x,
      by_row = TRUE,
      positive_only = isTRUE(positive_only)
    ))
  }
  out <- if (isTRUE(positive_only)) {
    as.numeric(Matrix::rowSums(x > 0))
  } else {
    as.numeric(Matrix::rowSums(x != 0))
  }
  names(out) <- rownames(x)
  out
}

#' @title Count non-zero entries per column
#'
#' @md
#' @inheritParams row_nnz
#'
#' @return A named numeric vector of non-zero entry counts per column.
#' @export
#'
#' @examples
#' col_nnz(Matrix::Matrix(matrix(c(0, 1, -2, 3), nrow = 2), sparse = TRUE))
col_nnz <- function(x, positive_only = TRUE) {
  UseMethod("col_nnz")
}

#' @rdname col_nnz
#' @export
col_nnz.default <- function(x, positive_only = TRUE) {
  if (inherits(x, "dgCMatrix")) {
    return(sparse_nnz_impl(
      x,
      by_row = FALSE,
      positive_only = isTRUE(positive_only)
    ))
  }
  out <- if (isTRUE(positive_only)) {
    as.numeric(Matrix::colSums(x > 0))
  } else {
    as.numeric(Matrix::colSums(x != 0))
  }
  names(out) <- colnames(x)
  out
}

sparse_matrix_maxima <- function(x, margin = 1L, na_rm = TRUE) {
  x <- as_dgc_matrix(x)
  if (identical(margin, 1L)) {
    x <- Matrix::t(x)
  }
  nr <- nrow(x)
  nc <- ncol(x)
  out <- if (nr > 0L) {
    rep(0, nc)
  } else {
    rep(-Inf, nc)
  }
  names(out) <- colnames(x)
  if (nr == 0L || nc == 0L) {
    return(out)
  }
  sm <- Matrix::summary(x)
  if (nrow(sm) == 0L) {
    return(out)
  }
  stored_n <- tabulate(sm$j, nbins = nc)
  maxima <- tapply(sm$x, sm$j, max, na.rm = na_rm)
  idx <- as.integer(names(maxima))
  implicit_zero <- stored_n[idx] < nr
  values <- as.numeric(maxima)
  values[implicit_zero] <- pmax(values[implicit_zero], 0)
  out[idx] <- values
  out
}

#' @title Column maxima
#'
#' @md
#' @param x A dense or sparse matrix, or an object with a registered method.
#' @param na_rm Whether to ignore `NA` values.
#'
#' @return A numeric vector of column maxima. Implicit sparse zeros are
#' treated as zero.
#'
#' @export
#'
#' @examples
#' col_maxs(matrix(c(-2, 0, 3, 1), nrow = 2))
col_maxs <- function(x, na_rm = TRUE) {
  UseMethod("col_maxs")
}

#' @export
col_maxs.default <- function(x, na_rm = TRUE) {
  if (inherits(x, "sparseMatrix")) {
    return(sparse_matrix_maxima(x, margin = 2L, na_rm = na_rm))
  }
  stats::setNames(apply(as.matrix(x), 2L, max, na.rm = na_rm), colnames(x))
}

#' @title Row maxima
#'
#' @md
#' @inheritParams col_maxs
#'
#' @return A numeric vector of row maxima. Implicit sparse zeros are
#' treated as zero.
#'
#' @export
#'
#' @examples
#' row_maxs(matrix(c(-2, 0, 3, 1), nrow = 2))
row_maxs <- function(x, na_rm = TRUE) {
  UseMethod("row_maxs")
}

#' @export
row_maxs.default <- function(x, na_rm = TRUE) {
  if (inherits(x, "sparseMatrix")) {
    return(sparse_matrix_maxima(x, margin = 1L, na_rm = na_rm))
  }
  stats::setNames(apply(as.matrix(x), 1L, max, na.rm = na_rm), rownames(x))
}

aggregate_summary_fun <- list(
  mean = function(x) base::mean(x, na.rm = TRUE),
  sum = base::sum,
  max = function(x) base::max(x, na.rm = TRUE),
  min = function(x) base::min(x, na.rm = TRUE)
)

sparse_model_cast <- function(
  data,
  formula,
  fun_aggregate = "sum",
  value_var = NULL,
  as_factors = FALSE,
  factor_nas = TRUE,
  drop_unused_levels = TRUE
) {
  values <- 1
  if (!is.null(value_var)) {
    values <- data[, value_var]
  }
  alltms <- stats::terms(formula, data = data)
  response <- rownames(
    attr(alltms, "factors")
  )[attr(alltms, "response")]
  tm <- attr(alltms, "term.labels")
  interactions <- tm[grep(":", tm)]
  simple <- setdiff(tm, interactions)
  i2 <- strsplit(interactions, ":")
  newterms <- unlist(
    lapply(
      i2,
      function(x) {
        paste("paste(", paste(x, collapse = ","), ",", "sep='_'", ")")
      }
    )
  )
  newterms <- c(simple, newterms)
  newformula <- stats::as.formula(
    paste("~0+", paste(newterms, collapse = "+"))
  )
  allvars <- all.vars(alltms)
  data <- data[, c(allvars), drop = FALSE]
  if (as_factors) {
    data <- data.frame(lapply(data, as.factor))
  }
  characters <- unlist(lapply(data, is.character))
  data[, characters] <- lapply(
    data[, characters, drop = FALSE],
    as.factor
  )
  factors <- unlist(lapply(data, is.factor))
  data[, factors] <- lapply(
    data[, factors, drop = FALSE],
    function(x) {
      if (factor_nas) {
        if (any(is.na(x))) {
          levels(x) <- c(levels(x), "NA")
          x[is.na(x)] <- "NA"
        }
      }
      if (drop_unused_levels) {
        if (nlevels(x) != length(stats::na.omit(unique(x)))) {
          x <- factor(as.character(x))
        }
      }
      y <- stats::contrasts(x, contrasts = FALSE, sparse = TRUE)
      attr(x, "contrasts") <- y
      x
    }
  )
  attr(data, "na.action") <- stats::na.pass
  result <- Matrix::sparse.model.matrix(
    newformula,
    data,
    drop.unused.levels = FALSE,
    row.names = FALSE
  )
  broken_names <- grep("paste(", colnames(result), fixed = TRUE)
  colnames(result)[broken_names] <- lapply(
    colnames(result)[broken_names],
    function(x) {
      x <- gsub("paste(", replacement = "", x = x, fixed = TRUE)
      x <- gsub(pattern = ", ", replacement = "_", x = x, fixed = TRUE)
      x <- gsub(
        pattern = '_sep = \"_\")',
        replacement = "",
        x = x,
        fixed = TRUE
      )
      x
    }
  )
  result <- result * values
  if (isTRUE(response > 0)) {
    responses <- all.vars(
      stats::terms(stats::as.formula(paste(response, "~0")))
    )
    result <- fast_aggregate(
      result,
      data[, responses, drop = FALSE],
      fun = fun_aggregate
    )
  }
  result
}

#' @title Fast sparse aggregation
#'
#' @md
#' @param x A matrix. Dense inputs are coerced to a sparse matrix.
#' @param groupings Group labels, recycled to a one-column data frame.
#' @param form Optional model formula used to build the grouping design.
#' @param fun Aggregation: `"sum"`, `"mean"`, or `"count"`.
#' @param ... Additional parameters to other functions.
#'
#' @return A sparse matrix with groups in rows.
#'
#' @references
#' Adapted from the `Matrix.utils` sparse aggregation design:
#' <https://github.com/cvarrichio/Matrix.utils>
#'
#' @export
#'
#' @examples
#' fast_aggregate(
#'   matrix(1:6, nrow = 3),
#'   groupings = c("a", "a", "b"),
#'   fun = "sum"
#' )
fast_aggregate <- function(
  x,
  groupings = NULL,
  form = NULL,
  fun = "sum",
  ...
) {
  if (!inherits(x, "Matrix")) {
    x <- as_matrix(x, return_sparse = TRUE)
  }
  if (identical(fun, "count")) {
    x <- x != 0
  }
  groupings2 <- groupings
  if (!is.data.frame(groupings2)) {
    groupings2 <- as.data.frame(groupings2)
  }
  groupings2 <- data.frame(lapply(groupings2, as.factor))
  groupings2 <- data.frame(interaction(groupings2, sep = "_"))
  colnames(groupings2) <- "A"
  if (is.null(form)) {
    form <- stats::as.formula("~0+.")
  }
  form <- stats::as.formula(form)
  mapping <- sparse_model_cast(groupings2, form)
  colnames(mapping) <- substring(colnames(mapping), 2)
  result <- Matrix::t(mapping) %*% x
  if (identical(fun, "mean")) {
    result <- result / as.numeric(Matrix::colSums(mapping))
  }
  result
}

#' @title Aggregate matrix over groups
#'
#' @md
#' @param x A matrix.
#' @param groups A character vector with the groups to aggregate over.
#' Length must be `nrow(x)` or `1`.
#' @param fun Summary applied to each group: `"mean"`, `"sum"`, `"count"`,
#' `"max"`, `"min"`, or a function.
#'
#' @return A sparse summary matrix with groups in rows.
#'
#' @export
#'
#' @examples
#' aggregate_matrix(
#'   matrix(1:6, nrow = 3),
#'   groups = c("a", "a", "b"),
#'   fun = "mean"
#' )
aggregate_matrix <- function(
  x,
  groups = NULL,
  fun = "mean"
) {
  if (length(groups) == nrow(x) && is.character(fun)) {
    if (fun %in% c("count", "sum", "mean")) {
      return(fast_aggregate(x = x, groupings = groups, fun = fun))
    }
  }
  if (is.character(fun)) {
    fun <- aggregate_summary_fun[[fun]]
  }
  if (!is.function(fun)) {
    log_message(
      "{.arg fun} must be a known summary name or a function",
      message_type = "error"
    )
  }
  if (length(groups) == nrow(x)) {
    group_levels <- levels(factor(groups))
    agg_mat <- vapply(
      group_levels,
      function(g) {
        chunk <- x[which(groups == g), , drop = FALSE]
        vapply(seq_len(ncol(x)), function(j) fun(chunk[, j]), numeric(1))
      },
      numeric(ncol(x))
    )
    agg_mat <- Matrix::Matrix(
      matrix(
        agg_mat,
        nrow = ncol(x),
        ncol = length(group_levels),
        dimnames = list(colnames(x), group_levels)
      ),
      sparse = TRUE
    )
  } else if (length(groups) <= 1) {
    agg_mat <- vapply(
      seq_len(ncol(x)),
      function(j) fun(x[, j]),
      numeric(1)
    )
    agg_mat <- Matrix::Matrix(
      matrix(agg_mat, ncol = 1L, dimnames = list(colnames(x), groups)),
      sparse = TRUE
    )
  } else {
    log_message(
      "Length of {.arg groups} must be either nrow(x) or 1",
      message_type = "error"
    )
  }
  Matrix::t(agg_mat)
}

#' @title Sum and count positive sparse entries by column group
#'
#' @md
#' @param x A `dgCMatrix` containing finite, non-negative values.
#' @param group A vector of one-based integer codes, one per column of `x`.
#' @param n_groups Number of output groups, including empty groups.
#' @param transform Transform applied before summation: `"identity"` or `"expm1"`.
#'
#' @return A list with dense numeric matrices `sum` and `detected`, one row
#'   per input row and one column per group code. Input row names are preserved.
#'   Counts omit stored and implicit zeros. An overflowing sum is `Inf`.
#' @export
#'
#' @examples
#' x <- Matrix::sparseMatrix(i = c(1, 2), j = c(1, 2), x = c(2, 3))
#' sparse_group_stats(x, group = c(2L, 1L), n_groups = 2L)
sparse_group_stats <- function(
  x,
  group,
  n_groups,
  transform = c("identity", "expm1")
) {
  if (!inherits(x, "dgCMatrix")) {
    log_message("{.arg x} must be a {.cls dgCMatrix}", message_type = "error")
  }
  if (
    !is.numeric(n_groups) ||
      is.complex(n_groups) ||
      length(n_groups) != 1L ||
      !is.null(dim(n_groups)) ||
      !is.finite(n_groups) ||
      n_groups < 0 ||
      n_groups > .Machine$integer.max ||
      n_groups != floor(n_groups)
  ) {
    log_message(
      "{.arg n_groups} must be a non-negative integer",
      message_type = "error"
    )
  }
  if (
    !is.numeric(group) ||
      is.complex(group) ||
      !is.null(dim(group)) ||
      length(group) != ncol(x) ||
      anyNA(group) ||
      (length(group) && (min(group) < 1 || max(group) > n_groups)) ||
      (!is.integer(group) && any(group != floor(group)))
  ) {
    log_message(
      "{.arg group} must contain one integer code between 1 and {.arg n_groups} per column",
      message_type = "error"
    )
  }
  sparse_group_stats_impl(
    x,
    as.integer(group),
    as.integer(n_groups),
    match.arg(transform) == "expm1"
  )
}
