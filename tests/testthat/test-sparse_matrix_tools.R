test_that("collapse_sparse_rows aggregates rows by group", {
  mat <- Matrix::Matrix(
    matrix(
      c(1, 0, 2, 0, 3, 4),
      nrow = 3,
      byrow = TRUE,
      dimnames = list(c("a", "b", "c"), c("x", "y"))
    ),
    sparse = TRUE
  )

  out <- collapse_sparse_rows(mat, c("g1", "g1", "g2"))

  expect_s4_class(out, "dgCMatrix")
  expect_identical(rownames(out), c("g1", "g2"))
  expect_equal(
    unname(as.matrix(out)),
    matrix(c(3, 0, 3, 4), nrow = 2, byrow = TRUE)
  )
})

test_that("collapse_sparse_rows drops missing and empty groups", {
  mat <- Matrix::Matrix(
    matrix(
      c(1, 0, 2, 0, 3, 4, 5, 6),
      nrow = 4,
      byrow = TRUE,
      dimnames = list(c("a", "b", "c", "d"), c("x", "y"))
    ),
    sparse = TRUE
  )

  out <- collapse_sparse_rows(mat, c("g1", NA, "", "g2"))

  expect_identical(rownames(out), c("g1", "g2"))
  expect_equal(
    unname(as.matrix(out)),
    matrix(c(1, 0, 5, 6), nrow = 2, byrow = TRUE)
  )
})

test_that("collapse_sparse_rows errors when group length mismatches matrix rows", {
  mat <- Matrix::Matrix(matrix(1:4, nrow = 2), sparse = TRUE)

  expect_error(
    collapse_sparse_rows(mat, "g1"),
    "length must match"
  )
})

test_that("col_maxs and row_maxs match dense maxima and honor implicit zeros", {
  dense <- matrix(
    c(
      -3,
      0,
      NA,
      2,
      0,
      -4,
      0,
      1,
      -1,
      0,
      5,
      0
    ),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(paste0("r", 1:3), paste0("c", 1:4))
  )
  sparse <- Matrix::Matrix(dense, sparse = TRUE)

  expect_equal(
    col_maxs(sparse),
    apply(dense, 2, max, na.rm = TRUE)
  )
  expect_equal(
    row_maxs(sparse),
    apply(dense, 1, max, na.rm = TRUE)
  )
  expect_identical(names(col_maxs(sparse)), colnames(dense))
  expect_identical(names(row_maxs(sparse)), rownames(dense))

  sparse_neg <- Matrix::sparseMatrix(
    i = 1L,
    j = 1L,
    x = -5,
    dims = c(3, 2),
    dimnames = list(c("r1", "r2", "r3"), c("c1", "c2"))
  )
  expect_equal(unname(col_maxs(sparse_neg)), c(0, 0))
  expect_equal(unname(row_maxs(sparse_neg)), c(0, 0, 0))
})

test_that("large sparse maxima do not require a dense representation", {
  sparse <- Matrix::sparseMatrix(
    i = c(1L, 50000L),
    j = c(1L, 20000L),
    x = c(1, 2),
    dims = c(50000L, 20000L)
  )

  column_maxima <- col_maxs(sparse)
  row_maxima <- row_maxs(sparse)
  expect_length(column_maxima, 20000L)
  expect_length(row_maxima, 50000L)
  expect_equal(column_maxima[c(1L, 20000L)], c(1, 2))
  expect_equal(row_maxima[c(1L, 50000L)], c(1, 2))
  expect_equal(sum(column_maxima != 0), 2L)
  expect_equal(sum(row_maxima != 0), 2L)
})

test_that("aggregate_matrix and fast_aggregate collapse rows by group", {
  mat <- matrix(
    c(1, 2, 3, 4, 5, 6),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(c("r1", "r2", "r3"), c("x", "y"))
  )
  groups <- c("a", "a", "b")

  summed <- as.matrix(fast_aggregate(mat, groupings = groups, fun = "sum"))
  expect_equal(unname(summed["a", ]), c(4, 6))
  expect_equal(unname(summed["b", ]), c(5, 6))

  averaged <- as.matrix(aggregate_matrix(mat, groups = groups, fun = "mean"))
  expect_equal(unname(averaged["a", ]), c(2, 3))
  expect_equal(unname(averaged["b", ]), c(5, 6))
})

test_that("column group sums preserve order, missing values and matrix storage", {
  x <- matrix(
    c(1, NA, 0, 4, -2, 5),
    nrow = 2,
    dimnames = list(c("first", "second"), c("x", "y", "z"))
  )
  groups <- factor(c("b", "a", "b"), levels = c("a", "b", "unused"))
  expected <- matrix(
    c(-1, NA, 0, 4),
    nrow = 2,
    dimnames = list(rownames(x), c("b", "a"))
  )
  dense <- sum_columns_by_group(x, groups)
  sparse <- sum_columns_by_group(Matrix::Matrix(x, sparse = TRUE), groups)
  expect_s4_class(dense, "denseMatrix")
  expect_s4_class(sparse, "sparseMatrix")
  expect_identical(as.matrix(dense), expected)
  expect_identical(as.matrix(sparse), expected)
  expect_identical(
    as.matrix(sum_columns_by_group(x[, FALSE], character())),
    x[, FALSE]
  )
  expect_error(sum_columns_by_group(x, c("a", NA, "b")), "one non-missing")
  expect_error(sum_columns_by_group(x, c("a", "", "b")), "one non-missing")
  expect_error(sum_columns_by_group(x, "a"), "one non-missing")
  expect_error(sum_columns_by_group(1:3, groups), "must be a matrix")
})

test_that("sparse maxima preserve missing values and structured storage", {
  dense <- matrix(c(NA, 0, -2, -3), 2)
  sparse <- Matrix::Matrix(dense, sparse = TRUE)
  expect_equal(
    col_maxs(sparse, na_rm = FALSE),
    apply(dense, 2, max, na.rm = FALSE)
  )
  expect_equal(
    row_maxs(sparse, na_rm = FALSE),
    apply(dense, 1, max, na.rm = FALSE)
  )

  dense <- matrix(c(-1, -2, -2, -3), 2)
  symmetric <- Matrix::forceSymmetric(Matrix::Matrix(dense, sparse = TRUE))
  triangular <- Matrix::triu(Matrix::Matrix(dense, sparse = TRUE))
  for (x in list(symmetric, triangular)) {
    expect_equal(col_maxs(x), apply(as.matrix(x), 2, max))
    expect_equal(row_maxs(x), apply(as.matrix(x), 1, max))
  }
})

test_that("fast sparse means include zero values in every group", {
  dense <- matrix(
    c(0, 2, 0, 4, 0, 0),
    3,
    byrow = TRUE,
    dimnames = list(NULL, c("x", "y"))
  )
  groups <- c("a", "a", "b")
  expected <- rbind(a = c(x = 0, y = 3), b = c(x = 0, y = 0))
  for (x in list(dense, Matrix::Matrix(dense, sparse = TRUE))) {
    actual <- fast_aggregate(x, groups, fun = "mean")
    expect_equal(as.matrix(actual), expected)
    expect_equal(
      as.matrix(actual),
      as.matrix(aggregate_matrix(x, groups, "mean"))
    )
  }
})

test_that("group summaries preserve columns for all group sizes", {
  dense <- matrix(1:8, 4, byrow = TRUE, dimnames = list(NULL, c("x", "y")))
  for (x in list(dense, Matrix::Matrix(dense, sparse = TRUE))) {
    for (groups in list(c("a", "a", "b", "b"), c("a", "a", "b", "c"))) {
      levels <- sort(unique(groups))
      for (fun in list("max", "min", stats::median)) {
        summary <- if (is.character(fun)) get(fun) else fun
        expected <- do.call(
          rbind,
          lapply(levels, function(g) {
            apply(dense[groups == g, , drop = FALSE], 2, summary)
          })
        )
        rownames(expected) <- levels
        expect_equal(as.matrix(aggregate_matrix(x, groups, fun)), expected)
      }
    }
    expect_equal(
      as.matrix(aggregate_matrix(x, "all", "max")),
      matrix(c(7, 8), 1, dimnames = list("all", c("x", "y")))
    )
    expect_equal(
      as.matrix(aggregate_matrix(
        x[, "x", drop = FALSE],
        c("a", "a", "b", "b"),
        "max"
      )),
      matrix(c(3, 7), 2, dimnames = list(c("a", "b"), "x"))
    )
  }
})

test_that("sparse group statistics keep code order, zeroes, and overflow", {
  x <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 1L, 2L, 1L),
    j = c(1L, 1L, 1L, 2L, 3L, 4L),
    x = c(log(2), 0, 1000, log(3), log(4), log(5)),
    dims = c(4L, 4L),
    dimnames = list(letters[1:4], LETTERS[1:4])
  )
  before <- x@x
  groups <- c(2L, 1L, 2L, 2L)
  membership <- Matrix::sparseMatrix(
    i = seq_along(groups),
    j = groups,
    x = 1,
    dims = c(4L, 3L)
  )
  actual <- sparse_group_stats(x, groups, 3L, "expm1")
  linear <- x
  linear@x <- expm1(x@x)
  detected <- x
  detected@x <- as.numeric(x@x > 0)
  expect_identical(actual$sum, as.matrix(linear %*% membership))
  expect_identical(
    actual$detected,
    as.matrix(Matrix::drop0(detected) %*% membership)
  )
  expect_identical(x@x, before)
  expect_identical(
    sparse_group_stats(x, as.numeric(groups), 3)$sum,
    as.matrix(x %*% membership)
  )
  expect_identical(
    dim(sparse_group_stats(x[, FALSE], integer(), 0L)$sum),
    c(4L, 0L)
  )
})

test_that("sparse group statistics reject invalid codes before coercion", {
  x <- Matrix::sparseMatrix(i = 1L, j = 1L, x = 1)
  expect_error(sparse_group_stats(x, 1.9, 2), "one integer code")
  expect_error(sparse_group_stats(x, 1 + 2i, 2), "one integer code")
  expect_error(sparse_group_stats(x, NA_integer_, 2), "one integer code")
  expect_error(sparse_group_stats(x, Inf, 2), "one integer code")
  expect_error(sparse_group_stats(x, 0, 2), "one integer code")
  expect_error(sparse_group_stats(x, 3, 2), "one integer code")
  expect_error(sparse_group_stats(x, 1, 1.9), "non-negative integer")
  expect_error(sparse_group_stats(x, 1, 2 + 1i), "non-negative integer")
  expect_error(sparse_group_stats(x, 1, 2^31), "non-negative integer")
  x@x <- -1
  expect_error(sparse_group_stats(x, 1, 2), "finite, non-negative")
  x@x <- NaN
  expect_error(sparse_group_stats(x, 1, 2), "finite, non-negative")
})

test_that("sparse group statistics do not initialize the random seed", {
  x <- Matrix::sparseMatrix(i = 1L, j = 1L, x = 1)
  seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (!is.null(seed)) {
    rm(".Random.seed", envir = .GlobalEnv)
  }
  tryCatch(
    {
      sparse_group_stats(x, 1L, 1L)
      expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    },
    finally = {
      if (!is.null(seed)) {
        assign(".Random.seed", seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }
  )
})

test_that("as_dgc_matrix, row_nnz, col_nnz, and mean_columns_by_group handle sparse and dense matrices", {
  dense <- matrix(
    c(0, 2, -1, 0, 3, 4, 0, 0, 5),
    nrow = 3,
    dimnames = list(paste0("g", 1:3), paste0("c", 1:3))
  )
  sp <- as_dgc_matrix(dense)
  expect_s4_class(sp, "dgCMatrix")
  expect_equal(as.matrix(sp), dense)

  expect_identical(row_nnz(sp, positive_only = TRUE), c(g1 = 0, g2 = 2, g3 = 2))
  expect_identical(
    row_nnz(sp, positive_only = FALSE),
    c(g1 = 0, g2 = 2, g3 = 3)
  )
  expect_identical(col_nnz(sp, positive_only = TRUE), c(c1 = 1, c2 = 2, c3 = 1))
  expect_identical(
    col_nnz(sp, positive_only = FALSE),
    c(c1 = 2, c2 = 2, c3 = 1)
  )
  expect_identical(
    row_nnz(dense, positive_only = TRUE),
    c(g1 = 0, g2 = 2, g3 = 2)
  )
  expect_identical(
    col_nnz(dense, positive_only = FALSE),
    c(c1 = 2, c2 = 2, c3 = 1)
  )

  means_sp <- mean_columns_by_group(sp, c("b", "a", "b"))
  means_dn <- mean_columns_by_group(dense, c("b", "a", "b"))
  expect_s4_class(means_sp, "dgCMatrix")
  expect_equal(as.matrix(means_sp), means_dn)
  expect_identical(colnames(means_sp), c("b", "a"))
  expect_equal(
    unname(as.matrix(means_sp)),
    unname(cbind((dense[, 1] + dense[, 3]) / 2, dense[, 2]))
  )

  na_dense <- matrix(
    c(1, NA, 2, 3),
    nrow = 2,
    dimnames = list(c("g1", "g2"), c("c1", "c2"))
  )
  na_sp <- as_dgc_matrix(na_dense)
  expect_identical(
    row_nnz(na_sp, positive_only = TRUE),
    row_nnz(na_dense, positive_only = TRUE)
  )
  expect_identical(
    row_nnz(na_sp, positive_only = FALSE),
    row_nnz(na_dense, positive_only = FALSE)
  )
  expect_identical(
    col_nnz(na_sp, positive_only = TRUE),
    col_nnz(na_dense, positive_only = TRUE)
  )
  expect_identical(
    col_nnz(na_sp, positive_only = FALSE),
    col_nnz(na_dense, positive_only = FALSE)
  )

  edge_sp <- Matrix::sparseMatrix(
    i = c(1L, 2L, 3L, 4L, 1L, 2L, 4L),
    j = c(1L, 1L, 2L, 2L, 3L, 3L, 4L),
    x = c(2.0, -3.0, 0.0, NA_real_, NaN, 5.0, 1.0),
    dims = c(5L, 5L),
    dimnames = list(paste0("r", 1:5), paste0("c", 1:5))
  )
  expect_identical(
    row_nnz(edge_sp, positive_only = TRUE),
    stats::setNames(as.numeric(Matrix::rowSums(edge_sp > 0)), rownames(edge_sp))
  )
  expect_identical(
    row_nnz(edge_sp, positive_only = FALSE),
    stats::setNames(
      as.numeric(Matrix::rowSums(edge_sp != 0)),
      rownames(edge_sp)
    )
  )
  expect_identical(
    col_nnz(edge_sp, positive_only = TRUE),
    stats::setNames(as.numeric(Matrix::colSums(edge_sp > 0)), colnames(edge_sp))
  )
  expect_identical(
    col_nnz(edge_sp, positive_only = FALSE),
    stats::setNames(
      as.numeric(Matrix::colSums(edge_sp != 0)),
      colnames(edge_sp)
    )
  )
  empty_r <- edge_sp[integer(0L), , drop = FALSE]
  empty_c <- edge_sp[, integer(0L), drop = FALSE]
  expect_identical(
    row_nnz(empty_r),
    stats::setNames(as.numeric(Matrix::rowSums(empty_r > 0)), rownames(empty_r))
  )
  expect_identical(
    col_nnz(empty_r),
    stats::setNames(as.numeric(Matrix::colSums(empty_r > 0)), colnames(empty_r))
  )
  expect_identical(
    row_nnz(empty_c),
    stats::setNames(as.numeric(Matrix::rowSums(empty_c > 0)), rownames(empty_c))
  )
  expect_identical(
    col_nnz(empty_c),
    stats::setNames(as.numeric(Matrix::colSums(empty_c > 0)), colnames(empty_c))
  )
})
