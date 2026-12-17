# Find nearest neighbors

Find nearest neighbors within a reference matrix or from a query matrix
to a reference matrix using `BiocNeighbors`. Standardizes matrix
coercion, distance metric, and self-neighbor removal.

## Usage

``` r
find_knn(
  reference,
  query = NULL,
  k,
  metric = c("euclidean", "cosine"),
  exclude_self = FALSE,
  cores = 1L
)
```

## Arguments

- reference:

  Numeric reference matrix with observations in rows.

- query:

  Optional numeric query matrix with the same number of columns.

- k:

  Number of nearest neighbors to return.

- metric:

  Distance metric: `"euclidean"` or `"cosine"`.

- exclude_self:

  Whether to remove self-neighbors when `query` is `NULL`.

- cores:

  Number of CPU threads, normalized with
  [`detect_cores()`](https://mengxu98.github.io/thisutils/reference/detect_cores.md).

## Value

A list with integer matrix `idx` and numeric matrix `dist`.
