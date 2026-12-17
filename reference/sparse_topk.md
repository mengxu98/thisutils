# Sparse matrix top-k selection

For each column or row of a sparse `dgCMatrix`, extract the top `k`
matrix elements and their indices. By default, unstored positions
participate with their matrix value of zero. For column-wise selection,
this gives the same semantics as
[`dense_topk()`](https://mengxu98.github.io/thisutils/reference/dense_topk.md).

## Usage

``` r
sparse_topk(
  x,
  k,
  by = c("col", "row"),
  decreasing = TRUE,
  include_implicit_zeros = TRUE
)
```

## Arguments

- x:

  A `dgCMatrix` (or something coercible to one).

- k:

  Number of top entries to retain per column or row. Must be a positive
  integer.

- by:

  Direction of selection: `"col"` ranks row entries independently within
  each column, while `"row"` ranks column entries independently within
  each row.

- decreasing:

  Whether to sort in decreasing order (largest values first). Default is
  `TRUE`.

- include_implicit_zeros:

  Whether unstored sparse positions participate as zeros. The default,
  `TRUE`, gives ordinary matrix semantics. Set to `FALSE` to rank only
  stored entries; for that use case, prefer the more explicit
  [`sparse_topk_stored()`](https://mengxu98.github.io/thisutils/reference/sparse_topk_stored.md).

## Value

A list with two components:

- idx:

  Integer matrix of 1-based indices into the opposite dimension.

- value:

  Numeric matrix of corresponding values.

Both matrices have `ncol(x)` rows when `by = "col"` and `nrow(x)` rows
when `by = "row"`.

## Examples

``` r
m <- Matrix::rsparsematrix(10, 20, density = 0.3)
sparse_topk(m, k = 3, by = "col")
#> $idx
#>       [,1] [,2] [,3]
#>  [1,]    1    2    3
#>  [2,]    8    1    4
#>  [3,]    8    4    6
#>  [4,]    1    3    4
#>  [5,]    4    1    2
#>  [6,]    9    1    3
#>  [7,]    6    2    1
#>  [8,]    5    2    4
#>  [9,]    9    1    2
#> [10,]    4    1    2
#> [11,]    6    1    2
#> [12,]    1    2    3
#> [13,]    1    2    3
#> [14,]    8    2    3
#> [15,]    1    2    3
#> [16,]    6    1    2
#> [17,]    3   10    2
#> [18,]    9   10    8
#> [19,]    9   10    4
#> [20,]    1    2    3
#> 
#> $value
#>        [,1]  [,2]   [,3]
#>  [1,] 0.000 0.000 0.0000
#>  [2,] 0.460 0.000 0.0000
#>  [3,] 1.600 0.000 0.0000
#>  [4,] 0.000 0.000 0.0000
#>  [5,] 1.300 0.460 0.0000
#>  [6,] 1.500 1.200 0.0000
#>  [7,] 0.240 0.016 0.0000
#>  [8,] 1.500 0.630 0.5300
#>  [9,] 0.083 0.000 0.0000
#> [10,] 1.300 0.000 0.0000
#> [11,] 0.850 0.000 0.0000
#> [12,] 0.000 0.000 0.0000
#> [13,] 0.030 0.000 0.0000
#> [14,] 0.460 0.000 0.0000
#> [15,] 0.710 0.000 0.0000
#> [16,] 2.000 0.690 0.5100
#> [17,] 1.600 0.440 0.0049
#> [18,] 0.820 0.590 0.0400
#> [19,] 1.100 0.910 0.7800
#> [20,] 0.000 0.000 0.0000
#> 
sparse_topk(m, k = 3, by = "row")
#> $idx
#>       [,1] [,2] [,3]
#>  [1,]    6   15   16
#>  [2,]    8   16    7
#>  [3,]   17    1    4
#>  [4,]    5   10   19
#>  [5,]    8    1    2
#>  [6,]   16   11    7
#>  [7,]   19    2    3
#>  [8,]    3    2   14
#>  [9,]    6   19   18
#> [10,]   19   18   17
#> 
#> $value
#>       [,1] [,2]  [,3]
#>  [1,] 1.20 0.71 0.690
#>  [2,] 0.63 0.51 0.016
#>  [3,] 1.60 0.00 0.000
#>  [4,] 1.30 1.30 0.780
#>  [5,] 1.50 0.00 0.000
#>  [6,] 2.00 0.85 0.240
#>  [7,] 0.65 0.00 0.000
#>  [8,] 1.60 0.46 0.460
#>  [9,] 1.50 1.10 0.820
#> [10,] 0.91 0.59 0.440
#> 
```
