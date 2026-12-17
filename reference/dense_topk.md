# Dense matrix top-k selection

For each column or row of a dense numeric matrix, extract the top `k`
elements and their indices. The default returns the largest values; set
`decreasing = FALSE` to retain the smallest values, as in
nearest-neighbor selection from a distance matrix.

## Usage

``` r
dense_topk(x, k, by = c("col", "row"), decreasing = TRUE)
```

## Arguments

- x:

  A numeric matrix (or something coercible to one).

- k:

  Number of entries to retain per column or row. Must be a positive
  integer.

- by:

  Direction of selection: `"col"` ranks row entries independently within
  each column, while `"row"` ranks column entries independently within
  each row.

- decreasing:

  Whether to sort in decreasing order (largest values first). Default is
  `TRUE`.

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
m <- matrix(stats::rnorm(100), nrow = 10)
dense_topk(m, k = 3, by = "col")
#> $idx
#>       [,1] [,2] [,3]
#>  [1,]    6    5    8
#>  [2,]    5    1    4
#>  [3,]    4    6   10
#>  [4,]    3   10    8
#>  [5,]    5    8    7
#>  [6,]    3    5    6
#>  [7,]    6    1   10
#>  [8,]    2    1    3
#>  [9,]    4    7    6
#> [10,]   10    7    9
#> 
#> $value
#>           [,1]      [,2]      [,3]
#>  [1,] 1.146228 0.6955508 0.5727396
#>  [2,] 1.719627 0.9510128 0.8574098
#>  [3,] 2.649167 1.1302073 0.9198037
#>  [4,] 1.324259 1.0051592 0.9451850
#>  [5,] 1.778429 0.9551367 0.7655990
#>  [6,] 1.971337 1.6541453 1.5122127
#>  [7,] 1.069161 1.0436125 0.4943128
#>  [8,] 1.497041 1.3079015 0.8147027
#>  [9,] 1.364435 0.9465856 0.7327500
#> [10,] 1.887474 0.9160193 0.8032832
#> 
dense_topk(m, k = 3, by = "row")
#> $idx
#>       [,1] [,2] [,3]
#>  [1,]    8    7    2
#>  [2,]    8    1    3
#>  [3,]    6    4    8
#>  [4,]    3    9    2
#>  [5,]    5    2    6
#>  [6,]    6    1    3
#>  [7,]    9   10    5
#>  [8,]    5    4    3
#>  [9,]   10    4    1
#> [10,]   10    4    3
#> 
#> $value
#>            [,1]      [,2]      [,3]
#>  [1,] 1.3079015 1.0436125 0.9510128
#>  [2,] 1.4970410 0.4071676 0.3943792
#>  [3,] 1.9713374 1.3242586 0.8147027
#>  [4,] 2.6491669 1.3644349 0.8574098
#>  [5,] 1.7784293 1.7196273 1.6541453
#>  [6,] 1.5122127 1.1462284 1.1302073
#>  [7,] 0.9465856 0.9160193 0.7655990
#>  [8,] 0.9551367 0.9451850 0.7410012
#>  [9,] 0.8032832 0.4337021 0.3747244
#> [10,] 1.8874745 1.0051592 0.9198037
#> 
dense_topk(m, k = 3, by = "col", decreasing = FALSE)
#> $idx
#>       [,1] [,2] [,3]
#>  [1,]    7   10    4
#>  [2,]    8   10    7
#>  [3,]    7    9    3
#>  [4,]    6    4    7
#>  [5,]    4    1   10
#>  [6,]    2    9    4
#>  [7,]    9    4    7
#>  [8,]    4    9    7
#>  [9,]    2   10    3
#> [10,]    5    6    2
#> 
#> $value
#>            [,1]       [,2]       [,3]
#>  [1,] -2.403096 -0.4252677 -0.2476643
#>  [2,] -1.189113 -0.9398293 -0.4221840
#>  [3,] -2.289124 -1.3162452 -0.8518571
#>  [4,] -1.001072 -0.7012317 -0.6681786
#>  [5,] -1.426257 -0.3901187 -0.3058154
#>  [6,] -1.047298 -1.0245485 -0.3836321
#>  [7,] -1.294140 -0.6557819 -0.4839749
#>  [8,] -1.869789 -0.8640360 -0.3534003
#>  [9,] -1.569082 -0.5296955 -0.3674508
#> [10,] -2.264889 -1.4088505 -1.0634574
#> 
```
