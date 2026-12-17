# Normalize numeric vector

Normalize numeric vector

## Usage

``` r
normalization(x, method = "max_min", na_rm = TRUE, ...)
```

## Arguments

- x:

  Input numeric vector.

- method:

  Method used for normalization.

- na_rm:

  Whether to remove `NA` values, and if setting `TRUE`, using `0`
  instead. Default is `TRUE`.

- ...:

  Additional parameters to other functions.

## Value

Normalized numeric vector.

## Examples

``` r
x <- c(runif(2), NA, -runif(2))
x
#> [1]  0.9297432  0.9009393         NA -0.7508822 -0.6765688
normalization(x, method = "max_min")
#> [1] 1.00000000 0.98286118 0.00000000 0.00000000 0.04421772
normalization(x, method = "maximum")
#> [1]  1.0000000  0.9690195  0.0000000 -0.8076232 -0.7276942
normalization(x, method = "sum")
#> [1]  0.2853607  0.2765201  0.0000000 -0.2304639 -0.2076553
normalization(x, method = "softmax")
#> [1] 0.43122802 0.41822957 0.00000000 0.07230089 0.07824152
normalization(x, method = "z_score")
#> [1]  0.8808109  0.8502044  0.0000000 -0.9049897 -0.8260256
normalization(x, method = "mad")
#> [1]  0.6865855  0.6623960  0.0000000 -0.7248044 -0.6623960
normalization(x, method = "unit_vector")
#> [1]  0.5660666  0.5485296  0.0000000 -0.4571685 -0.4119234
normalization(x, method = "unit_vector", na_rm = FALSE)
#> [1]  0.5660666  0.5485296         NA -0.4571685 -0.4119234
```
