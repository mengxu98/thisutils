# Split indices.

An optimised version of split for the special case of splitting row
indices into groups.

## Usage

``` r
split_indices(group, n = 0L)
```

## Arguments

- group:

  Integer indices

- n:

  The largest integer (may not appear in index). This is hint: if the
  largest value of `group` is bigger than `n`, the output will silently
  expand.

## Value

A list of vectors of indices.

## References

<https://github.com/hadley/plyr/blob/d57f9377eb5d56107ba3136775f2f0f005f33aa3/src/split-numeric.cpp#L20>

## Examples

``` r
split_indices(sample(10, 100, rep = TRUE))
#> [[1]]
#>  [1]  2 14 25 26 50 65 75 87 89 91
#> 
#> [[2]]
#> [1] 19 30 31 39 48 49 93
#> 
#> [[3]]
#> [1] 22 28 46 47
#> 
#> [[4]]
#>  [1]  4  6 16 17 24 33 35 37 43 53 59 76 82 83 98
#> 
#> [[5]]
#> [1]   1   8  21  38  45  51  58  64 100
#> 
#> [[6]]
#> [1] 32 44 61 62 67 70 79
#> 
#> [[7]]
#>  [1]  3  5 11 15 18 34 42 52 55 63 71 77 80 84
#> 
#> [[8]]
#>  [1]  9 13 27 29 56 66 69 81 90 95
#> 
#> [[9]]
#>  [1]  7 12 20 36 40 60 68 74 78 85 86 92 94 97
#> 
#> [[10]]
#>  [1] 10 23 41 54 57 72 73 88 96 99
#> 
split_indices(sample(10, 100, rep = TRUE), 10)
#> [[1]]
#>  [1]  4  5  7 17 20 21 56 57 59 62 82 91 95 97
#> 
#> [[2]]
#> [1]   2  49  61  96 100
#> 
#> [[3]]
#>  [1]  3 13 37 41 47 48 50 51 65 67 92
#> 
#> [[4]]
#> [1] 18 53 60 64 85 88
#> 
#> [[5]]
#>  [1]  6 27 28 35 55 69 71 73 76 77 80 81
#> 
#> [[6]]
#> [1]  1 26 32 58 66 93 99
#> 
#> [[7]]
#>  [1]  8 10 11 15 19 22 25 33 38 42 52 79 86 87 90 94
#> 
#> [[8]]
#>  [1] 23 29 30 31 34 43 45 54 72 74
#> 
#> [[9]]
#> [1] 12 39 40 46 63 68 70 83 84
#> 
#> [[10]]
#>  [1]  9 14 16 24 36 44 75 78 89 98
#> 
```
