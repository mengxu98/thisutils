# Vote P-value

Vote P-value

## Usage

``` r
votep(p, alpha = 0.5)
```

## Arguments

- p:

  A vector of P-values.

- alpha:

  The significance level.

## Value

A list with combined P-value `p`, positive vote count `pos`, negative
vote count `neg`, `alpha`, and valid input P-values `validp`.

## References

Becker, B. J. (1994). Combining significance levels. In *The Handbook of
Research Synthesis* (pp. 215-230). Russell Sage Foundation.

Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
<https://CRAN.R-project.org/package=metap>

## Examples

``` r
p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
votep(p)
#> $p
#> [1] 0.03125
#> 
#> $pos
#> [1] 5
#> 
#> $neg
#> [1] 0
#> 
#> $alpha
#> [1] 0.5
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
votep(p, alpha = 0.01)
#> ! [2026-12-22 03:13:16] All P-values are within specified limits of alpha
#> Warning: All P-values are within specified limits of alpha
#> $p
#> [1] 1
#> 
#> $pos
#> [1] 0
#> 
#> $neg
#> [1] 0
#> 
#> $alpha
#> [1] 0.01
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
```
