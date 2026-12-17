# Maximum P-value

Maximum P-value

## Usage

``` r
maximump(p, alpha = 0.05, log_p = FALSE)
```

## Arguments

- p:

  A vector of P-values.

- alpha:

  The significance level.

- log_p:

  Whether to return the log of the P-value.

## Value

A list with combined P-value `p`, maximum valid P-value `pr`, `r`,
critical threshold `critp`, `alpha`, and valid input P-values `validp`.

## References

Wilkinson, B. (1951). A statistical consideration in psychological
research. *Psychological Bulletin*, 48(2), 156-158.
[doi:10.1037/h0059111](https://doi.org/10.1037/h0059111)

Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
<https://CRAN.R-project.org/package=metap>

## Examples

``` r
p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
maximump(p)
#> $p
#> [1] 3.125e-07
#> 
#> $pr
#> [1] 0.05
#> 
#> $r
#> [1] 5
#> 
#> $critp
#> [1] 0.5492803
#> 
#> $alpha
#> [1] 0.05
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
maximump(p, alpha = 0.01)
#> $p
#> [1] 3.125e-07
#> 
#> $pr
#> [1] 0.05
#> 
#> $r
#> [1] 5
#> 
#> $critp
#> [1] 0.3981072
#> 
#> $alpha
#> [1] 0.01
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
maximump(p, log_p = TRUE)
#> $p
#> [1] -14.97866
#> 
#> $pr
#> [1] 0.05
#> 
#> $r
#> [1] 5
#> 
#> $critp
#> [1] 0.5492803
#> 
#> $alpha
#> [1] 0.05
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
```
