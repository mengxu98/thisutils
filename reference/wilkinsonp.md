# Wilkinson's P-value

Wilkinson's P-value

## Usage

``` r
wilkinsonp(p, r = 1, alpha = 0.05, log_p = FALSE)
```

## Arguments

- p:

  A vector of P-values.

- r:

  The number of studies to include in the P-value calculation.

- alpha:

  The significance level.

- log_p:

  Whether to return the log of the P-value.

## Value

A list with combined P-value `p`, order statistic `pr`, `r`, critical
threshold `critp`, `alpha`, and valid input P-values `validp`.

## References

Wilkinson, B. (1951). A statistical consideration in psychological
research. *Psychological Bulletin*, 48(2), 156-158.
[doi:10.1037/h0059111](https://doi.org/10.1037/h0059111)

Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
<https://CRAN.R-project.org/package=metap>

## Examples

``` r
p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
wilkinsonp(p)
#> $p
#> [1] 0.04900995
#> 
#> $pr
#> [1] 0.01
#> 
#> $r
#> [1] 1
#> 
#> $critp
#> [1] 0.01020622
#> 
#> $alpha
#> [1] 0.05
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
wilkinsonp(p, r = 2)
#> $p
#> [1] 0.003842387
#> 
#> $pr
#> [1] 0.02
#> 
#> $r
#> [1] 2
#> 
#> $critp
#> [1] 0.07644039
#> 
#> $alpha
#> [1] 0.05
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
wilkinsonp(p, alpha = 0.01)
#> $p
#> [1] 0.04900995
#> 
#> $pr
#> [1] 0.01
#> 
#> $r
#> [1] 1
#> 
#> $critp
#> [1] 0.002008048
#> 
#> $alpha
#> [1] 0.01
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
wilkinsonp(p, log_p = TRUE)
#> $p
#> [1] -3.015732
#> 
#> $pr
#> [1] 0.01
#> 
#> $r
#> [1] 1
#> 
#> $critp
#> [1] 0.01020622
#> 
#> $alpha
#> [1] 0.05
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
```
