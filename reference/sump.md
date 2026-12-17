# Sum P-value

Sum P-value

## Usage

``` r
sump(p)
```

## Arguments

- p:

  A vector of P-values.

## Value

A list with combined P-value `p`, conservative bound `conservativep`,
and valid input P-values `validp`.

## References

Edgington, E. S. (1972). An additive method for combining probability
values from independent experiments. *Journal of Psychology*, 80(2),
351-363.
[doi:10.1080/00223980.1972.9924813](https://doi.org/10.1080/00223980.1972.9924813)

Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
<https://CRAN.R-project.org/package=metap>

## Examples

``` r
p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
sump(p)
#> $p
#> [1] 6.328125e-07
#> 
#> $conservativep
#> [1] 6.328125e-07
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
```
