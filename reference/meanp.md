# Mean P-value

Mean P-value

## Usage

``` r
meanp(p)
```

## Arguments

- p:

  A vector of P-values.

## Value

A list with z-statistic `z`, combined P-value `p`, and valid input
P-values `validp`.

## References

Edgington, E. S. (1972). A normal curve method for combining probability
values from independent experiments. *Journal of Psychology*, 82(1),
85-89.
[doi:10.1080/00223980.1972.9916970](https://doi.org/10.1080/00223980.1972.9916970)

Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
<https://CRAN.R-project.org/package=metap>

## Examples

``` r
p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
meanp(p)
#> $z
#> [1] 3.640604
#> 
#> $p
#> [1] 0.0001359994
#> 
#> $validp
#> [1] 0.01 0.02 0.03 0.04 0.05
#> 
```
