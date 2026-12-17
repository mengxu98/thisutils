# Get a function from a namespace

Get a function from a namespace

## Usage

``` r
get_namespace_fun(pkg, fun)
```

## Arguments

- pkg:

  The name of the package.

- fun:

  The name of the function.

## Value

Function object, or `NULL` if not found in the namespace.

## Examples

``` r
fn <- get_namespace_fun("base", "mean")
fn(1:5)
#> [1] 3
```
