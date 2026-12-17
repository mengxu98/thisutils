# Check and remove R packages

Check and remove R packages

## Usage

``` r
remove_r(packages, lib = .libPaths()[1], verbose = TRUE)
```

## Arguments

- packages:

  Package to be removed.

- lib:

  The location of the library directories where to remove the packages.

- verbose:

  Whether to print formatted output. If `NULL`, uses
  `options(log_message.verbose)` or `TRUE` when that option is unset.
  Warnings still signal and errors still stop when `FALSE`.

## Value

Named list of logical values indicating whether each package is absent
after removal.
