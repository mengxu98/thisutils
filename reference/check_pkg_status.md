# Check if a package is installed with the specified version

Check if a package is installed with the specified version

## Usage

``` r
check_pkg_status(pkg, version = NULL, lib = .libPaths())
```

## Arguments

- pkg:

  A single package name.

- version:

  Exact version to match, or `NULL` to check only for installation.

- lib:

  Library directories in search order. By default, all directories in
  [`.libPaths()`](https://rdrr.io/r/base/libPaths.html) are searched.
  Only the first installation of `pkg` counts.

## Value

`TRUE` if the first installation satisfies the request, otherwise
`FALSE`.
