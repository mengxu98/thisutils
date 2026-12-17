# Add a package file and print package information

Add a package file and print package information

## Usage

``` r
add_pkg_file(
  use_figlet = TRUE,
  figlet_font = "Slant",
  colors = c("red", "yellow", "green", "magenta", "cyan", "yellow", "green", "white",
    "magenta", "cyan"),
  verbose = TRUE
)
```

## Arguments

- use_figlet:

  Whether to use figlet for ASCII art generation. Default is `TRUE`.
  Details see
  [figlet](https://mengxu98.github.io/thisutils/reference/figlet.md).

- figlet_font:

  Character string, figlet font to use. Default is `"Slant"`.

- colors:

  Character vector, colors to use for the logo elements.

- verbose:

  Whether to print formatted output. If `NULL`, uses
  `options(log_message.verbose)` or `TRUE` when that option is unset.
  Warnings still signal and errors still stop when `FALSE`.

## Value

Creates a file named `R/<pkg_name>-package.R`.
