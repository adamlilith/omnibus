# Replace backslash with forward slash

This function is helpful for Windows systems, where paths are usually
expressed with left slashes, whereas `R` requires right slashes.

## Usage

``` r
forwardSlash(x)
```

## Arguments

- x:

  A string.

## Value

Character.

## Examples

``` r

forwardSlash("C:\\ecology\\main project")
#> [1] "C:/ecology/main project"
```
