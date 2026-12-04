# Capitalize first letter of a string

Capitalize the first letter of a string or the first letters of a list
of strings.

## Usage

``` r
capIt(x)
```

## Arguments

- x:

  Character or character vector.

## Value

Character or character vector.

## See also

[`toupper()`](https://rdrr.io/r/base/chartr.html),
[`tolower()`](https://rdrr.io/r/base/chartr.html),

## Examples

``` r
x <- c('shots', 'were', 'exchanged at the ', 'hospital.')
capIt(x)
#>              shots               were  exchanged at the           hospital. 
#>            "Shots"             "Were" "Exchanged At The"        "Hospital." 
```
