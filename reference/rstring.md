# Make a nearly-guaranteed unique string

`rstring()` makes a string that is statically extremely likely to be
unique (using default options).

## Usage

``` r
rstring(n, x = 12, filesafe = TRUE)
```

## Arguments

- n:

  Numeric integer: How many strings to make (default is 1).

- x:

  Numeric integer: Number of letters and digits to use to make the
  string. Default is 12, leading to a probability of two matching random
  strings of \<3.7E-18 if `filesafe = TRUE` and \<3.1E-22 if `FALSE`.

- filesafe:

  Logical: If `TRUE` (default), make file-safe names (leading character
  is a letter).

## Value

Character.

## Examples

``` r

rstring(1)
#> [1] "E98uaphjIGF9"
rstring(5)
#> [1] "H6tlfCT5FKPX" "J8EXSL0yYWb2" "ssLBuBCEQAPO" "wJm63GvazM80" "pfh5oMdapHFM"
rstring(5, 3)
#> [1] "fnP" "dIq" "iBQ" "QvV" "JMc"
```
