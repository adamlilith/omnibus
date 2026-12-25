# Partial matching of strings with error checking

This function is the same as
[`pmatch()`](https://rdrr.io/r/base/pmatch.html), but it can throw an
error instead of `NA` if not match is found, and can be forced to throw
the error if more than the desired number of matches is found. If a
value matches some values in `table` partially and others exactly, then
only the exact match is returned, unless `useFirst` is `TRUE` (e.g.,
`'cat'` matches `'cat'` and not `'caterpillar'`).

## Usage

``` r
pmatchSafe(
  x,
  table,
  useFirst = FALSE,
  error = TRUE,
  ignoreCase = TRUE,
  nmax = length(x),
  ...
)
```

## Arguments

- x:

  Character: String to match.

- table:

  Character vector: Values to which to match.

- useFirst:

  Logical: If `TRUE`, and there is more than one match for a given `x`,
  then the first value in `table` that matches `x` will be returned
  (without an error or warning). This applies even if a later value in
  `table` matches `x` exactly.

- error:

  Logical: If no match is found, return an error? If `FALSE`, then `NA`
  is returned for each value of `x` with no match. An `NA` in `x` never
  matches anything, so is treated the same way.

- ignoreCase:

  Logical: If `TRUE` (default), ignore the case of values in `x` and
  `table` when checking for matches. If `TRUE`, `useFirst` is `FALSE`,
  and more than one value in `table` matches exactly except for case,
  then the value with the same case as `x` is returned, if there is one.

- nmax:

  Positive numeric integer: Maximum allowable number of matches. If more
  than this number of matches is found, an error will be thrown
  (regardless of the value of `error`).

- ...:

  Arguments to pass to [`pmatch()`](https://rdrr.io/r/base/pmatch.html).

## Value

One or more of the values in `table`, in the same order as the values in
`x` that they match. If a value in `x` partially matches more than one
value in `table` (and matches none exactly), its matches are returned
together, in the order in which they appear in `table`. If
`error = FALSE`, values of `x` with no match are returned as `NA`.

## Examples

``` r

pmatchSafe('ap', c('apples', 'oranges', 'bananas'))
#> [1] "apples"

pmatchSafe('AP', c('apples', 'oranges', 'bananas'))
#> [1] "apples"

pmatchSafe('AP', c('apples', 'oranges', 'bananas'),
    ignoreCase = FALSE, error = FALSE)
#> [1] NA

# Output is in the same order as the input:
pmatchSafe(c('ba', 'ap'), c('apples', 'oranges', 'bananas'))
#> [1] "bananas" "apples" 
pmatchSafe(c('or', 'ba', 'ap'), c('apples', 'oranges', 'bananas'))
#> [1] "oranges" "bananas" "apples" 

# Exact matches are chosen over partial matches:
pmatchSafe('cat', c('caterpillar', 'cat', 'catfish'))
#> [1] "cat"

# ...unless the first match is requested:
pmatchSafe('cat', c('caterpillar', 'cat', 'catfish'), useFirst = TRUE)
#> [1] "caterpillar"

# No match:
tryCatch(
    pmatchSafe('kumquats', c('apples', 'oranges', 'bananas')),
  error = function(cond) FALSE
)
#> [1] FALSE

pmatchSafe('kumquats', c('apples', 'oranges', 'bananas'), error = FALSE)
#> [1] NA

pmatchSafe(c('ap', 'corn'), c('apples', 'oranges', 'bananas'), error = FALSE)
#> [1] "apples" NA      

# NAs in the input are treated as having no match:
pmatchSafe(c('ba', NA, 'ap'), c('apples', 'oranges', 'bananas'), error = FALSE)
#> [1] "bananas" NA        "apples" 

# Too many matches:
tryCatch(
    pmatchSafe(c('ap', 'ba'), c('apples', 'oranges', 'bananas'), nmax = 1),
  error=function(cond) FALSE
)
#> [1] FALSE
```
