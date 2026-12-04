# Force objects to have length or rows equal to the shortest

This function takes a set of vectors, data frames, or matrices and
removes the last values/rows so that they all have a length/number of
rows equal to the shortest among them.

## Usage

``` r
cull(...)
```

## Arguments

- ...:

  Vectors, matrices, or data frames.

## Value

A list with one element per object supplied as an argument to the
function.

## Examples

``` r
a <- 1:10
b <- 1:20
c <- letters
cull(a, b, c)
#> [[1]]
#>  [1]  1  2  3  4  5  6  7  8  9 10
#> 
#> [[2]]
#>  [1]  1  2  3  4  5  6  7  8  9 10
#> 
#> [[3]]
#>  [1] "a" "b" "c" "d" "e" "f" "g" "h" "i" "j"
#> 
x <- data.frame(x=1:10, y=letters[1:10])
y <- data.frame(x=1:26, y=letters)
cull(x, y)
#> [[1]]
#>     x y
#> 1   1 a
#> 2   2 b
#> 3   3 c
#> 4   4 d
#> 5   5 e
#> 6   6 f
#> 7   7 g
#> 8   8 h
#> 9   9 i
#> 10 10 j
#> 
#> [[2]]
#>     x y
#> 1   1 a
#> 2   2 b
#> 3   3 c
#> 4   4 d
#> 5   5 e
#> 6   6 f
#> 7   7 g
#> 8   8 h
#> 9   9 i
#> 10 10 j
#> 
```
