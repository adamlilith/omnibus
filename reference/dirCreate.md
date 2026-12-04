# Replacement for dir.create()

This function is a somewhat friendlier version of
[`dir.create()`](https://rdrr.io/r/base/files2.html) in that it
automatically sets `recursive=TRUE` and `showWarnings=FALSE` arguments.

## Usage

``` r
dirCreate(...)
```

## Arguments

- ...:

  Character string(s). The path and name of the directory to create.
  Multiple strings will be pasted together into one path, although
  slashes will not be pasted between them.

## Value

Nothing (creates a directory on the storage system).

## See also

[`dir.create()`](https://rdrr.io/r/base/files2.html)
