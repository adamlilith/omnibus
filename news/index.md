# Changelog

## omnibus 1.2.17 (2026-12-25)

o
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md)
now returns matches in the same order as the input when given more than
one value.  
o
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md)
chooses exact matches over partial matches (e.g., `'cat'` matches
`'cat'` and not `'caterpillar'`), unless `useFirst = TRUE`.  
o
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md)
treats `NA`s in the input as having no match: they cause an error if
`error = TRUE` (default) and are returned as `NA` if `error = FALSE`.  
o Removed argument `...` from
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md),
which was documented but never used.

## omnibus 1.2.16 (2026-12-03)

CRAN release: 2026-12-04

o New function:
[`assignList()`](https://adamlilith.github.io/omnibus/reference/assignList.md)
creates objects in the calling environment with the same name as the
list elements.  
o New function:
[`balancedClusters()`](https://adamlilith.github.io/omnibus/reference/balancedClusters.md)
creates equal-sized clusters from sets of coordinates.  
o New function:
[`rebalanceClusters()`](https://adamlilith.github.io/omnibus/reference/balancedClusters.md)
rebalances clusters so they have equal size but are as compact as
possible.

## omnibus 1.2.15 (2025-04-02)

CRAN release: 2025-04-03

o Added function
[`runifMatrix()`](https://adamlilith.github.io/omnibus/reference/runifMatrix.md)
that creates a random matrix with values standardized by row or column
or all values.  
o Added function
[`screenRes()`](https://adamlilith.github.io/omnibus/reference/screenRes.md)
which returns the screen resolution in pixels.

## omnibus 1.2.12 (2024-05-16)

CRAN release: 2024-04-07

o Changed arguments of
[`mergeLists()`](https://adamlilith.github.io/omnibus/reference/mergeLists.md)
to `...` so it can handle \>2 lists at a time.  
o Added
[`appendLists()`](https://adamlilith.github.io/omnibus/reference/appendLists.md)
for combining lists with elements that may have the same names.  
o
[`roundedSigDigits()`](https://adamlilith.github.io/omnibus/reference/roundedSigDigits.md)
works for numbers expressed in scientific notation.

## omnibus 1.2.11 (2024-04-03)

o Added functions
[`compareFloat()`](https://adamlilith.github.io/omnibus/reference/compareFloat.md)
and aliases for floating-point logical comparisons.  
o Added function
[`is.wholeNumber()`](https://adamlilith.github.io/omnibus/reference/is.wholeNumber.md)
which tests if a value is a whole number.  
o Added function
[`forwardSlash()`](https://adamlilith.github.io/omnibus/reference/forwardSlash.md)
which converts backslashes to forward slashes.  
o Fixed bug in
[`convertUnits()`](https://adamlilith.github.io/omnibus/reference/convertUnits.md)
for converting between meters and kilometers.

## omnibus 1.2.10 (2024-03-10)

o Internal fix to
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md)
to avoid conflicts with other packages.

## omnibus 1.2.9 (2024-01-08)

CRAN release: 2024-01-09

o Made
[`renumSeq()`](https://adamlilith.github.io/omnibus/reference/renumSeq.md)
faster.

## omnibus 1.2.8 (2023-11-16)

CRAN release: 2023-12-08

o Added
[`convertUnits()`](https://adamlilith.github.io/omnibus/reference/convertUnits.md)
which converts values between common units.  
o Added `conversionFactors` data frame object.  
o Added
[`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md)
which is a supped-up version of
[`pmatch()`](https://rdrr.io/r/base/pmatch.html).  
o Added
[`unlistRecursive()`](https://adamlilith.github.io/omnibus/reference/unlistRecursive.md)
which unlists lists of lists.

## omnibus 1.2.7 (2023-08-21)

CRAN release: 2023-08-21

o Updated `omnibus.r` file for compliance with CRAN.

## omnibus 1.2.6

o Updated help for several functions.

## omnibus 1.2.5

o Updated
[`combineDf()`](https://adamlilith.github.io/omnibus/reference/combineDf.md)
for sophisticated combination of data frames.  
o
[`combineDf()`](https://adamlilith.github.io/omnibus/reference/combineDf.md)
no longer compatible with prior versions of omnibus!  
o Added
[`notIn()`](https://adamlilith.github.io/omnibus/reference/notIn.md) and
`%notin%` (complements to `%in%`).

## omnibus 1.1.3

CRAN release: 2023-01-26

o Added
[`insert()`](https://adamlilith.github.io/omnibus/reference/insert.md)
which inserts values into a vector.  
o Added
[`renumSeq()`](https://adamlilith.github.io/omnibus/reference/renumSeq.md)
which renumbers a sequence with skipped intervals.  
o Fixed bug in
[`insertCol()`](https://adamlilith.github.io/omnibus/reference/insertCol.md).

## omnibus 1.1.2

CRAN release: 2022-02-15

o Removed `clear()`.

## omnibus 1.1.1

o Removed `same()`.  
o Cleaned up help  
o First submission to CRAN
