omnibus 1.2.17 (2026-12-25)
===========
o `pmatchSafe()` now returns matches in the same order as the input when given more than one value.  
o `pmatchSafe()` chooses exact matches over partial matches (e.g., `'cat'` matches `'cat'` and not `'caterpillar'`), unless `useFirst = TRUE`.  
o `pmatchSafe()` treats `NA`s in the input as having no match: they cause an error if `error = TRUE` (default) and are returned as `NA` if `error = FALSE`.  
o Removed argument `...` from `pmatchSafe()`, which was documented but never used.  

omnibus 1.2.16 (2026-12-03)
===========
o New function: `assignList()` creates objects in the calling environment with the same name as the list elements.  
o New function: `balancedClusters()` creates equal-sized clusters from sets of coordinates.  
o New function: `rebalancedClusters()` rebalances clusters so they have equal size but are as compact as possible.  

omnibus 1.2.15 (2025-04-02)
===========
o Added function `runifMatrix()` that creates a random matrix with values standardized by row or column or all values.  
o Added function `screenRes()` which returns the screen resolution in pixels.  

omnibus 1.2.12 (2024-05-16)
===========
o Changed arguments of `mergeLists()` to `...` so it can handle >2 lists at a time.  
o Added `appendLists()` for combining lists with elements that may have the same names.  
o `roundedSigDigits()` works for numbers expressed in scientific notation.  

omnibus 1.2.11 (2024-04-03)
===========
o Added functions `compareFloat()` and aliases for floating-point logical comparisons.  
o Added function `is.wholeNumber()` which tests if a value is a whole number.  
o Added function `forwardSlash()` which converts backslashes to forward slashes.  
o Fixed bug in `convertUnits()` for converting between meters and kilometers.  

omnibus 1.2.10 (2024-03-10)
===========
o Internal fix to `pmatchSafe()` to avoid conflicts with other packages.

omnibus 1.2.9 (2024-01-08)
===========
o Made `renumSeq()` faster.

omnibus 1.2.8 (2023-11-16)
===========
o Added `convertUnits()` which converts values between common units.  
o Added `conversionFactors` data frame object.  
o Added `pmatchSafe()` which is a supped-up version of `pmatch()`.  
o Added `unlistRecursive()` which unlists lists of lists.  

omnibus 1.2.7 (2023-08-21)
===========
o Updated `omnibus.r` file for compliance with CRAN.

omnibus 1.2.6
===========
o Updated help for several functions.

omnibus 1.2.5
===========
o Updated `combineDf()` for sophisticated combination of data frames.  
o `combineDf()` no longer compatible with prior versions of omnibus!  
o Added `notIn()` and `%notin%` (complements to `%in%`).

omnibus 1.1.3
===========
o Added `insert()` which inserts values into a vector.  
o Added `renumSeq()` which renumbers a sequence with skipped intervals.  
o Fixed bug in `insertCol()`.  

omnibus 1.1.2
===========
o Removed `clear()`.

omnibus 1.1.1
===========
o Removed `same()`.  
o Cleaned up help  
o First submission to CRAN  
