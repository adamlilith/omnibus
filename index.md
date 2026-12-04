# omnibus

R Utility Functions for the 99%

[![](reference/figures/logo.png)](https://adamlilith.github.io/omnibus/index.html)

An assortment of helper functions for managing data (e.g., rotating
values in matrices by a user-defined angle, switching from row- to
column-indexing), dates (e.g., intuiting year from messy date strings),
handling missing values (e.g., removing elements/rows across multiple
vectors or matrices if any have an NA), text (e.g., flushing reports to
the console in real-time); and combining data frames with different
schema (copying, filling, or concatenating columns or applying functions
before combining).

## Installation

As of version 1.1.2, `omnibus` is on CRAN! You can install the latest
version on CRAN using:

`install.packages('omnibus')`

… or the development version with:

`remotes::install_github('adamlilith/omnibus', dependencies = TRUE)`

You may need to install the `remotes` package first.

## Data manipulation

- [`appendLists()`](https://adamlilith.github.io/omnibus/reference/appendLists.md):
  Merge lists, appending elements with the same name.
- [`assignList()`](https://adamlilith.github.io/omnibus/reference/assignList.md):
  Assign values in a named list.
- [`balancedClusters()`](https://adamlilith.github.io/omnibus/reference/balancedClusters.md):
  Cluster coordinates into equal-sized groups.
- [`bracket()`](https://adamlilith.github.io/omnibus/reference/bracket.md):
  Find values that bracket a given number.
- [`combineDf()`](https://adamlilith.github.io/omnibus/reference/combineDf.md):
  Combine data frames with different schema.
- [`compareFloat()`](https://adamlilith.github.io/omnibus/reference/compareFloat.md):
  Compare two values to within floating-point precision.
- [`convertUnits()`](https://adamlilith.github.io/omnibus/reference/convertUnits.md):
  Convert length or areal units.
- [`conversionFactors()`](https://adamlilith.github.io/omnibus/reference/conversionFactors.md):
  Data frame of conversion factors for length or areal units.
- [`corner()`](https://adamlilith.github.io/omnibus/reference/corner.md):
  Corner of a matrix or data frame.
- [`cull()`](https://adamlilith.github.io/omnibus/reference/cull.md):
  Force vectors or matrices/data frames to have the same length or
  number of rows.
- [`expandUnits()`](https://adamlilith.github.io/omnibus/reference/expandUnits.md):
  Convert unit abbreviations to proper unit names.
- [`insert()`](https://adamlilith.github.io/omnibus/reference/insert.md):
  Insert values into a vector.
- `insertCol` and
  [`insertRow()`](https://adamlilith.github.io/omnibus/reference/insertCol.md):
  Insert column(s)/row(s) in a matrix or data frame.
- [`maxRuns()`](https://adamlilith.github.io/omnibus/reference/maxRuns.md):
  Maximum number of continuous “runs” of values meeting a particular
  condition.
- [`mergeLists()`](https://adamlilith.github.io/omnibus/reference/mergeLists.md):
  Merge lists, with precedence for elements of one list over another if
  they have the same names.
- [`mirror()`](https://adamlilith.github.io/omnibus/reference/mirror.md):
  Flip an object left-right (or up-down).
- [`mmode()`](https://adamlilith.github.io/omnibus/reference/mmode.md):
  Modal value(s).
- [`notIn()`](https://adamlilith.github.io/omnibus/reference/notIn.md)
  and `%notin%`: Opposite of `%in%`.
- [`rebalanceClusters()`](https://adamlilith.github.io/omnibus/reference/balancedClusters.md):
  Rebalance group assignments so clusters have equal size.
- [`renameCol()`](https://adamlilith.github.io/omnibus/reference/renameCol.md):
  Rename a column.
- [`renumSeq()`](https://adamlilith.github.io/omnibus/reference/renumSeq.md):
  Renumber a sequence.
- [`rotateMatrix()`](https://adamlilith.github.io/omnibus/reference/rotateMatrix.md):
  Rotate a matrix.
- [`roundTo()`](https://adamlilith.github.io/omnibus/reference/roundTo.md):
  Rounds a value to the nearest target value.
- [`rowColIndexing()`](https://adamlilith.github.io/omnibus/reference/rowColIndexing.md):
  Convert between row and column indexing of a matrix.
- [`side()`](https://adamlilith.github.io/omnibus/reference/side.md):
  Left/right side of a data frame or matrix.
- [`stretchMinMax()`](https://adamlilith.github.io/omnibus/reference/stretchMinMax.md):
  Rescale values to a given range.
- [`runifMatrix()`](https://adamlilith.github.io/omnibus/reference/runifMatrix.md):
  Create a matrix of random uniform values, possibly with
  standardization by row or column.
- [`unlistRecursive()`](https://adamlilith.github.io/omnibus/reference/unlistRecursive.md):
  For any object in a list that is also a list, unlist it.
- [`unragMatrix()`](https://adamlilith.github.io/omnibus/reference/unragMatrix.md):
  Turn a “ragged” matrix into a “ragged” vector.

## Dates

- [`domLeap()`](https://adamlilith.github.io/omnibus/reference/domLeap.md):
  Data frame of days of each month in a leap year.
- [`domNonLeap()`](https://adamlilith.github.io/omnibus/reference/domNonLeap.md):
  Data frame of days of each month in a non-leap year.
- [`doyLeap()`](https://adamlilith.github.io/omnibus/reference/doyLeap.md):
  Data frame of days of year in a leap year.
- [`doyNonLeap()`](https://adamlilith.github.io/omnibus/reference/doyNonLeap.md):
  Data frame of days of year in a non-leap year.
- [`isLeapYear()`](https://adamlilith.github.io/omnibus/reference/isLeapYear.md):
  Is a year a leap year?
- [`yearFromDate()`](https://adamlilith.github.io/omnibus/reference/yearFromDate.md):
  Attempt to find the year across dates with non-standard formats.

## Geometry

- [`pairDist()`](https://adamlilith.github.io/omnibus/reference/pairDist.md):
  Pairwise Euclidean distance between two sets of points.
- [`quadArea()`](https://adamlilith.github.io/omnibus/reference/quadArea.md):
  Area of a quadrilateral.

## Handling `NA`s

- `%<na%`, `%<=na%`, `%==na%`, `%!=na%`, `%>na%`, and `%>=na%`:
  Comparative operations (\>, \>=, ==, !=, \<, \<=) but returns `FALSE`
  for `NA` cases (versus `NA`).
- `isTRUENA` and
  [`isFALSENA()`](https://adamlilith.github.io/omnibus/reference/isTRUENA.md):
  Logical operators robust to `NA`.
- [`naCompare()`](https://adamlilith.github.io/omnibus/reference/naCompare.md):
  Comparative operations (\>, \>=, ==, !=, \<, \<=) but returns `FALSE`
  for `NA` cases (versus `NA`).
- [`naOmitMulti()`](https://adamlilith.github.io/omnibus/reference/naOmitMulti.md):
  Remove elements of multiple vectors if at least one element is `NA` or
  rows of matrices/data frames if at least one row has an `NA`.
- [`naRows()`](https://adamlilith.github.io/omnibus/reference/naRows.md):
  Indices of rows with at least one `NA`.

## Data properties

- [`countDecDigits()`](https://adamlilith.github.io/omnibus/reference/countDecDigits.md):
  Count number of digits after a decimal.
- [`is.wholeNumber()`](https://adamlilith.github.io/omnibus/reference/is.wholeNumber.md):
  Is a numeric value a whole number, to within floating-point precision?
- [`longRun()`](https://adamlilith.github.io/omnibus/reference/longRun.md):
  Longest run of a given sequence in a vector.
- [`roundedSigDigits()`](https://adamlilith.github.io/omnibus/reference/roundedSigDigits.md):
  Infers the number of significant digits represented by a decimal
  representation of a division operation or digits place to which an
  integer was rounded.
- `which.pmax` and
  [`which.pmin()`](https://adamlilith.github.io/omnibus/reference/which.pmax.md):
  Combine `which.max` with `pmax` and `which.min` with `pmin`
  (vectorized `which.max` and `which.min`).

## System

- [`dirCreate()`](https://adamlilith.github.io/omnibus/reference/dirCreate.md):
  Nicer version of [`dir.create()`](https://rdrr.io/r/base/files2.html).
- [`eps()`](https://adamlilith.github.io/omnibus/reference/eps.md):
  Smallest floating point value your computer can think of.
- [`listFiles()`](https://adamlilith.github.io/omnibus/reference/listFiles.md):
  Nicer version of
  [`list.files()`](https://rdrr.io/r/base/list.files.html).
- [`memUse()`](https://adamlilith.github.io/omnibus/reference/memUse.md):
  Display largest objects in memory.
- [`screenRes()`](https://adamlilith.github.io/omnibus/reference/screenRes.md):
  Get screen resolution in pixels.

## Text

- [`capIt()`](https://adamlilith.github.io/omnibus/reference/capIt.md):
  Capitalize first letter of a string.
- [`forwardSlash()`](https://adamlilith.github.io/omnibus/reference/forwardSlash.md):
  Convert backslashes to forward slashes.
- [`pmatchSafe()`](https://adamlilith.github.io/omnibus/reference/pmatchSafe.md):
  Partial matching of strings with error checking.
- [`prefix()`](https://adamlilith.github.io/omnibus/reference/prefix.md):
  Add repeating character to a string to ensure it has a user-defined
  length (e.g., `7` –\> `007`).
- [`rstring()`](https://adamlilith.github.io/omnibus/reference/rstring.md):
  Make a nearly-guaranteed unique string.
- [`say()`](https://adamlilith.github.io/omnibus/reference/say.md):
  Replacement for `print('abc'); flush.console()`.

Adam
