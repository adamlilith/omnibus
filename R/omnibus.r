#' omnibus: Fantabulous helper functions
#'
#' This package contains a set of helper functions.
#'
#' Create an issue on [GitHub](https://github.com/adamlilith/omnibus/issues).
#' @details
#'
#' @section Data manipulation and properties:
#' * [appendLists()]: Merge lists, appending elements with the same name.
#' * [assignList()]: Assign values in a named list.
#' * [balancedClusters()]: Cluster coordinates into equal-sized groups.
#' * [bracket()]: Find values that bracket a given number.
#' * [combineDf()]: Combine data frames with different schema.
#' * [compareFloat()]: Compare values to floating-point precision.
#' * [corner()]: Corner of a matrix or data frame.
#' * [convertUnits()]: Convert length or areal units.
#' * [conversionFactors]: Data frame of conversion factors for length or areal units.
#' * [cull()]: Force vectors or matrices/data frames to have the same length or number of rows.
#' * [expandUnits()]: Convert unit abbreviations to proper unit names.
#' * [insert()]: Insert values into a vector.
#' * [insertCol()] and [insertRow()]: Insert column(s)/row(s) in a matrix or data frame.
#' * [maxRuns()]: Maximum number of continuous "runs" of values meeting a particular condition.
#' * [mirror()]: Flip an object left-right (or up-down).
#' * [mmode()]: Modal value(s).
#' * [mergeLists()]: Merge lists, with precedence for elements of one list over another if they have the same names.
#' * [notIn()] and [omnibus::notIn()]: Opposite of `%in%`.
#' * [rebalanceClusters()]: Rebalance group assignments so clusters have equal size.
#' * [renameCol()]: Rename a column.
#' * [renumSeq()]: Renumber a sequence.
#' * [rotateMatrix()]: Rotate a matrix.
#' * [roundTo()]: Rounds a value to the nearest target value.
#' * [rowColIndexing()]: Convert between row and column indexing of a matrix.
#' * [runifMatrix()]: Create a matrix of random uniform values, possibly with standardization by row or column.
#' * [side()]: Left/right side of a data frame or matrix.
#' * [stretchMinMax()]: Rescale values to a given range.
#' * [unlistRecursive()]: For any object in a list that is also a list, unlist it.
#' * [unragMatrix()]: Turn a "ragged" matrix into a "ragged" vector.
#'
#' @section Dates:
#' * [domLeap]: Data frame of days of each month in a leap year.
#' * [domNonLeap]: Data frame of days of each month in a non-leap year.
#' * [doyLeap]: Data frame of days of year in a leap year.
#' * [doyNonLeap]: Data frame of days of year in a non-leap year.
#' * [isLeapYear()]: Is a year a leap year?
#' * [yearFromDate()]: Attempt to find the year across dates with non-standard formats.
#'
#' @section Geometry:
#' * [pairDist()]: Pairwise Euclidean distance between two sets of points.
#' * [quadArea()]: Area of a quadrilateral.
#'
#' @section Handling `NAs`:
#' * [naCompare()] and package-qualified variants: Comparative operations (`>`, `>=`, `==`, `!=`, `<`, `<=`) return `FALSE` for `NA` cases (versus `NA`).
#' * [isTRUENA()] and [isFALSENA()]: Logical operators robust to `NA`.
#' * [naOmitMulti()]: Remove elements of multiple vectors if at least one element is `NA` or rows of matrices/data frames if at least one row has an `NA`.
#' * [naRows()]: Indices of rows with at least one `NA`. Same as `which(!complete.cases(x))`.
#'
#' @section Data properties:
#' * [countDecDigits()]: Count number of digits after a decimal.
#' * [longRun()]: Longest run of a given sequence in a vector.
#' * [is.wholeNumber()]: Is a value a whole number to within floating-point precision?.
#' * [roundedSigDigits()]: Infers the number of significant digits represented by a decimal representation of a division operation or digits place to which an integer was rounded.
#' * [which.pmax()] and [which.pmin()]: Combine [which.max()] with [pmax()], and [which.min()] with [pmin()] (vectorized [which.max()] and [which.min()]).
#'
#' @section System:
#' * [dirCreate()]: Nicer version of [dir.create()].
#' * [eps()]: Smallest floating point value your computer can think of.
#' * [listFiles()]: Nicer version of [list.files()].
#' * [memUse()]: Display largest objects in memory.
#' * [screenRes()]: Screen resolution.
#'
#' @section Text:
#' * [capIt()]: Capitalize first letter of a string.
#' * [forwardSlash()]: Replace backslash with forward slash.
#' * [pmatchSafe()]: Partial matching of strings with error checking.
#' * [prefix()]: Add repeating character to a string to ensure it has a user-defined length (e.g., `7` --> `007`).
#' * [rstring()]: Make a nearly-guaranteed unique string.
#' * [say()]: Replacement for `print('abc'); flush.console`.
#'
#' @docType package
#' @author Adam B. Smith
#' @name omnibus
#' @keywords internal
"_PACKAGE"
NULL
