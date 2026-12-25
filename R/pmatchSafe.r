#' Partial matching of strings with error checking
#'
#' This function is the same as [pmatch()], but it can throw an error instead of `NA` if not match is found, and can be forced to throw the error if more than the desired number of matches is found. If a value matches some values in `table` partially and others exactly, then only the exact match is returned, unless `useFirst` is `TRUE` (e.g., `'cat'` matches `'cat'` and not `'caterpillar'`).
#'
#' @param x Character: String to match.
#' @param table Character vector: Values to which to match.
#' @param useFirst Logical: If `TRUE`, and there is more than one match for a given `x`, then the first value in `table` that matches `x` will be returned (without an error or warning). This applies even if a later value in `table` matches `x` exactly.
#' @param error Logical: If no match is found, return an error? If `FALSE`, then `NA` is returned for each value of `x` with no match. An `NA` in `x` never matches anything, so is treated the same way.
#' @param ignoreCase Logical: If `TRUE` (default), ignore the case of values in `x` and `table` when checking for matches. If `TRUE`, `useFirst` is `FALSE`, and more than one value in `table` matches exactly except for case, then the value with the same case as `x` is returned, if there is one.
#' @param nmax Positive numeric integer: Maximum allowable number of matches. If more than this number of matches is found, an error will be thrown (regardless of the value of `error`).
#' @param ... Arguments to pass to [pmatch()].
#'
#' @returns One or more of the values in `table`, in the same order as the values in `x` that they match. If a value in `x` partially matches more than one value in `table` (and matches none exactly), its matches are returned together, in the order in which they appear in `table`. If `error = FALSE`, values of `x` with no match are returned as `NA`.
#'
#' @examples
#'
#' pmatchSafe('ap', c('apples', 'oranges', 'bananas'))
#'
#' pmatchSafe('AP', c('apples', 'oranges', 'bananas'))
#'
#' pmatchSafe('AP', c('apples', 'oranges', 'bananas'),
#'     ignoreCase = FALSE, error = FALSE)
#'
#' # Output is in the same order as the input:
#' pmatchSafe(c('ba', 'ap'), c('apples', 'oranges', 'bananas'))
#' pmatchSafe(c('or', 'ba', 'ap'), c('apples', 'oranges', 'bananas'))
#'
#' # Exact matches are chosen over partial matches:
#' pmatchSafe('cat', c('caterpillar', 'cat', 'catfish'))
#'
#' # ...unless the first match is requested:
#' pmatchSafe('cat', c('caterpillar', 'cat', 'catfish'), useFirst = TRUE)
#'
#' # No match:
#' tryCatch(
#'     pmatchSafe('kumquats', c('apples', 'oranges', 'bananas')),
#' 	error = function(cond) FALSE
#' )
#'
#' pmatchSafe('kumquats', c('apples', 'oranges', 'bananas'), error = FALSE)
#'
#' pmatchSafe(c('ap', 'corn'), c('apples', 'oranges', 'bananas'), error = FALSE)
#'
#' # NAs in the input are treated as having no match:
#' pmatchSafe(c('ba', NA, 'ap'), c('apples', 'oranges', 'bananas'), error = FALSE)
#'
#' # Too many matches:
#' tryCatch(
#'     pmatchSafe(c('ap', 'ba'), c('apples', 'oranges', 'bananas'), nmax = 1),
#' 	error=function(cond) FALSE
#' )
#'
#' @export
pmatchSafe <- function(x, table, useFirst = FALSE, error = TRUE, ignoreCase = TRUE, nmax = length(x), ...) {

	if (ignoreCase) {
		
		matches <- .pmatchSafe(tolower(x), table = tolower(table), useFirst = useFirst, error = error, xOrig = x, tableOrig = table)
	
	} else {
		matches <- .pmatchSafe(x, table = table, useFirst = useFirst, error = error, xOrig = x, tableOrig = table)
	}
	
	# do not count non-matches (NAs) toward the maximum
	if (sum(!is.na(matches)) > nmax) stop('Only ', nmax, ' match(es) can be returned.')

	table[matches]

}

#' @noRd
.pmatchSafe <- function(x, table, useFirst, error, xOrig, tableOrig) {

	nc <- nchar(x)

	matches <- integer()
	for (i in seq_along(x)) {
	
		theseMatches <- which(x[i] == substr(table, 1L, nc[i]))

		if (length(theseMatches) == 0L) {
			if (error) stop('Cannot find a match. Valid options include: ', paste(tableOrig, collapse = ', '))
			theseMatches <- NA_integer_ # hold the place of this value of `x`
		}

		if (useFirst) {
			theseMatches <- theseMatches[1L]
		} else if (length(theseMatches) > 1L) {

			# prefer exact matches over partial matches, then matches that also have the same case
			exact <- theseMatches[table[theseMatches] == x[i]]
			if (length(exact) > 0L) theseMatches <- exact

			sameCase <- exact[tableOrig[exact] == xOrig[i]]
			if (length(sameCase) > 0L) theseMatches <- sameCase

		}

		matches <- c(matches, theseMatches)
	
	}

	matches

}
