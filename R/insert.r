#' Insert values into a vector
#'
#' This function inserts values into a vector, lengthening the overall vector. It is different from, say, `x[1:3] <- c('a', 'b', 'c')` which simply replaces the values at indices 1 through 3.
#'
#' @param x	Vector of numeric, integer, character, or other values of the class of `x` to be inserted.
#' @param into Vector of values into which to insert `x`.
#' @param at Vector of positions (indices) where `x` should be inserted. If the length of `x` is shorter than the length of `at`, then values in `x` will be recycled and a warning produced.
#' @param warn If `TRUE`, provide warnings.
#'
#' @return Vector.
#'
#' @seealso [insertCol()], [insertRow()]
#'
#' @examples
#'
#' x <- -1:-3
#' into <- 10:20
#' at <- c(1, 3, 14)
#' insert(x, into, at)
#'
#' insert(-1, into, at)
#'
#' @export
insert <- function(x, into, at, warn = TRUE) {

	if (length(x) > length(at)) stop('Length of x is longer than the number of indices.')
	if (any(at > length(at) + length(into))) stop(paste('At least one index is too high. The new vector will be', length(x) + length(into), 'elements long.'))

	out <- rep(NA, length(into) + length(at))
	if (length(x) < length(at)) {
	
		if (warn) warning('Length of x is shorter than the length of at. Recycling x.')
		x <- rep(x, length.out = length(at))
	
	}
	
	out[at] <- x
	out[is.na(out)] <- into
	
	out

}
