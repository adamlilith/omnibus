#' Size of objects taking most memory use
#'
#' Displays the largest objects in memory
#'.
#' @param n Positive integer: Maximum number of objects to display.
#' @param orderBy Either `'size'` (default) or `'name'`.
#' @param decreasing Logical, if `TRUE` (default), objects are displayed from largest to smallest.
#' @param pos Environment from which to obtain size of objects. Default is 1. See [ls()].
#' @param ... Other arguments to pass to [ls()].
#'
#' @returns Data frame.
#' @examples
#' memUse()
#' memUse(3)
#' @export

memUse <- function(n=10, orderBy='size', decreasing=TRUE, pos=1, ...) {

	out <- sapply(ls(pos=pos, ...), function(x){ utils::object.size(get(x)) })
	if (length(out) == 0) {
		out <- NA
	} else {
		if (orderBy == 'size') {
			out <- sort(out, decreasing=decreasing)
		} else if (orderBy == 'name') {
			out <- out[order(names(out), decreasing=!decreasing)]
		}
	
		out <- out[1:min(length(out), n)]
		out <- as.data.frame(out)
		colnames(out) <- 'size'
	}
	out

}
