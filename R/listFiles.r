#' Replacement for `list.files()`
#'
#' This function is a slightly friendlier version of [base::list.files()] in that it automatically includes the `full.names=TRUE` argument.
#' @param x Path name of folder containing files to list.
#' @param ... Arguments to pass to `list.files` (other than `full.names`).
#' @return Character.
#' @seealso [base::list.files()]
#' @examples
#' # list files in location where R is installed
#' listFiles(R.home())
#' listFiles(R.home(), pattern='README')
#' @export
listFiles <- function(x, ...) base::list.files(path=x, full.names=TRUE, ...)
