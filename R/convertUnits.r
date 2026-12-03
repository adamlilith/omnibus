#' Convert length or areal units
#'
#' @description This function converts length and area values from one unit to another (e.g., meters to miles, or square yards to acres). Alternatively, it provides the conversion factor for changing one unit to another.
#'
#' @param from,to Character: Names of the units to convert from/to. Partial matching is used, and case is ignored. Valid values are listed below. The `'*2'` values represent areas (e.g., `'m2'` is "meters-squared").
#'
#' * `'m'` or `'meters'`
#' * `'m2'` or `'meters2'`
#' * `'km'` or `'kilometers'`
#' * `'km2'` or `'kilometers2'`
#' * `'mi'` or `'miles'`
#' * `'mi2'` or `'miles2'`
#' * `'ft'` or `'feet'`
#' * `'ft2'` or `'feet2'`
#' * `'yd'` or `'yards'`
#' * `'yd2'` or `'yards2'`
#' * `'ac'` or `'acres'`
#' * `'ha'` or `'hectares'`
#' * `'nmi'` or `'nautical miles'`
#' * `'nmi2'` or `'nautical miles2'`
#'
#' @param x Numeric or `NULL` (default). The value(s) to convert in the unit specified by `from`. If left as `NULL`, the conversion factor is reported instead.
#'
#' @seealso [expandUnits()], [conversionFactors]
#'
#' @examples
#'
#' # conversion
#' convertUnits(from = 'm', to = 'km', 250)
#' convertUnits(from = 'm', to = 'mi', 250)
#' convertUnits(from = 'm2', to = 'km2', 250)
#'
#' # conversion factors
#' convertUnits(from = 'm', to = 'km')
#' convertUnits(from = 'm')
#' convertUnits(to = 'm')
#'
#' @export
convertUnits <- function(from = NULL, to = NULL, x = NULL) {

	conversionFactors <- NULL
	utils::data('conversionFactors', envir = environment(), package = 'omnibus')

	units <- sort(unique(conversionFactors$from))

	if (!is.null(from)) {

		from <- expandUnits(from)
		from <- pmatchSafe(from, units, useFirst = TRUE, nmax = 1)

	}

	if (!is.null(to)) {
	
		to <- expandUnits(to)
		to <- pmatchSafe(to, units, useFirst = TRUE, nmax = 1)

	}
	
	if (is.null(x)) {
		
		if (!is.null(from) & !is.null(to)) {
			out <- conversionFactors$factor[conversionFactors$from == from & conversionFactors$to == to]
		} else if (!is.null(from) & is.null(to)) {
			out <- conversionFactors[conversionFactors$from == from, ]
		} else if (is.null(from) & !is.null(to)) {
			out <- conversionFactors[conversionFactors$to == to, ]
		}
			
	} else {
		f <- conversionFactors$factor[conversionFactors$from == from & conversionFactors$to == to]
		out <- f * x
	}
	out

}
