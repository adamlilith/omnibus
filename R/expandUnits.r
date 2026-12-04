#' Convert unit abbreviations to proper unit names
#'
#' @description This function converts abbreviations of length and area units (e.g., "m", "km", and "ha") to their proper names (e.g., "meters", "kilometers", "hectares"). Square areal units are specified using an appended "2", where appropriate (e.g., "m2" means "meters-squared" and will be converted to "meters2").
#'
#' @param x Character: Abbreviations to convert. Case is ignored.
#'
#' * `'m'` will be converted to `'meters'`
#' * `'m2'` will be converted to `'meters2'`
#' * `'km'` will be converted to `'kilometers'`
#' * `'km2'` will be converted to `'kilometers2'`
#' * `'mi'` will be converted to `'miles'`
#' * `'mi2'` will be converted to `'miles2'`
#' * `'ft'` will be converted to `'feet'`
#' * `'ft2'` will be converted to `'feet2'`
#' * `'yd'` will be converted to `'yards'`
#' * `'yd2'` will be converted to `'yards2'`
#' * `'ac'` will be converted to `'acres'`
#' * `'ha'` will be converted to `'hectares'`
#' * `'nmi'` will be converted to `'nautical miles'`
#' * `'nmi2'` will be converted to `'nautical miles2'`
#'
#' @seealso [convertUnits()], [conversionFactors]
#'
#' @examples
#'
#' expandUnits(c('m', 'm2', 'ac', 'nm2'))
#'
#' @export
expandUnits <- function(x) {

	x <- tolower(x)

	x[x == 'm'] <- 'meters'
	x[x == 'm2'] <- 'meters2'
	x[x == 'km'] <- 'kilometers'
	x[x == 'km2'] <- 'kilometers2'
	x[x == 'mi'] <- 'miles'
	x[x == 'mi2'] <- 'miles2'
	x[x == 'ft'] <- 'feet'
	x[x == 'ft2'] <- 'feet2'
	x[x == 'yd'] <- 'yards'
	x[x == 'yd2'] <- 'yards2'
	x[x == 'ac'] <- 'acres'
	x[x == 'ha'] <- 'hectares'
	x[x == 'nmi'] <- 'nautical miles'
	x[x == 'nmi2'] <- 'nautical miles2'
	x

}
