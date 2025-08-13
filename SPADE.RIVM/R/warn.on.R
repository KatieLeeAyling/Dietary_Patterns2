#' Sets the general option warn to the default value
#' 
#' @param warn.default default value for the warnings, 
#'                     taken from working directory
#'
#' @return set options(warn = default_value) and removes warn.default
#' 
#' @examples 
#' warn.on()
#' @export
warn.on <- function(){
	if (exists("warn.default", where = 1)){
		options(warn = get("warn.default", pos = 1))
		remove("warn.default", pos = 1)
	}
}


