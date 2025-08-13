#' Save actual value of warn and set warn = -1
#' 
#'
#' @return warn = -1, which means no warnings are given
#' 
#' @examples 
#' warnoff()
#' 
#' @export

warn.off <- function(){
	warn.default <<- options()$warn
#	on.exit(options(warn = warn.default))
	options(warn = -1)
}


