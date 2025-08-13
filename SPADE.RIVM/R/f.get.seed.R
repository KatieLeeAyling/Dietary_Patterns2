#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' f.get.seed()
#' 
#' @export
f.get.seed <- function(){
#Retrieve the current random number seed the RNGkind() for reproducibility. 
	if(!exists('.Random.seed', envir=globalenv(), mode='numeric', inherits=FALSE))
		runif(1L)
	
	seed <-
		get('.Random.seed', envir = globalenv(), mode = 'numeric', inherits=FALSE)
	attr(seed, 'RNGkind') = RNGkind()
	
	return(seed)
}