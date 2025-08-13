#' Removes R-objects, if they exists
#' 
#' @param x vector with the names of R-objects to be removed
#' @param vector of positions in search
#'
#' @details
#' This function checks for each object if it exists. If it exists, it will
#' be removed, otherwise nothing has to be done.
#' 
#' @return Nothing, the existing objects are removed
#' 
#' @examples 
#' rm.exists("DNFCSmanual")
#' 
#' @export
rm.exist <- function(x, exclude = NULL, pos = 1){
	if (!is.character(x))
		stop("rm.exist: x should be a vector of strings")
	x <- setdiff(x, exclude)
	n.x <- length(x)
	if (length(pos) == 1)
		pos <- rep(pos, n.x)
	if (length(pos) != n.x)
		stop("rm.exist : length of pos should be one or equal to length x")
	if (n.x > 0)
		for (ii in 1:n.x)
			if (exists(x[ii], where = pos[ii], inher = FALSE))
				rm(list = x[ii], pos = pos[ii])
	return(invisible())
}