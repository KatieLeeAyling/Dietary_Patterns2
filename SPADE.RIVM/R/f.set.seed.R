#' Set the random number generator with seed (a numeric)
#' 
#' @param seed a numeric value
#' @param verbose boolean, F = print nothing (default) TRUE = print feedback
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' f.set.seed(seed = seed, verbose = FALSE)
#' @export
f.set.seed <- function(seed = NULL, verbose = FALSE){
	#
	# seed should be set in such a way that the outcomes of e.g.
	# f.spade4 and f.spade.subgroups(FUN = f.psade4. ...) are identical
	#
	if (is.null(seed))
			stop("Please, give an integer (round number) for seed in the function call")
		else {
			if (is.character(seed))
				seed <- as.numeric(seed)
			if (is.numeric(seed))
					set.seed(seed)
			else
				 stop("argument seed in your function call is not a number")
		}
		
		if (verbose)
			f.catSink(paste("\nSeed is set with seed =", seed, "\n"), where2print = 1,
		digits = dgts)
		
		return(invisible())
}
