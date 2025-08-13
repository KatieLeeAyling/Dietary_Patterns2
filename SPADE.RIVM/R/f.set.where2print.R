#' Sets list of two variables: wh2pr and wh4compar (indicating printing devices)
#' 
#' @param verbose,      logic, 
#'                      FALSE = print only to details txt-file, 
#'                      TRUE  = print to Console logbook.txt and details.txt
#' @param subgroups.ok, logic, 
#'                      FALSE print xomparison only to details.txt
#'                      TRUE  print comparison to all three print devices
#' @param bootstrap.ok, logic, indicating if the function is called in the 
#'                      bootstrap part, where no printing is done NULL
#'
#' @return two variabels wh2pr (always) and wh4compar (only in.f.spade.subbroups
#' 
#' @export
f.set.where2print <- function(verbose, subgroups.ok, bootstrap.ok){
	
	wh4compar <- NULL
	
	if (!bootstrap.ok){
		if (verbose){
			wh2pr <- 1:3 # Print to Console and _details.txt
			wh4compar <- 1:3 #wh4compar is used in f.comparison.means
		} else {
			wh2pr <- 3      # Print only to _details.txt
			if (subgroups.ok)
				wh4compar <- 1:3
			else 
				wh4compar <- 3   # Print result f.comparison.means only to _details.txt
		}
	} else if (verbose){ 
		## During bootstrap, first round e.g.
		wh2pr <- 1:3 # Print to Console, _logbook.txt and _details.txt
		wh4compar <- 3
	} else
		wh4compar <- wh2pr <- NULL      # Print NOTHING during bootstrap samples
	return(list (wh2pr = wh2pr, wh4compar = wh4compar))
	
}


