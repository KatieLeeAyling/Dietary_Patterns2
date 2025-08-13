#' Takes the first observation per id in a data frame  
#' 
#' @param data a data.frame with one column (mandatory) called "id" with
#'             one or more observations per id
#'
#' @return a dataframe with the first observation per id
#' 
#' @examples 
#' data <- data.frame(
#' id  = c(1, 1, 2, 2, 2, 3, 6, 6, 5, 5, 5), 
#'	x   = 1:11,
#'	sex = c(0,0,1,1,1,1,0,0,0,0,0))
#' print(data)
#'    id  x sex
#' 1   1  1   0
#' 2   1  2   0
#' 3   2  3   1
#' 4   2  4   1
#' 5   2  5   1
#' 6   3  6   1
#' 7   6  7   0
#' 8   6  8   0
#' 9   5  9   0
#' 10  5 10   0
#' 11  5 11   0
#' 
#' f.data.one.obs.pp(data)
#'   id x sex
#' 1  1 1   0
#' 2  2 3   1
#' 3  3 6   1
#' 5  5 9   0
#' 6  6 7   0 
#' 
#' @export
f.data.one.obs.pp <- function(data){
	
	### Definition internal function f.irst.obs (for lapply))
	f.first.obs <- function(data.frame) return( as.data.frame((data.frame[1,])) )
	##########################   END Definition f.first.obs  ##################
	
	data.split <- with(data, split(x = data, f = id))
	
	return( do.call(what = rbind, args = lapply(data.split, FUN = f.first.obs)))
}
