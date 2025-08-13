#' Rounds the output of SPADE (a data.frame and also a list)
#' 
#' @param output a data.frame or a list of data.frames
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' see SPADE function f.spade3:
#' 		qqq.1 <- f.round.table(output.tables[["HIfdNonU"]], n.pred, 
#' 			dgts.distr, dgts.dri)
#' 	qqq.23 <- f.round.table(output.tables[["HItotUser"]], n.pred, 
#'		dgts.distr, dgts.dri)
#'	qqq.total <- f.round.table(output.tables[["HItotALL"]], n.pred, 
#'		dgts.distr, dgts.dri)
#' @export
f.round.table <- function(output, n.pred = 0, dgts.distr = 0, dgts.dri = 2,
	print.ok = FALSE){
	### Start definition internal function ***f.rounding***
	f.rounding <- function(out, n.pred, dgts.distr = NULL, dgts.dri = NULL){
	out[, 1 : n.pred] <- 
		round(as.matrix(out[, 1 : n.pred], nrow = nrow(out)), digits  = dgts.distr)
	
	if (ncol(out) > n.pred)
	out[, -(1 : n.pred)] <- 
		round(as.matrix(out[, -(1 : n.pred)],	nrow = nrow(out)), digits  = dgts.dri)

	return(out)
}
	### END definition internal function ***f.rounding***
	if (is.matrix(output) || is.data.frame(output))
		output <- f.rounding(out = output, n.pred = n.pred, dgts.distr =  dgts.distr, 
			dgts.dri = dgts.dri)
	else if (is.list(output)){
		for (ii in 1:length(output))
			output[[ii]] <- f.rounding(out = output[[ii]], n.pred = n.pred, 
				dgts.distr =  dgts.distr, dgts.dri = dgts.dri)
	} 
	
	if (print.ok)
	 print(output, width = 150)
	else 
		return(output)
}


