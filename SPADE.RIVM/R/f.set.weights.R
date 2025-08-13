#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' weights.name.original <- weights.name
#' weights.name <- f.set.weights(weights.name, data)
#' data <- get("spade__data__with__weights", pos = 1)
#' 
#' @export
f.set.weights <- function(weights.name, data){
	data.name <- as.character(substitute(eval(data)))[2]
	if (is.null(weights.name)) {
		if (sum(names(data)=="spade.weights") == 0) {
			data[, "spade.weights"] <- rep(1, nrow(data))
			weights.name <- "spade.weights"
		} else {
			stop("f.spade: do not use name \"spade.weights\" as weights.name")
		}
	} else {
		if (is.na(match(weights.name, names(data), nomatch = NA)))
			stop("Please, correct your call, since variable \"", weights.name, 
				"\" is not in your data")
		data$spade.weights <- data[,weights.name]
		weights.name <- "spade.weights"
	}
	data[, weights.name] <- data[, weights.name] / mean(data[, weights.name])
	assign("spade__data__with__weights", data, pos = 1)
	return(weights.name)
}


