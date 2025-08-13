#' Generates from spade.data new bootstrap samples and strata are allowed 
#' 
#' f.spade.sampling generates a bootstrap file from a SPADE data file, where
#' a SPADE data file has at least columns 'id', 'sex' and 'age', and further 
#' some variables like a nutrient or food column, a column with weights
#' and a factor column, with various strata. These strata ensures that the
#' bootstrap sample reflects well the original sample.
#' Usually f.spade.sample uses age as a stratum, but if use also sex is used
#' in the model a new factor should be provided with the interaction strata 
#' for age and sex, to get right bootstrap results. 
#' 
#' During the sample some id's will be selected various times and others are
#' not selected. To maintain the right ratio of within- and between person
#' variances, the ids have to be labelled again in such a way that an id which
#' is selected n-times should represent n different individuals.
#' 
#' @param data a spade data.frame from which a new bootstrap sample should be 
#' generated
#' @param stratum.name name of the stratum column in data to use
#' @param data.ordered boolean, indicating if data is ordered w.r.t. 
#' stratum.name
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export#

f.spade.sampling <- function(data, stratum.name = NULL, data.ordered = TRUE)
{
#----------------------------------------------------------------------------
# internal function .f.strat.sam 
#--------------------------------
	.f.strat.sam <- function (dataONEstratum){
#
# internal function .f.strat.sam for use in lapply
#
# dataONEstratum is a data.frame with one stratum of stratum.name
#
		data.split <- with(dataONEstratum, split(x = dataONEstratum, f = id))

		data.split.boot <-
			data.split[sample.int(n = length(data.split), replace = TRUE)]

		data.boot <- do.call(what = rbind, args = data.split.boot)
		data.boot$id <- 
			rep(1:length(data.split.boot), times = lapply(data.split.boot, nrow))
		data.boot$id <- data.boot$id + 1000 * data.boot$age
		return(data.boot)
	}
#----------------------------------------------------------------------------
#	
# START MAIN FUNCTION
#
# If stratum is given: sort on stratum
	if (!data.ordered & !is.null(stratum.name)) {
		if (!is.factor(data[,stratum.name]))
			data[,stratum.name] <- factor(data[,stratum.name])
		data <- data[ order(data[, stratum.name], data$id), ]
	} else if (!data.ordered & is.null(stratum.name)){
		data <- data[order(data$id),]
	}
	if (is.null(stratum.name))
		data.boot <- .f.strat.sam (data)
	else {
		#
		# Split into strata / sample per stratum (lapply) / rebuild into data.boot /
		# make new stratum (IDStratum) / split now into IdStratum  / set new id's /
		# rebuild data.boot
		#
		# Mind to use dropt = TRUE especially for data with missing ages
		#
		stratum.split <- split(x = data, f = data[, stratum.name], drop = TRUE)
		stratum.split.boot <- lapply(stratum.split, .f.strat.sam)
		data.boot <- do.call(what = rbind, args = stratum.split.boot)
		data.boot$IdStratum <- interaction(data.boot[,stratum.name], data.boot$id)
		data.boot <- data.boot[ order(data.boot$IdStratum),]
		data.boot.split <- split(x = data.boot,f = data.boot$IdStratum, drop = TRUE)
		data.boot$id <- 
			rep(1:length(data.boot.split), times = lapply(data.boot.split, nrow))
		data.boot <- data.boot[,-ncol(data.boot)]
	}
	rownames(data.boot) <- 1:nrow(data.boot)
	return(data.boot)
}
