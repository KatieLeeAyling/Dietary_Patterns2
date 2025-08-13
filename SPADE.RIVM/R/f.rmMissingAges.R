#' This function eliminates the missing ages in data.short from the other data
#' 
#' @param data_long     a dataset with all ages e.g.dt.pop, EAR.1, AI and UL.1
#' @param data_short    the data selection from data in f.spade etc.
#' @param backtrans.nr the nr for the backtransformation
#'                     backtransformation = 1 : use all ages in min.age:max.age
#'                     backtransformation > 1 : use only ages present in data
#'                 
#'
#' @return data.long, but without the missing ages from data.short
#' @examples 
#' spade.dt.pop <- f.rmMissingAges (dt.pop,data)
#' spade.EAR.1  <- f.rmMissingAges (EAR.1,data)
#' @export
f.rmMissingAges <- function (data_long, data_short, backtrans.nr){
	if (is.data.frame(data_long) & is.data.frame(data_short)){
		data_shortAge <- sort(unique(data_short$age))
		RNG <- range(data_shortAge)
		data_long <- data_long[data_long$age >= RNG[1],]
		data_long <- data_long[data_long$age <= RNG[2],]
		if (backtrans.nr == 1)
			return(data_long) else{
			if (length(unique(data_long$age)) < length(data_shortAge))
				stop("f.rmMissingAges: data_long has less unique ages than data_short")
			OKages <- intersect(data_long$age,data_shortAge)
			if (length(OKages) > 0){
				for (NOTage in setdiff(data_long$age,data_shortAge))
					data_long <- data_long[data_long$age != NOTage,]
			}
		}
	} else if (is.vector(data_long) & is.vector(data_short)){
		data_short <- sort(unique(data_short))
		data_long <- data_long[data_long >= min(data_short)]
		data_long <- data_long[data_long <= max(data_short)]
		if (backtrans.nr == 1)
			return(data_long) 
		#print(data_long)
		if (length(unique(data_long)) < length(data_short)) {
			stop("f.rmMissingAges: data_long has less unique elements than data_short")
			data_long <- intersect(data_long,data_short)
		}
	}
	return(data_long)
}