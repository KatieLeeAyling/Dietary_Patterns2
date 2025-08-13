#' What the function does (one line)
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.select <-
	function(data, spade.model = NULL, min.age = NULL, max.age = NULL, 
		sex.label = NULL, rm.outliers.ok = FALSE, y.var.name = NULL)
{
	if (!is.null(spade.model)) {
		min.age <- spade.model$min.age
		max.age <- spade.model$max.age
		sex.label <- spade.model$sex.label
#----------------------------------------------------
# If there are missing values in data[,y.var.name]
# eliminate those individuals from data
# Note that this is done in f.spade and outside
# f.spade the results in spade.model are used
#----------------------------------------------------
		if (!is.null(spade.model$NAs))
			if (spade.model$NAs > 0){
				lst <- unique(data$id[is.na(data[, spade.model$y.var.name])])
				for (ii in lst)
					data <- data[data$id != ii,]
			}
	}
	if (sex.label == "male" | sex.label == "men")
		ans.sex <- 2
	else if (sex.label == "female" | sex.label == "women")
		ans.sex <- 3
	else if (sex.label == "both")
	  ans.sex <- 1
	else 
		stop("sex.label should be \"male\"/\"men\", \"female\"/\"women\" or \"both\"")
	switch (ans.sex,
		data.dt <- data,
		data.dt <- data[data$sex == 1, ],
		data.dt <- data[data$sex == 2, ]
	)
	if (!is.null(min.age) && !is.null(max.age)){
		data.dt <- data.dt[data.dt$age <= max.age,]
		data.dt <- data.dt[data.dt$age >= min.age,]
	}
#	if (!is.null(y.var.name)){
#		lst <- unique(data.dt$id[is.na(data.dt[,y.var.name])])
#		for (ii in lst)
#			data.dt <- data.dt[data.dt$id != ii,]
#	}
	if (rm.outliers.ok)
		if (!is.null(spade.model$id.outliers)) {
			for (idid in spade.model$id.outliers)
				data.dt<- data.dt[data.dt$id != idid,]
			cat("\nf.select: >>> ",length(spade.model$id.outliers),
				"persons with at least one outlier are removed<<<\n")
		} 
	return(data.dt)
}

