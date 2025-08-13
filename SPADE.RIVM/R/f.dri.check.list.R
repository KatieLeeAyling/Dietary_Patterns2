#' This function prepares all dri data frames for f.spade.subgroups of one type
#' and returns the number 
#' of dri's in the dri-list.
#' 
#' @param dri.list.men   the list of dri's of type dri.type for men
#' @param dri.list.women the list of dri's of type dri.type for women
#' @param dri.type       the dri.type EAR, AI or UL
#' @param data.age       vector with the unique ages in the used data set
#' @param y.var.name the dependent variable of the SPADE model
#' 
#' @details this function (SPADE.RIVM 4.0.091) is a generalization of the
#' earlier versions. The variable data.age is a vector which the present ages
#' in the analysis. This includes 0 (zero) and accepts that some ages in
#' [min.age, max.age] are NOT present in the data. Including 0 implies that 
#' the row numbers doesn't anymore correspond with age. 
#' 
#' @return returns the number of dri.type dri's. The side effect is that
#' two lists SP.dri.type.men and   SP.dri.type.women are saved
#' 
#' @examples 
#' function call only in f.spade.subgroups 
#' 	n.EAR <- f.dri.check.list(EAR.men, EAR.women, dri.type = "EAR", 
#'  data.age = sort(unique(data[, "age"]), y.var.name = y.var.name)
#' 
#' @export
f.dri.check.list <- function (dri.list.men, dri.list.women, dri.type, 
	data.age, y.var.name)
{
	#===
	# Internal functions to select/make columns age and y.var.name
	# with check on age = 1,2,3,... 
	# 20210201: improvement generalize 1,2,3,... and look 
	#           if all ages from min.age to max.age are present in dri$age
	#           so age 0 will not cause any problem
	#===
	f.prep <- function(dri.df, data.age, y.var.name) {
		if ( match("age", names(dri.df), nomatch = 0) == 0){
			stop("f.dri.check: column \"age\" is missing in one of the dri data frames")
		} else	{
			lst <- match(data.age, dri.df[, "age"], nomatch = 0)
			if (sum(lst == 0) > 0){
				cat("\n The next ages in the data are not present in a dri data frame\n")
				print(setdiff(data.age, dri.df[, "age"]))
				stop("f.dri.check: add the missing ages to your dri data frame")
			}
		}
		if ( match(y.var.name, names(dri.df), nomatch=0) == 0){
			dri.df$zzzz <- NA
			names(dri.df)[ncol(dri.df)] <- y.var.name
			# warning("Missing column ", y.var.name, " in a dri data frame is added")
		}
		# deliver matrix instead of data.frame, since this maybe much faster
		# Efficient R programming, Gillespie, pag 135
		mat <- data.matrix(dri.df[, c("age", y.var.name)])
		names(mat) <- c("age", y.var.name)
		return(mat)
	}
	#==========================================================
	# check list properties dri.list.men and dri.lsist woman
	#==========================================================
	new.name.men   <- paste0("SP.",dri.type,".men") 
	new.name.women <- paste0("SP.",dri.type,".women") 
	if (is.null(dri.list.men) && is.null(dri.list.women)){
		assign(new.name.men,   NULL, 1)
		assign(new.name.women, NULL, 1)
		n.dri <- 0
	} else if (!is.list(dri.list.men) || !is.list(dri.list.women))
		stop("Both ", dri.type, " definitions have to be a list!")
	else if (length(dri.list.men) != length(dri.list.women))
		stop("Both ", dri.type, " should be lists of the same length")
	else if (sum(as.data.frame(lapply(dri.list.men, is.null))-
			as.data.frame(lapply(dri.list.women, is.null))) != 0)
		stop("f.dri.check.list: dri.list for men or/and women has a NULL element")
	else
		n.dri <- length(dri.list.men)
#	print (lapply(dri.list.men, f.prep, y.var.name = y.var.name));stop()
	if (n.dri > 0){
		tmp <- 
			lapply(dri.list.men, f.prep, data.age = data.age, y.var.name = y.var.name)
		for (ii in 1:length(tmp))
			tmp[[ii]] <- as.data.frame(tmp[[ii]])
		assign(new.name.men, tmp,			pos = 1)
		tmp <- 
			lapply(dri.list.women, f.prep, data.age = data.age, y.var.name = y.var.name)
		for (ii in 1:length(tmp))
			tmp[[ii]] <- as.data.frame(tmp[[ii]])
		assign(new.name.women, tmp, pos = 1)
	}
	return(n.dri)
}