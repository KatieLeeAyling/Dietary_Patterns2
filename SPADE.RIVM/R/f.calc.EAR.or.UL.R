#' Calculates the EAR or UL for one EAR / UL at a time for all age classes
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' see SPADE function f.spade.pseudo.calc for application
#' f.calc.EAR.or.UL(HIps = HI.pseudo, y.var.name = y.var.name,
#'   age.classes = age.classes,	type = "EAR",	nr = ii)
#' 
#' @export
f.calc.EAR.or.UL <- function(HIps, y.var.name, age.classes, type = "EAR", nr = 1){
	#
	# Check on type: only "EAR" and "UL" are allowed
	#
	if (is.na(match(type, c("EAR", "UL"))))
		stop("Argument type should be or \"EAR\" or \"UL\"")
	#
	# Get the dri data
	#
	dri.name <- paste0("spade.", type, ".", nr)
	if (exists(dri.name, where = 1)){
		norm.table <- get(dri.name, pos = 1)
	} else 
		stop(dri.name, "can not be found")

	n.class <- length(age.classes) - 1
	# If y.var.name not in norm table return a data frame of NAs
	if (is.na(match(y.var.name, names(norm.table))))
	{
		res <- data.frame (t1 = rep(NA, n.class), t2 = rep(NA, n.class))
	} else {
		
		#
		# match is powerful help to connect the personal dri, based on age, 
		# to each person, but first there is a check if alle ages in HIps are 
		# present in the dri data
		#
		lst <- match(HIps[, "age"], norm.table[, "age"])
		if (sum(is.na(lst)) > 0){
			f.catSink(paste("\nThe following ages are not in ", dri.name, "\n"), 
				obj = sort(unique(HIps[is.na(lst), "age"])), wh = 1:3)
			stop("Add the missing thresholds for the indicated ages in ", dri.name)
		}
		#
		# add for each person his/her dri (depending on age) and 
		# check if y.var.name is in norm.table
		
		HIps$dri <- norm.table[lst, y.var.name]
		
		#
		# Calculate per person the result w.r.t. dri (depending on age)
		#
		if (type == "EAR")
			HIps$res <- ifelse(HIps[, 2] < HIps[, "dri"], 1, 0)
		else if (type == "UL")
			HIps$res <- ifelse(HIps[, 2] > HIps[, "dri"], 1, 0)
  
		# lst.dri are the indexes for the dri value of the first age in the age class
		lst.dri <- match(1 + age.classes[-length(age.classes)], norm.table[, "age"])
		class.dri <- norm.table [lst.dri, y.var.name]
		
		class.res <- split(HIps[, "res"], cut(HIps$age,	age.classes, include = FALSE),	
			drop = TRUE)

		class.perc <- rep(NA, n.class) # change only if a percentage essists
		for (jj in 1 : n.class){
			if (!is.na(sum(class.res[[jj]])))
				class.perc[jj] <- 100 * sum(class.res[[jj]])/length(class.res[[jj]])
		}
		res <- data.frame(dri = class.dri, perc = class.perc)
	}
	
	names(res) <- c(paste0(type, nr), paste0(type, nr, ".p"))
	return(res)
}


