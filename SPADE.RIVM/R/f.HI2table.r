f.HI2table <- function(HI.pseudo, prob=prb, age.classes=NULL)
{
#------------------------------------------------------------------
# f.HI2table
# makes from data.frames
# 	a) HI.pseudo with columns age and hi
# or
# 	b) freq with columns age and freq
	# c) amounts with columns age and amount
# PART 1
# a data frame with age by c(AM,prob) (rows x columns)
# PART 2
# a table with age.classes on the rows and c(AM,prob) as columns
#------------------------------------------------------------------
	yrs <- as.vector(sort(unique(HI.pseudo$age)))
	n.prb <- length(prob)
#	
# PART 1 (for use in f.age.distr.plot)
#
	if (is.null(age.classes)) {
		res.quant.yrs <- tapply(HI.pseudo[,2], HI.pseudo$age, quantile,prob=prob)
		res.AM.yrs <- tapply(HI.pseudo[,2], HI.pseudo$age, mean)
		res.yrs <- data.frame(AM=as.vector(res.AM.yrs),
			matrix(unlist(res.quant.yrs),ncol=n.prb,byrow = TRUE))
		names(res.yrs)[-1] <- paste0("P",prob) 
		return(list(yrs=yrs,distr=res.yrs))
	} else {
#
# PART 2 (for writing amounts, frequencies or habitual intakes into table
#
	 	HI.class <- split(HI.pseudo[,2],
				cut(HI.pseudo$age, age.classes,include = FALSE), drop = TRUE)
		yrs.class <- split(yrs,cut(yrs,age.classes,include = FALSE), drop = TRUE)
		n.class <- length(HI.class)
# Start in case R.ok = TRUE for classes
		res.AM.class <- t(matrix(unlist(lapply(HI.class,mean)),nrow=1))
		res.quant.class <- t(matrix(unlist(lapply(HI.class, quantile, prob = prob)),
			nrow=n.prb))
		output <- cbind(res.AM.class,res.quant.class)
  	dimnames(output) <- list(names(yrs.class), c("AM",paste0("P", 100 * prob)))
			if (length(yrs)==1) 
				dimnames(output)[[1]] <- paste0("(",yrs-1,",",yrs,"]")
		return(output)
	}
	return(invisible())
}