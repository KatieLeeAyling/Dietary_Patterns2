#' Makes for overall age and for age classes the final table
#' 
#' @param HIps matrix of two columns "age"and a column with HIs
#' @param age.classes vector defining the age classes
#'                    numerical: c(x0,x1,...,xn) indicating (x1,x1],(x1,x2]
#' @param prb probabilities for the percentiles to be reported
#' @param EAR.men    matrix of two columns "age" and y.var.name containg the
#'                   thresholds
#' @param EAR.women  see EAR.men
#' @param AI.men     see EAR.men
#' @param AI.women   see EAR.men
#' @param UL.men     see EAR.men
#' @param UL.women   see EAR.men
#' @param output.name string with the output name of the csv file (without .csv)
#'            which can be found in path, spade.output.path/4_logbooks 
#' @param spade.output.path default is SPADE.OUTPUT.PATH
#' @param level.name used for the name of the csv file
#' @param bootstrap.ok parameter for the output: default = FALSE, a complete
#'                     table with age classes, and only numerical res for 
#'                     bootstrap.ok = FALSE
#' 
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.sg.table.one <- function (HIps, age.classes, prb, EAR, AI, UL,
	n.prb = 1 + length(prb), n.EAR = length(EAR), n.AI = length(AI), 
	n.UL = length(UL), res, spade.output.path = SPADE.OUTPUT.PATH, 
	output.name = output.name, level.name = NULL, bootstrap.ok = FALSE){
	#--------------------------------------------------
	# Fill first line
	#--------------------------------------------------
	
	n.ageclasses <- length(age.classes) - 1
	
	TOTAL <- c(min(age.classes) , max(age.classes))
	res.rownames <-  c(paste0("(",TOTAL[1],",",TOTAL[2],"]"), "not needed")
	
	if (sum(HIps$age > TOTAL[1] & HIps$age <= TOTAL[2])>0)
		HIps <- HIps[HIps$age > TOTAL[1] & HIps$age <= TOTAL[2],]
	else stop("age.classes and HIps do not correspond")
	
	res.rownames 
	
	# first column of f.percentiles is AM (arithmetic mean)
	# for ALL HIs in age.class TOTAL, so wit TOTAL[1] < age <= TOTAL[2]
	res[1,1:n.prb] <- f.percentiles(HIps[, 2], prb = prb)
	
	jj.cols <- (n.prb + 1):(n.prb + 2)
	if (n.EAR > 0)
		for (ii in 1 : n.EAR) {
			res[1, jj.cols] <- 
				f.dri.one(HIps, EAR[[ii]], dri.type = "EAR", age.classes = TOTAL)
			jj.cols <- jj.cols + 2
		}	
	if (n.AI > 0)
		for (ii in 1 : n.AI) {
			res[1, jj.cols] <- 
				f.dri.AI.one(HIps, AI[[ii]], age.classes = TOTAL, 
					spade.output.path = spade.output.path, output.name = output.name, 
					level.name = NULL)
			jj.cols <- jj.cols + 2
		}	
	if (n.UL > 0)
		for (ii in 1 : n.UL) {
			res[1, jj.cols] <- 
				f.dri.one(HIps, UL[[ii]], dri.type = "UL", age.classes = TOTAL)
			jj.cols <- jj.cols + 2
		}	
	
	if (n.ageclasses == 1) { 
		# In case of 1 age class return the results of res[1, ]
		return(data.frame(res[1,], row.names = res.rownames[1]))
	} else {	
  #--------------------------------------------------
  # Fill all other lines with age classes        one
  #--------------------------------------------------
	row.nrs <- 2:nrow(res)

	HI.list <- split(HIps[, 2], cut(HIps[, "age"], age.classes, include = FALSE)) 
	res[row.nrs,1:n.prb] <- 
		t(as.data.frame(purrr::map(HI.list, f.percentiles, prb = prb)))
	
	res.rownames <- c(res.rownames[1],	names(HI.list))

	jj.cols <- (n.prb + 1):(n.prb + 2)
	if (n.EAR > 0)
		for (ii in 1 : n.EAR) {
			res[row.nrs, jj.cols] <- 
				f.dri.one(HIps, EAR[[ii]], dri.type = "EAR", age.classes = age.classes)
			jj.cols <- jj.cols + 2
		}

	if (n.AI > 0)
		for (ii in 1 : n.AI) {
			res[row.nrs, jj.cols] <- 
				f.dri.AI.one(HIps, AI[[ii]], age.classes = age.classes, 
					spade.output.path = spade.output.path, output.name = output.name, 
					level.name = level.name)
			jj.cols <- jj.cols + 2
		}	
	
	if (n.UL > 0)
		for (ii in 1 : n.UL) {
			res[row.nrs, jj.cols] <- 
				f.dri.one(HIps, UL[[ii]], dri.type = "UL", age.classes = age.classes)
			jj.cols <- jj.cols + 2
		}	
		return(data.frame(res, row.names = res.rownames))
	}
}