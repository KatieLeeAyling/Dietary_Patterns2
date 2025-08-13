#' Calculates for given age classes and EARs/ULs the percentage below/above 
#' 
#' @param HIps named list of numerical data frame with two columns called
#'                 \"age\" and \"HI\", with the ages and the HI's of the 
#'       	         pseudo persons. The list is either for men or women and 
#'                 the names are the age class names c("(x0,x1]", "(x1,x2]",...) 
#'                 >>> HIps should be already ordered on age !! <<<
#' @param dri.men named data frame with first column called \"age\"
#'               and the second column contains either EARs or ULs
#'               of the compound (and the third column contains sex)
#' @param dri.women named data frame with first column called \"age\"
#'               and the second column contains either EARs or ULs
#'               of the compound (and the third column contains sex)
#' @param dri.type string either "EAR" or "UL"
#' @param age.classes vector defining the age classes (one type only)
#'                    numerical: c(x0,x1,...,xn) indicating (x1,x1],(x1,x2]
#'
#' @return data frame with the age classes as rows and as columns
#' the thresholds and the proportions (%) above or below the threshold  
#' 
#' @examples 
#' function call
#' @export
f.dri.both <- function (HIps, dri.men, dri.women, dri.type, age.classes){
	# function definition for ONE age class
	f.first.element <- function(x) { return(x[1]) }
	#
	f.comp <- function(x, threshold, dri.type = dri.type){
		if (dri.type == "EAR")
			return(
				ifelse (is.na(threshold), yes = NA,	no = ifelse (x < threshold, -999, x)) )
		else 
			return(
				ifelse (is.na(threshold), yes = NA,	no = ifelse (x > threshold, -999, x)) )
	}
	f.prc <- function (x) { 
		# prc = percentage
		lst <- !is.na(x)
		if (sum(lst) > 0)
			return (100 * sum(x[lst] == -999) / length(x[lst]))
		else
			return(NA)
	}
	#---------------------------------------------------------------------------
	# NEW approach in 202102: 
	# * age = 0, zero is also possible! 
	# * some ages are missing in HIps[, "age"]
	# Step 0: check if all age's of data are present in dri 
	# 
	# Step 1: Change HI values of HIps into -999 according to dri.type
	# Step 2: Split HIps into age.classes
	# Step 3: Calculate percentages and return data frame with norm and norm.p
	#---------------------------------------------------------------------------
	if (dri.type != "EAR" & dri.type != "UL")
		stop("f.dri.both: dri.type should be either \"EAR\" or \"UL\"")
	
	HIps <- HIps[!is.na(HIps[, 2]),]
	
	lst <- HIps$sex == 1 # men
	missing.ages <- setdiff(unique(HIps[lst, "age"]), dri.men[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.both: the above ages are missing in ", dri.type, ".men")
	}
 # women
	missing.ages <- setdiff(unique(HIps[!lst, "age"]), dri.women[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.both: the above ages are missing in ", dri.type, ".women")
	}
	
	### In next.line lst.age tells which age of dri.men should be used
	### for each person by the results of the match
	lst.age <- match(HIps[lst, "age"], dri.men[, "age"])
	HIps[lst, 2] <- f.comp( HIps[lst, 2], dri.men[lst.age, 2], dri.type)
	# women
	lst.age <- match(HIps[!lst, "age"], dri.women[, "age"])
	HIps[!lst, 2] <- f.comp( HIps[!lst, 2], dri.women[lst.age, 2], dri.type)
	# dri.list only needed for the *first* element of the men's dri's
 # which will be reported
	dri.list <- split(dri.men[,2], cut(dri.men[, "age"], age.classes, 
			include = FALSE))
	HI.list <- split(HIps[, 2], cut(HIps[, "age"], age.classes, 
			include = FALSE))
	
	res <- data.frame( 
		EAR = purrr::map_dbl(dri.list, f.first.element), 	
		EAR.p = purrr::map_dbl(HI.list, f.prc))
	if (dri.type == "UL") 
		names(res) <- c("UL", "UL.p")
	return(res)
}