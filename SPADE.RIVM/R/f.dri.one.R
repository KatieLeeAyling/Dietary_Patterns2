#' Calculates for given age classes and EARs/ULs the percentage below/above 
#' 
#' @param HIps numerical data frame with two columns called
#'                 \"age\" and \"HI\", with the ages and the HI's of the 
#'       	         pseudo persons. The list is either for men or women and 
#'                 the names are the age class names c("(x0,x1]", "(x1,x2]",...) 
#'                 >>> HIps should be already ordered on age !! <<<
#' @param dri.df named list of data frames with first column called \"age\" and 
#'               the second column contains either EARs (%<) or ULs (% >) 
#'               of the compound
#' @param dri.type string either "EAR"or "UL"
#' @param age.classes vector (numerical or character)
#'                    numerical: c(x0,x1,...,xn) indicating (x1,x1],(x1,x2]
#'
#' @return data frame with the age classes as rows and the thresholds and 
#' the percentages above or below the threshold as columns
#' @examples 
#' function call
#' @export
f.dri.one <- function (HIps, dri.df, dri.type, age.classes){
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
	#
	f.prc <- function (x) { 
		lst <- !is.na(x)
		if (sum(lst) > 0)
			return (100 * sum(x[lst] == -999) / length(x[lst]))
		else
			return(NA)
	}
	#---------------------------------------------------------------------------
	# The essential step is to calculate FIRST for each individual
	# if the HI is above or below the cut-off point (NA-value) AND
	# dri[, "age"] should be 1:100, so that age corresponds with index fo dri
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
	
	missing.ages <- setdiff(unique(HIps[, "age"]), dri.df[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.one: the above ages are missing in ", dri.type)
	}
	
	### In next.line lst.age tells which age of dri.df should be used
	### for each person by the results of the match
	lst.age <- match(HIps[, "age"], dri.df[, "age"])
	HIps[, 2] <- f.comp(HIps[, 2], dri.df[lst.age, 2], dri.type)
	
	# dri.list only needed for the *first* element of the men's dri's
	# which will be reported
	dri.list <- split(dri.df[,2], cut(dri.df[, "age"], age.classes, 
			include = FALSE)) 
	HI.list <- split(HIps[, 2], cut(HIps[, "age"], age.classes, 
			include = FALSE))
	
	res <- data.frame( 
		EAR = purrr::map_dbl(dri.list, f.first.element), 	
		EAR.p = purrr::map_dbl(HI.list, f.prc))
	if (dri.type == "UL") 
		names(res) <- c("UL", "UL.p")
	
	return(as.matrix(res))
}