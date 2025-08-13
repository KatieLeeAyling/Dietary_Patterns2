#' Calculates the AIs for age units and age classes
#' 
#' @param HIps numerical data frame with pseudo sample with two columns:
#'             first one, called \"age\" and the second one with HI's, with
#'             any name of the  pseudo persons.
#' @param dri.AI dri.AI data frame with first column called \"age\" and 
#'               the second column contains AI cut-off points of the compound
#'               and should have the name of the y.var or in f.spade4 the
#'               compound.name, one of the arguments of f.spade4
#' @param age.classes age.classes vector (numerical)
#'                    numerical: c(x0,x1,...,xn) indicating (x1,x1],(x1,x2]
#' @param output.name string with the output name of the csv file (without .csv)
#'            which can be found in path, SPADE.OUTPUT.PATH/SPADE.FOLDERS[3]
#' @param spade.output.path default is SPADE.OUTPUT.PATH
#'
#' @return returns a data frame with in for  each age class (rows) two values
#' the AI dri and AI.p which equal to 0, 1, 2 or 3, which means 
#' 0 : for each age and sex: value is 0, i.e. median(HI) < AI
#' 1 : for each age and sex: value is 1, i.e. median(HI) >= AI
#' 2 : for some ages in age class: value is 0 and otherwise 1 
#'     (side effect results for each age are written to csv file)
#' 
#' @examples 
#' test_HIps <- data.frame (age = c(7,7,7,9,9,9,10,10,12,14),
#'	HI=c(10,20,30,10,20,30,50,60,40,10))
#' test_HIps <- rbind(test_HIps,test_HIps,test_HIps)
#' test_dri <- data.frame (age=1:15, dri=c(10,10,10,10,10,10,20,20,25,30,
#' 		30,30,30,30,30))
#' f.dri.AI.one(test_HIps, test_dri, age.classes = c(6,14),"testAI.csv")
#' @export
f.dri.AI.one <- function (HIps, dri.AI, age.classes, 
	spade.output.path = SPADE.OUTPUT.PATH, output.name, level.name){
	# AIcop = AI cut-off point
	# res = 0 if median < AIcop, 1 if median >= AIcop per age unit
	# For age classes
	#--------------------------------------------------------------------------
	#--- definition internal function f.AI.ageclass
	f.AI.ageclass <- function(res.AI, fln.compl = fln.compl, level){
		# Start to report
		if (sum(is.na(res.AI$AI.p)) == length(res.AI$AI.p)) # All NA's
			return(NA)
		else {
			tmp <- res.AI$AI.p[!is.na(res.AI$AI.p)]
			if (length(unique(tmp)) == 1)
				return(tmp[1])
			else {	
				if (!is.null(level)){
					warn.off()
					write.table(level,
						file = fln.compl, append = TRUE, row.names = FALSE, col.names = FALSE)
					write.table(res.AI, file = fln.compl,append = TRUE, sep = ";", dec = ".", 
						row.names = FALSE, col.names = TRUE)
					warn.on()
				}
				return(2)
			}
		}
	}
	#--- END of internal function definition f.AI.ageclass
	#
	f.first.element <- function(x) { return(x[1]) }
	#--- END of internal function definition f.first.element
	#
	#=========================== START f.dri.AI.one =============================
	#
	missing.ages <- setdiff(unique(HIps[, "age"]), dri.AI[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.AI.one: the above ages are missing in dri.AI")
	}
	
	fln.compl <- paste0(spade.output.path,"/", SPADE.FOLDERS[2], "/", 
		output.name,	"__AI.csv")
	
	# Start with the calculation of the AI's per age
	median.age <- tapply(HIps[, 2], HIps[, "age"], median, na.rm = TRUE)
	res.AI <- data.frame(age = as.numeric(names(median.age)), median = median.age)
	
	res.AI$AI   <- dri.AI[match(res.AI[, "age"], dri.AI[, "age"]), 2]
	res.AI$AI.p <- ifelse(res.AI$median >= res.AI$AI, 1, 0)
	
	# Split first dri.list because this should give all age classes
	# even if some ages are missing in HIps
	dri.list <- split(dri.AI[,2], cut(dri.AI[, "age"], age.classes, 
			include = FALSE))
	res.AI.list <- split(res.AI, cut(res.AI[, "age"], age.classes, 
			include = FALSE))
	HI.split <- split(HIps, cut(HIps[, "age"], age.classes, 
			include = FALSE))
	
	n.list <- length(dri.list)
	#
	# recalculate AI.p in case an age class has exactly one norm for all ages
	# This is done here since also HIps is needed
	#
	# Remove missings and recalculate AI.p in case of constant norm	
	for (ii in 1:n.list) {
		tmpClass <- res.AI.list[[ii]]
		if (sum(is.na(tmpClass[, "AI"])) > 0) 
			tmpClass <- tmpClass[!is.na(tmpClass[, "AI"]), ]
		if (length(unique(tmpClass[, "AI"])) == 1){
			# calculate AI at once over the age class
			res.AI.list[[ii]][, "AI.p"] <- ifelse (
				median(HI.split[[ii]][, 2], na.rm = TRUE) >= tmpClass[1, "AI"], 1, 0)
			}
	} 
	
#	message("AI.one line 106")
#	tmp.one <<- res.AI.list         # needed to check results
	
	return(data.frame (
			AI   = purrr::map_dbl(dri.list, f.first.element), 
			AI.p = purrr::map_dbl(res.AI.list, f.AI.ageclass, fln.compl = fln.compl,
				level = level.name)))
}