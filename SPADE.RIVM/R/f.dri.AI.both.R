#' Calculates the AIs for age units and age classes for both men and women
#' 
#' @param HIps numerical data frame with pseudo sample with THREE columns 
#'             called    \"age\" , \"sex\" and \"HI\", with the ages, sex 
#'             and the HI's of the  pseudo persons.
#' @param dri.AI.men   data frame with first column called \"age\" and 
#'                     the second column contains the men's AI cut-off points
#'                     for the y.var.name
#' @param dri.AI.women data frame with first column called \"age\" and 
#'                     the second column contains the women's AI cut-off points
#'                     for the y.var.name
#' @param age.classes age.classes vector (numerical)
#'                    numerical: c(x0,x1,...,xn) indicating (x1,x1],(x1,x2]
#' @param output.name string with a part of the output name of the csv file 
#'       (without .csv) which can be found in path, SPADE.OUTPUT.PATH/4_logbooks 
#' @param spade.output.path default is SPADE.OUTPUT.PATH
#'
#' @return returns a data frame with in for  each age class (rows) two values
#' the AI dri and AI.p which equal to 0, 1, 2 or 3, which means 
#' 0 : for each age and sex: value is 0, i.e. median(HI) < AI
#' 1 : for each age and sex: value is 1, i.e. median(HI) >= AI
#' 2 : for some ages in age class: value is 0 and otherwise 1 
#'     (side effect results for each age are written to csv file)
#' 3 : for at least one age men and women have different AI.p's
#'     (side effect results for each age are written to csv file)
#' @examples 
#' function call
#' @export
f.dri.AI.both <- function (HIps, AI.men , AI.women, 	age.classes, 
	spade.output.path = SPADE.OUTPUT.PATH, output.name, level.name){
	#
	#===== definition internal function f.AI.ageclass =====
	#
	f.AI.ageclass <- function(res.AI, fln.compl, level){
		if (sum(is.na(res.AI$AI.p)) == length(res.AI$AI.p))
			return(NA)
		else {
			tmp <- res.AI$AI.p[!is.na(res.AI$AI.p)]
			if (length(unique(tmp)) == 1)
				return(tmp[1])
			else {	
				if (!is.null(level)){
					warn.off()
					write.table(level,	file = fln.compl, append = TRUE, row.names = FALSE, 
						col.names = FALSE)
					write.table(res.AI, file = fln.compl, append = TRUE, sep = ";", dec = ".",	
						row.names = FALSE, col.names = TRUE)
					warn.on()
				}
				if (sum(tmp == 3) > 0)
					return(3)
				else
					return(2)
			}
		}
	}
	#===== END of internal function definition f.AI.ageclass ===== 
#
	f.first.element <- function(x) { return(x[1]) }
#--- END of internal function definition f.first.element
#
#=========================== START f.dri.AI.both ============================
#
	HIps <- HIps[!is.na(HIps[, 2]),]
	
	lst <- HIps[, "sex"] == 1 # men
	missing.ages <- setdiff(unique(HIps[lst, "age"]), AI.men[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.AI.both: the above ages are missing in AI.men")
	}
	# women
	missing.ages <- setdiff(unique(HIps[!lst, "age"]), AI.women[, "age"] )
	if (length(missing.ages) > 0){
		print(missing.ages)
		stop("f.dri.AI.both: the above ages are missing in AI.women")
	}
	
	fln.compl <- paste0(spade.output.path,"/", SPADE.FOLDERS[2], "/", 
		output.name,	"__AI.csv")
	
	ages.both <- 
		intersect(sort(unique(HIps[lst, "age"])), sort(unique(HIps[!lst, "age"])))
# res.AI extension .1 is men and .2 is women
	
	lst.age.men <- match(AI.men[, "age"], ages.both)
	lst.age.men <- lst.age.men[!is.na(lst.age.men)]
	lst.age.women <- match(AI.women[, "age"], ages.both)
	lst.age.women <- lst.age.women[!is.na(lst.age.women)]
	
	res.AI <- data.frame (
		age      = ages.both, 
		driAI.1  = AI.men[lst.age.men,2], 
		median.1 = NA,	
		res.1 = NA, 
		driAI.2  = AI.women[lst.age.women, 2], 
		median.2 = NA,	
		res.2    = NA, 
		AI.p     = NA)
	
	for (sx in 1:2) {
		tmp <- HIps [HIps[, "sex"] == sx, ]
		median.age <- tapply(tmp[, 2], tmp[, "age"], median, na.rm = TRUE)
		
		## Attention there might be missing some ages in the subset
		## this is handled with next math statement
		lst <- match(names(median.age), ages.both) # lst are the ages present
		lst <- lst[!is.na(lst)]
		res.AI[lst.age.men, paste0("median.", sx)][lst] <- median.age[lst]
		res.AI[,  paste0("res.",sx)] <- 
			ifelse(res.AI[, paste0("median.",sx)] >= res.AI[, paste0("driAI.",sx)], 1, 0)
	}
#--- determine the AI.p per age over both sexes
# In case one missing, assign the non-missing one to AI.p
#---
	
# if a missing in women (res.2) AI.p becomes res.1
	lst <- !is.na(res.AI$res.1) & is.na(res.AI$res.2)
	if (sum(lst) > 0)
		res.AI$AI.p [lst] <- 	res.AI$res.1[lst]
	
# if a missing in men (res.1) AI.p becomes res.2
	lst <- is.na(res.AI$res.1) & !is.na(res.AI$res.2)
	if (sum(lst > 0))
		res.AI$AI.p [lst] <- res.AI$res.2[lst]
	
# For all both non-missings: if equal put this value to AI.p else put 3
	lst <- !is.na(res.AI$res.1) & !is.na(res.AI$res.2)
	if (sum(lst) > 0){
		lstEQ <- res.AI$res.1[lst] == res.AI$res.2[lst]
		if (sum(lstEQ) > 0)
			res.AI$AI.p[lst][lstEQ] <- res.AI$res.2[lst][lstEQ]
		if (sum(!lstEQ) > 0)
			res.AI$AI.p[lst][!lstEQ] <- 3
	}

# Split first AI.men because this should give all age classes
# even if some ages are missing in HIps
	AI.men.list <- split(AI.men[,2], cut(AI.men[, "age"], age.classes,
			include = FALSE))
	
	res.AI.list <- split(res.AI, cut(res.AI[, "age"], age.classes, 
			include = FALSE))
	
	HI.split <- split(HIps, cut(HIps[, "age"], age.classes, 
			include = FALSE))
	
	n.list <- length(AI.men.list)
	#
	# recalculate AI.p in case an age class has exactly one norm for all ages
	# This is done here since also HIps is needed
	#
	# Remove missings and recalculate AI.p in case of constant norm	
	for (ii in 1:n.list) {
		tmpCl <- res.AI.list[[ii]]
		if (length(unique(tmpCl[, c("driAI.1", "driAI.2")])) == 1){
			# calculate AI at once over the age class
			res.AI.list[[ii]][, "AI.p"] <- ifelse (
				median(HI.split[[ii]][, 2], na.rm = TRUE) >= tmpCl[1, "driAI.1"], 1, 0)
			res.AI.list[[ii]][, "res.1"] <- res.AI.list[[ii]][, "res.2"] <- 
				res.AI.list[[ii]][, "AI.p"]
		} else {
			if (length(unique(tmpCl[, "driAI.1"])) == 1){
				lst <- HI.split[[ii]][, "sex"] == 1
				res.AI.list[[ii]][, "res.1"] <- ifelse (
					median(HI.split[[ii]][lst, 2], na.rm = TRUE) >= tmpCl[1, "driAI.1"], 1, 0)
			}
			if (length(unique(tmpCl[, "driAI.2"])) == 1){
				res.AI.list[[ii]][, "res.2"] <- ifelse (
					median(HI.split[[ii]][!lst, 2], na.rm = TRUE) >= tmpCl[1, "driAI.2"], 1, 0)
			}
			# For all both non-missings: if equal put this value to AI.p else put 3
			lst <- !is.na(res.AI.list[[ii]]$res.1) & !is.na(res.AI.list[[ii]]$res.2)
			if (sum(lst) > 0){
				lstEQ <- res.AI.list[[ii]]$res.1[lst] == res.AI.list[[ii]]$res.2[lst]
				if (sum(lstEQ) > 0)
					res.AI.list[[ii]]$AI.p[lst][lstEQ] <- res.AI.list[[ii]]$res.2[lst][lstEQ]
				if (sum(!lstEQ) > 0)
					res.AI.list[[ii]]$AI.p[lst][!lstEQ] <- 3
			}
		}
	} 
# message("f.dri.AI.both lines 183-185 to be outcommented")
# tmp.both <<- res.AI.list         # needed to check results
# 	print(res.AI.list)
	return(data.frame (
			AI   = purrr::map_dbl(AI.men.list, f.first.element), 
			AI.p = purrr::map_dbl(res.AI.list, f.AI.ageclass, fln.compl = fln.compl, 
				level = level.name)))
}