#' This function checks the conditions for a SPADE model
#' 
#' @param FUN indicating the 9 possible functions \code{f.spade}, 
#'    \code{f.spade.neverconsumers}, \code{f.spade.supplement}, \code{f.spade3}, 
#'    \code{f.spade.multiple}, \code{f.spade4}, \code{f.spade.bootstrap}, 
#'    \code{f.spade.subgroups}, \code{f.spade.maxfort}  
#' @param data dataframe with the data to be used in the model
#' @param min.age numeric, minimum age for the analysis
#' @param max.age numeric, maximum age for the analysis
#' @param sex.label string with defines the gender to be analysed, 3 options
#'        sex.label = "male"/"men", sex.label = "female"/"women", sex.label = "both"
#'        In the dataset sex = 1 is men-male and sex = 2 is women-female
#' @param weights.name string, column name for survey weights (default = NULL)
#' @param fun.name is string with the name of the functions. Default "spade"
#'                 but also "spade3", "spade4" or "spade.subgroups"
#' 
#' @details 
#' Conditions that are checked (and if non fullfilled a clear error is given):
#' 
#' a) Are \code{frml.ia} and \code{frml.if} defined by the user and 
#'    is \code{frml.ia} a formula? 
#' 
#' b) Do the dependent variables in \code{frml.ia} and \code{frml.if} agree, 
#'    in case \code{frml.if} is  a formula?
#' 
#' c) If \code{frml.if} is not a formula, it should be \code{"no.if"}
#'    a)...c) should be checked also for \code{f.spade3} and \code{f.spade4}
#'            for the corresponding counter parts
#' 
#' d) Are all variables and \code{id}, \code{age}, \code{sex} and 
#'    \code{weights.name} present in data?
#' 
#' e) Variable \code{id} should be of type \code{numeric}
#'  
#' f) Variable \code{age} should be of type \code{real}, and the values are to 
#'    be units e.g. year or days)
#' 
#' g) Variable \code{sex} has only two values \code{1 = men}, \code{2 = women}
#' 
#' h) Variable \code{max.age} should be <= \code{max(age)}
#' 
#' i) Variable \code{min.age} should be >= \code{min(age)}
#' 
#' j) Are survey weights normalized (for "spade", not for "spade3")
#' 
#' k) For all personal covariables and weights: check if every person has one
#'    unique value per variable
#' 
#' \code{f.spade.subgroups.bootstrap} doesn't use \code{f_check_data} since
#' in this function the spade_INFO different for each type of age class
#' and therefor constructed at the end of \code{f.spade.subgroups.bootstrap}.
#' 
#' The (function specific) return list of information from the function
#' call will be used in \code{f_make_spade_INFO}.
#' 
#' @return a function specific list of information of the function call 
#'         Next list is the list for \code{f.spade}
#'         \code{list (fun.name = fun.name, data.name = name.data.orig,	
#'	           			yvar.names = yvarNames, covar.names = covarNames, 
#'		           		compound.name = compoundName, model.type = model.type, 
#'			           	nocovariables = nocovariables, sex.label = sex.label, 
#'				           sex.txt = sex.label.txt,	min.age = min.age, max.age = max.age)}
#' 
#' @examples 
#' === f.spade
#' f_check_data(FUN = f.spade, frml_list = frml_list, data = data, 
#'			name.data.orig = dt.name,  min.age = min.age, max.age = max.age, 
#'			sex.label = sex.label,	weights.name = weights.name, fun.name = fun.name, 
#'			data.comment = data.comment, verbose = FALSE)
#' 
#' @export
f_check_data <- function(FUN, data, min.age, max.age, sex.label, 
	weights.name = NULL, name.data.orig = dt.name, data.comment, 
	groups.frml = NULL,	fun.name = "spade", frml_list, verbose = FALSE){
	#----------------------------------------------------------------------------
	#=====
	# internal function to check for one column unique value per person
	# Since $id is needed, a simple apply is not possible
	#=====
	test_unique_values <- function(x, var_name) {
		# x is a data frame
		# var_name is a column name of x
		res <- as.numeric(
			tapply(x[, var_name], x$id, function(y) length(unique(y)))
		)
		return(ifelse(length(unique(res)) == 1, TRUE, FALSE))
	}
	
	#=====
	# Internal function to check if a formula is a formula
	#=====
	is.formula <- function(x){ inherits(x, "formula") }
	
	#=====
	# Internal function to check the formula for intake *amounts*
	# check of formula's for the three function types f.spade, f.spade3, f.spade4
	#=====
	test.frml.ia <- function(frml.ia) {
		if (!is.formula(frml.ia)) 
			stop("f_check_data: frml.ia is not a formula")
		if (!length(grep("frml.ia", names(frml_list))) > 0)
			stop("Check if \"frml.ia\" and/or \"frlm.if\" are explicitely given in",
				" function call")
		else
			return(all.vars(frml.ia)[1])
	}
	
	#=====
	# Internal function to check the formula for intake *frequencies*
	#=====
	test.frml.if <- function(frml.if, y.var.name, covarNames, ia.mod = "BCNfp") {
#------------------------------------------------------------------------------
# variable model.type indicates the type for the intake frequency modelling
# *****
# ~cs   = probs as cubic splines of age, with BetaBinomial logistic model
# ~cs1  = probs as constant of age, with BetaBinomial logistic model
# ***** all other types are logistic normal model and use lme4 and amer
# ~fp1  = probs with lmer model as constant (no age involved)
# ~fp   = probs as fractional polynomials of age
# other = or a constant or other covariables like FFQ
#------------------------------------------------------------------------------
		model.type <- ia.mod
		if (!is.formula(frml.if)){
			if (frml.if != "no.if")
				stop("For a 1-part model type:  frml.if = \"no.if\"")
		} else if (all.vars(frml.if)[1] != y.var.name) {
			stop("f_check_data: frml.ia and frml.if have different ",
				"dependent variables, i.e. ", y.var.name, " and ", all.vars(frml.if)[1])
		} else if (length(grep("cs", as.character(frml.if)[3])) == 1){
			if.mod <- "BBcs"
			model.type <- c(ia.mod, if.mod)
		} else if (length(grep("fp",as.character(frml.if)[3])) == 1) {
			if.mod <- "LNfp"
			model.type <- 	c(ia.mod, if.mod)
		} else 
			model.type <- "other"
		if (length(model.type) == 2)
			names(model.type) <- c("ia.mod", "if.mod")
		
		return(list(covarNames = unique(c(covarNames, all.vars(frml.if)[-1])),
				model.type = model.type))
	}
	#===== === =  END OF INTERNAL FUNCTIONS DEFINITION  = === =====
	
	#----------------------------------------------------------------------------
	# Start of function f_check_data
	#----------------------------------------------------------------------------
	
	dt.name <- name.data.orig
	name.data.orig <- paste0(name.data.orig, "     ", data.comment)
	covarNames <- NULL
	#-----------------------------------------------------------------------------
	# f.spade : test if formula's are formula's & detect yvarNames and covarNames
	#-----------------------------------------------------------------------------
	if (fun.name == "spade"){
		yvarNames <- y.var.name <- test.frml.ia(frml_list$frml.ia)
		covarNames <- unique(all.vars(frml_list$frml.ia)[-1])
		out <- test.frml.if (frml_list$frml.if, y.var.name, covarNames)
		covarNames    <- out[[1]]
		model.type    <- out[[2]]
		compoundName = yvarNames
		n.boot <- NULL
	}
	#--------------------------------------------------
	# f.spade3 : formula test and covarNames detection
	#--------------------------------------------------
	if (fun.name == "spade3"){
		y.var.name1 <- test.frml.ia(frml_list$frml.ia.nonsu)
		covarNames  <- unique(all.vars(frml_list$frml.ia.nonsu)[-1])	
		out  <- test.frml.if (frml_list$frml.if.nonsu, y.var.name1, covarNames)
		covarNames <- out[[1]]
		model.type <- out[[2]]
		
		y.var.name2 <- test.frml.ia(frml_list$frml.ia.su)
		covarNames  <- c(covarNames, unique(all.vars(frml_list$frml.ia.su)[-1]))	
		out  <- test.frml.if (frml_list$frml.if.su, y.var.name2, covarNames)
		covarNames <- out[[1]]
		model.type2 <- out[[2]]
		
		if (y.var.name1 != y.var.name2)
			stop("The dependent variables for the non-user part and user part disagree")
		
		yvarNames  <- c(y.var.name1, test.frml.ia(frml_list$frml.ia.supp))
		covarNames <- c(covarNames, unique(all.vars(frml_list$frml.ia.supp)[-1]))	
		out <- test.frml.if (frml_list$frml.if.supp, yvarNames[2], covarNames)
		covarNames <- c(out[[1]], frml_list$supp.user.name)
		model.type3 <- out[[2]]
		compoundName <- y.var.name1
	} 
	
	if (fun.name == "spade.neverconsumers"){
		yvarNames <- y.var.name <- test.frml.ia(frml_list$frml.ia)
		covarNames <- unique(c(all.vars(frml_list$frml.ia)[-1], 
				frml_list$neveruser.name))
		out <- test.frml.if (frml_list$frml.if, y.var.name, covarNames)
		covarNames    <- out[[1]]
		model.type     <- out[[2]]
		compoundName = yvarNames
		n.boot <- NULL
	}
	
	if (fun.name == "spade.multiple") {
		yvarNames <- covarNames <- NULL
		if (!is.null(frml_list$frml.ia) & !is.null(frml_list$frml.if)){
			n.frml <- length(frml_list$frml.ia)
			if (length(frml_list$frml.if) != n.frml)
				stop("frml.ia and frml.if have different number of formula\'s")
			for (ii in 1:n.frml){
				y.var <- test.frml.ia(frml_list$frml.ia[[ii]])
				covarNames <- 
					c(covarNames, unique(all.vars(frml_list$frml.ia[[ii]])[-1]) )
				out <- 
					test.frml.if (frml_list$frml.if[[ii]], y.var, covarNames)
				yvarNames <- c(yvarNames, y.var)
				covarNames <- out[[1]]
				model.type <- out[[2]]
				compoundName <- frml_list[["compound.name"]]
			}
		}
	}
	
	if (fun.name == "spade.supplement"){
		yvarNames <- y.var.name <- test.frml.ia(frml_list$frml.ia.supp)
		covarNames <- c(unique(all.vars(frml_list$frml.ia.supp)[-1]), 
			frml_list$supp.user.name)
		out <- test.frml.if (frml_list$frml.if.supp, y.var.name, covarNames,
			ia.mod="tree")
		covarNames    <- out[[1]]
		model.type    <- out[[2]]
		compoundName = yvarNames
		n.boot <- NULL
	}
	
	if (fun.name == "spade4" || fun.name == "spade.maxfort"){
		yvarNames <- covarNames <- 	model.type <- NULL
		compoundName <- frml_list[["compound.name"]]	
		model.type <- NULL
		
		#
		# Multi part  in f.spade4
		#
		if (!is.null(frml_list$frml.ia.multi) & !is.null(frml_list$frml.if.multi)){
			n.ia.multi <- length(grep("~", frml_list$frml.ia.multi))
			n.if.multi <- length(grep("~", frml_list$frml.if.multi)) + 
				length(grep("no.if", frml_list$frml.if.multi))
			if (n.ia.multi != n.if.multi)
				stop("frml.ia.multi and frml.if.multi have different number of formula\'s")
		} else
			n.ia.multi <- 0
		
		if (n.ia.multi == 1) {
			y.var <- test.frml.ia(frml_list$frml.ia.multi)
			covarNames <- 
				c(covarNames, unique(all.vars(frml_list$frml.ia.multi)[-1]) )
			out <- 
				test.frml.if (frml_list$frml.if.multi, y.var, covarNames)
			yvarNames <- c(yvarNames, y.var)
			covarNames <- out[[1]] # has all covarNames until now
			model.type <- out[[2]]
		} else if (n.ia.multi > 1) { 
			for (ii in 1:n.ia.multi){
				y.var <- test.frml.ia(frml_list$frml.ia.multi[[ii]])
				covarNames <- 
					c(covarNames, unique(all.vars(frml_list$frml.ia.multi[[ii]])[-1]) )
				out <- 
					test.frml.if (frml_list$frml.if.multi[[ii]], y.var, covarNames)
				yvarNames <- c(yvarNames, y.var)
				covarNames <- out[[1]] # has all covarNames until now
				model.type <- out[[2]]
			}
		}
		
		# Energy part in f.spade.maxfort (not in f.spade4)
		if (fun.name == "spade.maxfort" || fun.name == "f.spade.maxfort"){
			if (!is.null(frml_list$frml.ia.energy)) 
				yvar.name.energy <- test.frml.ia(frml_list$frml.ia.energy)
		covarNames <- c(covarNames, unique(all.vars(frml_list$frml.ia.energy)[-1]))
		yvarNames  <- c(yvarNames, yvar.name.energy)
		covarNames <- c(covarNames, out[[1]]) # has all covarNames until now
		model.type <- out[[2]]
		}
		
		#
		# Never-user part in f.spade4
		#
		if (!is.null(frml_list$frml.ia.never) & !is.null(frml_list$frml.if.never)){
			y.var <- test.frml.ia(frml_list$frml.ia.never)
			covarNames <- c(covarNames, unique(all.vars(frml_list$frml.ia.never)[-1]))
			out <- test.frml.if (frml_list$frml.if.never, y.var, covarNames)
			yvarNames  <- c(yvarNames, y.var)
			covarNames <- c(covarNames, out[[1]]) # has all covarNames until now
			model.type <- out[[2]]
			if (!is.null(frml_list$neveruser.name) )
				covarNames <- 
					c(covarNames,  frml_list$neveruser.name)
			else 
				stop("Check never-user part: at least one of the arguments",
					"\"neveruser.name\"  or \"neveruser.index\" are missing")
		}
		
		#
		# Supplement part in f.spade4
		#
		if (!is.null(frml_list$frml.ia.supp) & !is.null(frml_list$frml.if.supp)){
			y.var <- test.frml.ia(frml_list$frml.ia.supp)
			covarNames <- c(covarNames, unique(all.vars(frml_list$frml.ia.supp)[-1]))
			out <- test.frml.if (frml_list$frml.if.supp, y.var, covarNames)
			yvarNames  <- c(yvarNames, y.var)
			covarNames <- c(covarNames, out[[1]])
			model.type <- out[[2]]
			if (!is.null(frml_list$supp.user.name))
				covarNames <- c(covarNames,  frml_list$supp.user.name)
			else 
				stop("Check supplement part: \"supp.user.name\" is missing")
		}
		covarNames <- unique(covarNames)
	}
	
 # covarNames from groups.frml
	if (!is.null(groups.frml))
		covarNames <- c(covarNames, all.vars(groups.frml))
	
	weights.name.original <- weights.name
	weights.name <- "spade.weights"
	
	nms2test <- unique(c("age", "sex", yvarNames, covarNames, weights.name))
	# If present eliminate fp1 and cs1
	if (sum(match(c("fp1", "cs1") , nms2test, nomatch = 0)) > 0){
		lst <- match(c("fp1", "cs1") , nms2test, nomatch = 0)
		nms2test <- nms2test[-lst[ lst > 0]]
	}
	#
	if (is.character(data)){
		dt <- get(data, pos = 1)
	} else 
		dt <- data
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt), ")")
	
	if (f.is.tibble(dt))
		dt <- as.data.frame(dt)
	
	names.dt <- names(dt)
	nms <- setdiff (nms2test, names.dt)
	if (length(nms) > 0){
		# Print names which are not in names.dt and return an error
		cat("f_check_data: the next variables are not in ", dt.name, ":\n")
		print(nms)
		stop("Please, correct your call to SPADE.")
	}
	
	if (!is.numeric(dt[, "id"]))
		stop("f_check_data: variable \"id\" should be of type numeric")
	
	if (sum(round(dt[, "age"], 0) != dt[, "age"]) > 0)
		stop("f_check_data: variable age contains non unit numbers")
	
	sx <- sort(unique(dt[, "sex"]))
	if (length(sx) == 2){
		if (sx[1] != 1 || sx[2] != 2)
			stop("f_check_data: variable \"sex\" should be 1 = men and 2 = women")
	} else	if (length(sx) ==  1)
		if (match(sx, c(1, 2), 0) == 0)
			stop("f_check_data: variable \"sex\" should have",
				"or 1 = men or 2 = women")
	if (sex.label == "women")
		sex.label <- "female"
	else if (sex.label == "men")
		sex.label <- "male"
	if (sex.label == "female")
		sex.label.txt <- "women"
	else if (sex.label == "male")
		sex.label.txt <- "men"
	else if (sex.label == "both")
		sex.label.txt <- "both"
	else stop("sex.label is not correct, options:\n",
			"\"male\"/\"men\",\"female\"/\"women\" or \"both\"")
	
	if (max.age > max(dt[, "age"]))
		stop(paste("f.spade: max.age should be not higher than", max(dt$age)))
	if (min.age < min(dt[, "age"]))
		stop(paste("f.spade: min.age should be at least equal to", min(dt$age)))
	
	if (!is.null(weights.name) & (fun.name == "spade"))
		if ( !is.na(match(weights.name, names(dt), NA)))
			if (round(sum(dt[, weights.name]), 0) != nrow(dt)){
				txt <- paste0(dt.name, "[, \"", weights.name, "\"]")
				cat("\nf_check_data: the survey weights are not normalized")
				cat("\nnormalize the survey weights by e.g. typing")
				cat("\n\n", txt , " <- ", txt, "/mean(", txt,")", sep = "")
				stop("f._check_data")
			}
	
	# Test per column on exactly one value per person per variable
	# since only personal covariables are allowed. 
	# New nms2test, since in old there are also the varNames
	nms2test <- unique(c("age", "sex", covarNames, weights.name))
	# If present eliminate fp1 and cs1
	if (sum(match(c("fp1", "cs1") , nms2test, nomatch = 0)) > 0){
		lst <- match(c("fp1", "cs1") , nms2test, nomatch = 0)
		nms2test <- nms2test[-lst[ lst > 0]]
	}
	
	if (length(covarNames) == 1) {
		if (!is.na(match("age", covarNames, nomatch = NA)))
			nocovariables <- TRUE
		else
			nocovariables <- FALSE
	} else
		nocovariables <- FALSE
	
	res_col <- rep(FALSE, length(nms2test))
	names(res_col) <- nms2test
	# Since $id is needed, a simple apply is not possible
	for (ii in 1:length(nms2test))
		res_col[ii] <- test_unique_values (x = dt, var_name = nms2test[ii])
	
	if (length(unique(res_col)) == 1 & res_col[1]) {
		if (verbose)
			message("f_check_data: passed all tests\n\n")
	} else {
		message("f_check_data: the next columns in the data contain ",
			"different values per individual\n")
		print(names(res_col[!res_col]))
		stop("Correct your call to ", fun.name)
	}
	
	if (fun.name == "spade")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames, covar.names = covarNames, 
				compound.name = compoundName, model.type = model.type, 
				nocovariables = nocovariables, sex.label = sex.label, 
				sex.txt = sex.label.txt,	min.age = min.age, max.age = max.age)
		)
	else if (fun.name == "spade3")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames, y.var.name =  y.var.name1, 
				supp.var.name = test.frml.ia(frml_list$frml.ia.supp),
				covar.names = covarNames, 
				compound.name = compoundName, model.type = model.type, 
				nocovariables = nocovariables, sex.label = sex.label, 
				sex.txt = sex.label.txt,	min.age = min.age, max.age = max.age)
		)
	else if (fun.name == "spade.neverconsumers")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames,	covar.names = covarNames, 
				neveruser.name  =	frml_list$neveruser.name, 
				neveruser.index = frml_list$neveruser.index,
				correct.neverusers = frml_list$correct.neverusers,
				compound.name = compoundName, model.type = model.type, 
				nocovariables = nocovariables, sex.label = sex.label, 
				sex.txt = sex.label.txt,		min.age = min.age, max.age = max.age)
		)
	else if (fun.name == "spade.multiple")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames,	covar.names = covarNames, 
				compound.name = compoundName, model.type = model.type, 
				nocovariables = nocovariables, sex.label = sex.label, 
				sex.txt = sex.label.txt,		min.age = min.age, max.age = max.age)
		) 
	else if (fun.name == "spade.supplement")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames,	covar.names = covarNames, 
				supp.user.name = frml_list$supp.user.name, compound.name = compoundName, 
				model.type = model.type, nocovariables = nocovariables, 
				sex.label = sex.label,	sex.txt = sex.label.txt,		
				min.age = min.age, max.age = max.age)
		)
	else if (fun.name == "spade4")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames,	covar.names = covarNames, 
				compound.name = compoundName, model.type = model.type, 
				nocovariables = nocovariables, sex.label = sex.label, 
				sex.txt = sex.label.txt,		min.age = min.age, max.age = max.age)
		)
	else if (fun.name == "spade.maxfort")
		return(list (fun.name = fun.name, data.name = name.data.orig,	
				yvar.names = yvarNames,	yvar.name.energy = yvar.name.energy, 
				covar.names = covarNames, compound.name = compoundName, 
				model.type = model.type, nocovariables = nocovariables, 
				sex.label = sex.label, sex.txt = sex.label.txt,		
				min.age = min.age, max.age = max.age)
		)
}