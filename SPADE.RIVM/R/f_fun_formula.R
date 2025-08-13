#' Makes a data.frame with formulas for the user defined model
#' 
#' @param FUN function without quotes, allowed f.spade, f.spade3, f.spade4
#' @param ... parameters for FUN
#'
#' @details
#' This function gives in a character data frame the user defined formulas 
#' ans is used in th SPADE functions \code{f_make_spade_INFO}
#' and \code{f.spade.subgroups}.
#' 
#' @return data.frame with the mandatory formula's for FUN
#' @examples 
#' function call

f_fun_formula <- function (fun.name, param_list){
	#-----------------------------------------------------------------------
	# f_fun_formula
	#---------------------
	# help function for f.spade.subgroups and f.spade.subgroups.bootstrap
	#      produces data.frame for the Info sheet in Excel
	#-----------------------------------------------------------------------
	# the next tric allows to 
	# - use the arguments of f.spade, f.spade3, f.spade4 
	# - or to use the parameter list of f.spade.bootstrap of f.spade.subgroups 
	
	if (fun.name == "spade" || fun.name == "spade.neverconsumers"){
		#
		# f.spade(.neverconsumers) formulas for printing in Excel;
		#
		formula.df <- data.frame(
			formula.ia = as.character(c(param_list$frml.ia)),
			formula.if = as.character(c(param_list$frml.if)),	
			stringsAsFactors = FALSE)	
	} else if (fun.name == "spade.supplement"){
		#
		# f.spade.supplement formulas  for printing in Excel and Logbook...txt;
		#
		formula.df <- data.frame(
			formula.ia.supp  = as.character(c(param_list$frml.ia.supp)),
			formula.if.supp  = as.character(c(param_list$frml.if.supp)),
			supp.user.name = param_list$supp.user.name,
			stringsAsFactors = FALSE)
	} else if (fun.name == "spade3"){
		#
		# f.spade3 formulas  for printing in Excel and Logbook...txt;
		#
		formula.df <- data.frame(
			formula.ia.nonsu = as.character(c(param_list$frml.ia.nonsu)),
			formula.if.nonsu = as.character(c(param_list$frml.if.nonsu)),
			formula.ia.su    = as.character(c(param_list$frml.ia.su)),
			formula.if.su    = as.character(c(param_list$frml.if.su)),
			formula.ia.supp  = as.character(c(param_list$frml.ia.supp)),
			formula.if.supp  = as.character(c(param_list$frml.if.supp)),
			supp.user.name = param_list$supp.user.name,
			stringsAsFactors = FALSE)
	} else if (fun.name == "spade4" || fun.name == "spade.maxfort"){

		formula.df <- NULL
		# spade4 part 1 =  multipart
		if (!is.null(param_list$frml.ia.multi)){
			formula.df$formula.ia.multi <- 
				paste(unlist(param_list$frml.ia.multi), collapse = "  //  ")
			formula.df$formula.if.multi <- 
				paste(unlist(param_list$frml.if.multi), collapse = "  //  ")
		} else
			formula.df$formula.ia.multi <- formula.df$formula.if.multi <- NULL
		# spade4 part 2 = neverconsumers
		if (!is.null(param_list$frml.ia.never)){
			formula.df$formula.ia.never   <- as.character(c(param_list$frml.ia.never))
			formula.df$formula.if.never   <- as.character(c(param_list$frml.if.never))
			formula.df$neveruser.name     <- param_list$neveruser.name
			formula.df$neveruser.index    <- param_list$neveruser.index
			formula.df$correct.neveruser  <- param_list$correct.neveruser
		}	else {
			formula.df$formula.ia.never   <- formula.df$formula.if.never <- NULL
			formula.df$neveruser.name     <- formula.df$neveruser.index <- NULL
			formula.df$correct.neverusers <- NULL
		}
		# spade4 part 3 = supplement
		if (!is.null(param_list$frml.ia.supp)){
			formula.df$formula.ia.supp <- as.character(c(param_list$frml.ia.supp))
			formula.df$formula.if.supp <- as.character(c(param_list$frml.if.supp))
			formula.df$supp.user.name  <- param_list$supp.user.name
			formula.df$only.supp.users.ok  <- param_list$only.supp.users.ok
		} else {
			formula.df$formula.ia.supp <- formula.df$formula.if.supp <- NULL
			formula.df$supp.user.name <- NULL
		}
	} else if (fun.name == "spade.multiple"){
		formula.df <- NULL
		formula.df$formula.ia <- 
			paste(unlist(param_list$frml.ia), collapse = "  //  ")
		formula.df$formula.if <- 
			paste(unlist(param_list$frml.if), collapse = "  //  ")
	} 
	# Extra for f.spade.maxfort. w.r.t f.spade4
	if (fun.name == "spade.maxfort"){
		formula.df <- cbind(formula.df, # part of f.spade4
			data.frame(
				formula.ia.energy    = as.character(c(param_list$frml.ia.energy)),
				UL.name              = param_list$UL.name,
				MaxFortLevel         = param_list$MaxFortLevel,
				MaxDosaSupp.name     = param_list$MaxDosaSupp.name,
				fraction.energy      = paste(param_list$fraction.energy, collapse = " // "),
				compound.name        = param_list$compound.name
			)
		)
	}
	
	if (!is.na(match("groups.frml", names(param_list), nomatch = NA))){
		formula.df <- cbind(formula.df, 
			data.frame(groups.formula = as.character(c(param_list$groups.frml))))
		formula.df [is.na(formula.df == "string")] <- " "
	}
	
	return(formula.df)
}