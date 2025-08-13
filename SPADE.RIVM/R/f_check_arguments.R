#' Checks the function specific arguments in the spade 'end' functions
#' 
#' @description
#' Checks the \emph{function specific arguments} in the following
#' SPADE functions\cr
#' \code{
#' \tabular{lll}{
#'  f.spade                 \tab f.spade.multiple \tab f.spade.bootstrap \cr
#'  f.spade.neverconsumers  \tab f.spade4         \tab f.spade.subgroups \cr
#'  f.spade.supplement      \tab f.spade.maxfort  \tab f.spade.subgroups.bootstrap \cr
#'  f.spade3   
#' }
#' }
#' 
#' @param fun.name is a string with the fun.name of the function call, 
#'                 i.e. \code{"spade"} / \code{"spade3"} / \code{"spade4"}.
#' @param ... the \emph{function specific} arguments of the functions mentioned 
#'            above..
#' 
#' @details 
#' This function checks the \code{specific arguments} of the functions
#' indicated above, in order to give clear feedback to the user in case of  
#' errors in the use of the arguments. The results are also used to construct
#' \code{spade_INFO}, which is used in the INFO sheet made by
#' \code{f.write.excel}. 
#' 
#' Non-specific function arguments are arguments common to all functions, 
#' like \code{data}, \code{min.age}, \code{max.age}.
#'
#' Side effect: the function explains the error and stops in the following
#' three cases 
#' 
#' (1) If one the mandatory arguments is missing, e.g. \code{seed}.\cr
#' 
#' (2) If an argument is not allowed in the function call. Then this argument
#'     is mentioned.\cr
#' 
#' (3)  If \code{compound.name} is missing in call to \code{f.spade4}.\cr 
#'  
#' @return
#' A list of the checked, function specific arguments and its values. 
#'  
#' @examples 
#' \strong{=== \code{f.spade}}
#' f_check_arguments("spade", frml.ia = folate ~ fp(age), frml.if = "no.if")
#' \strong{returns:}
#' 
#' $frml.ia
#' folate ~ fp(age)
#' 
#' $frml.if
#' [1] "no.if"
#' 
#' f_check_arguments("spade", frml.ia = potato ~ fp(age), frml.if = potato ~cs(age))
#' \strong{returns:}
#' 
#' $frml.ia
#' potato ~ fp(age)
#' 
#' $frml.if
#' potato ~ cs(age)
#' 
#' \strong{=== \code{f.spade.neverconsumers}}
#' f_check_arguments("spade.neverconsumers",
#'  frml.ia = alcohol ~ fp(age), frml.if = alcohol ~ cs(age), 
#'  neveruser.name = "use_alc", neveruser.index = 0, 
#'  correct.neverusers = 1)
#' \strong{returns:}
#' 
#' $frml.ia
#' alcohol ~ fp(age)
#' 
#' $frml.if
#' alcohol ~ cs(age)
#' 
#' $neveruser.name
#' [1] "use_alc"
#' 
#' $neveruser.index
#' [1] 0
#' 
#' $correct.neverusers
#' [1] 1


f_check_arguments <- function (fun.name, ...){
	#----------------------------------------------------------------------------
	# Check specific arguments for FUN, which should be specified in DOT DOT DOT
	#----------------------------------------------------------------------------
	param_list <- list(...)
	if (match("frml", substring(names(param_list), 1, 4), nomatch = 0) == 0)
		param_list <- unlist(param_list)

	if (fun.name == "spade") 
		dot_names <- c("frml.ia","frml.if")
	# f.spade3
	else if (fun.name == "spade3")
		dot_names <- c("frml.ia.nonsu","frml.if.nonsu","frml.ia.su","frml.if.su",
			"frml.ia.supp", "frml.if.supp", "supp.user.name", "only.users.ok")
	# f.spade.neverconsumers
	else if (fun.name == "spade.neverconsumers")
		dot_names <- c("frml.ia", "frml.if", "neveruser.name", "neveruser.index",
			"correct.neverusers")
	# f.spade.supplement
	else if (fun.name == "spade.supplement")
		dot_names <- c("frml.ia.supp", "frml.if.supp", "supp.user.name") 
	# f.spade.multiple
	else 	if (fun.name == "spade.multiple" || fun.name == "f.spade.multiple" )
		dot_names <- c("frml.ia", "frml.if", "compound.name") 
	
	#
	# Construct first all non-common arguments for f.spade4, since not all
	# formulas are mandatory
	#
	if (fun.name == "spade4" || fun.name == "spade.maxfort"){
		nms.param.list <- names(param_list)
		if (fun.name == "spade4"){
			check.args <- "compound.name"
			# extra complication for f.spade4
			if (length(grep("extra.output.tables", nms.param.list)) == 0){
				extra.output.tables <- param_list[["extra.output.tables"]] <- NULL
				nms.param.list <- names(param_list)
			}
			# Since it is possible that there is no multi part, 
			# frml.ia.multi, frml.ia.multi should be on position 1 resp. 2
			# extra.output.tables should be the last one
			# see lines 140-156
			new_Plist <- list(frml.ia.multi = NULL, frml.if.multi = NULL, 
				frml.ia.never = NULL, frml.if.never = NULL, neveruser.name = NULL, 
				neveruser.index = NULL,	correct.neverusers = 0,
				frml.ia.supp = NULL, frml.if.supp = NULL, supp.user.name = NULL, 
				only.supp.users.ok = NULL, compound.name = NULL, extra.output.tables = NULL)
		} else if (fun.name == "spade.maxfort") {
			check.args <- c("compound.name", "frml.ia.energy", "UL.name", "MaxFortLevel",
				"MaxDosaSupp.name", "fraction.energy")
			# Define all function (f.spade.maxfort) specific arguments here 
			new_Plist <- list(frml.ia.multi = NULL, frml.if.multi = NULL, 
				frml.ia.energy = NULL,
				frml.ia.never = NULL, frml.if.never = NULL, neveruser.name = NULL, 
				neveruser.index = NULL,	correct.neverusers = 0, 
				frml.ia.supp = NULL, frml.if.supp = NULL, supp.user.name = NULL, 
				only.supp.users.ok = NULL, 
				UL.name = NULL,	MaxFortLevel = NULL, MaxDosaSupp.name = NULL, 
				fraction.energy = NULL, compound.name = NULL)
		}
		
		for (argname in check.args)
			if (is.na(match(argname, nms.param.list, nomatch = NA)))
				stop(paste("Argument", argname, "is missing in function call"))
		
		dot_names <- names(new_Plist)
		# First two and last are special, since these can be lists of 
		# multiple formula's as well as only one formula or can be not present at all
		special_checks <- c(1:2)
		if (fun.name == "spade4") # extra check in this case for extra.output.tables
			special_checks <- c(special_checks, length(new_Plist))
		
		for (ii in special_checks) {
			ndx <- grep(dot_names[ii], nms.param.list)
			n.ndx <- length(ndx)
			if (n.ndx > 0){
				if (n.ndx == 1){
					if (!is.null(param_list[[ ndx ]]))
						new_Plist[[ii]] <- unlist(param_list[[ ndx ]], use.names = FALSE)
				} else {
					new_Plist[[ii]] <- list()
					for (jj in 1:n.ndx)
						new_Plist[[ii]][[jj]] <- unlist(param_list[[ ndx[jj] ]], 
							use.names = FALSE)
				}
			}
		}
	
		normal_checks <- 3:length(dot_names)
		if (fun.name == "spade4")
			normal_checks <- normal_checks[-length(normal_checks)]
		for (ii in normal_checks){
			ndx <- grep(dot_names[ii], nms.param.list)
			if (length(ndx) > 0)
				if (!is.null(param_list[[ ndx ]]))
					new_Plist[[ dot_names[ii] ]] <- 
						unlist(param_list[[ndx]], use.names = FALSE)
		}
		param_list <- new_Plist
	}
	
#
# Check the arguments for f.spade / f.spade3 / f.spade4 / f.spade.maxfort
#
	nms.param <- names(param_list)
	for (nm in dot_names){
		if (is.na(match(nm, 	nms.param, nomatch = NA)))
			stop(paste("Argument", nm, "is missing in function call for", fun.name))
	}
	
	diff.arguments <- setdiff(nms.param, dot_names)
	if (length(diff.arguments) > 0){
		if (match("groups.frml", diff.arguments, nomatch = 0) > 0)
			diff.arguments <- diff.arguments[diff.arguments != "groups.frml"]
		if (length(diff.arguments) > 0){
			cat("\nThe next arguments are not allowed\n")
			print(diff.arguments)
			stop("Remove the above argument(s) from your call")
		}
	}
	return(param_list)
}