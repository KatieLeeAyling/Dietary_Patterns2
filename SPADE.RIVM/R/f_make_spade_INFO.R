#' Makes a character data frame of the function call for the SPADE Excel sheet
#' INFO
#' 
#' @param fun.name the name of the function \code{WITHOUT "f."}
#' @param main.fun.name he name of the main function \code{WITH "f."}
#' @param frml_list output list of the formulas from \code{f_check_arguments}
#' @param info_list list with function call info from \code{f_check_data}
#' @param todo_list a list with the arguments of the SPADE functions which
#'                  are in common
#' @param ... posibility to define also other arguments
#'
#' @details 
#' This function returns a data frame of the function call, needed
#' to write the INFO page in de final Excel sheet of the SPADE output
#' including when the function started. The end time of the function is
#' added when the INFO sheet is written.
#' The todo_list gives freedom to select the arguments needed for the
#' specific function and with \code{...} extra arguments can be added
#' 
#' NOTE: ONLY for f.spade the argument backtrans.nr is save in spade_INFO
#'       since for all other versions backtrans.nr = 2 is needed. 
#' 
#' This function is used in the following SPADE functions \code{f.spade/3/4}, 
#' \code{f.spade.neverconsumers}, \code{f.spade.supplement}, 
#' \code{f.spade.multiple}, \code{f.spade.bootstrap}, \code{f.spade.subgroups},
#' 
#' @return a data frame with the INFO on the function call including the 
#'         start time of the funcion.
#' 
#' @examples 
#' === f.spade
#' spade_INFO <<- f_make_spade_INFO("spade", main.fun.name = "f.spade", 
#'			frml_list = frml_list,
#'			info_list = info_list, 
#'			todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
#'				weights.name = weights.name.original,	dt.pop.name = dt.pop.name, 
#'				EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names),
#'			# now follow extra arguments for ... in the call
#'			backtrans.nr = backtrans.nr, bootstrap.ok = bootstrap.ok, n.boot = NULL,
#'			n.ppa = n.ppa, seed = seed)
#' 
#' @export
f_make_spade_INFO <- function(fun.name, main.fun.name = NULL,
	frml_list, info_list, todo_list, ...){
	param_list <- list(...)
	###########################################################################
	# Internal function cbind_one
	# this function is an alternative for cbind, and makes from a list
	# item which is a vector one data.frame item with seperator "/"
	# [[yvar]] = c("foleq","s_foleq) becomes yvar = "foleq / s_foleq"
	# 
	cbind_one_element <- function (...) {
		x   <- list(...)[[1]]
		n_x <- length(x)
		x_names <- names(x)
		for (ii in 1 : n_x){
			if (length(x[[ii]]) > 1)
				x[[ii]] <- paste(as.character(x[[ii]]), collapse = " / ")
			else
				x[[ii]] <- as.character(x[[ii]])
		}
		# Return the data frame
		return(do.call(cbind, x))
	}
	#
	###########################################################################
	#
	# Do the todo_list: 
	# - make of weights.name and dt.pop.name usefull answers in INFO
 #   with survey.weights.txt and pop.txt
	# - change vectors into strings age.classes / prb into resp
	#   age.classes.txt and                
	#
	if (is.null(todo_list$weights.name))
		survey.weights.txt <- "no survey weights used"
	else if (todo_list$weights.name == "NULL")
		survey.weights.txt <- "no survey weights used"
	else
		survey.weights.txt <- todo_list$weights.name
	
	if (!is.null(todo_list$dt.pop.name)) {
		pop.txt <- todo_list$dt.pop.name
	} else 
		pop.txt <- "no population data used"

	ageCL <- todo_list$age.classes
	if (is.null(ageCL)) {
		age.classes.txt <- "all ages separately"
	} else {
		age.classes.txt <- paste(paste0("(", ageCL[1: (length(ageCL) -	1) ], ",", 
				ageCL[-1], "]"), collapse = "/")
	}
	
	if (main.fun.name == "f.spade.subgroups" || main.fun.name == "spade.subgroups"){
#		if (unique(data[, todo_list$weights.name])  == 1 & 
#			!is.null(todo_list$dt.pop.name))
		pop.txt <- todo_list$dt.pop.name

		function.txt <- paste("f.", fun.name, "used by", main.fun.name)
		dri.dt <- data.frame(EAR.men = " ", AI.men = " ", UL.men = " ",
			EAR.women = " ", AI.women = " ", UL.women = " ") 
		nms <- names(dri.dt)
		for (ii in 1:length(dri.dt))
			if (!is.null(todo_list[[ nms[ii] ]])) 
				dri.dt[[ nms[ii] ]] <- paste(todo_list[[ nms[ii] ]], collapse = " // ")
	} else {
		# Next if statement is for f.spade / f.spade3 / f.spade4
		function.txt <- paste0("f.", fun.name)
		dri.dt <- data.frame(EAR.names = " ", AI.names = " ", UL.names = " ") 
		nms <- names(dri.dt)
		for (ii in 1:length(dri.dt))
			if (!is.null(todo_list[[ nms[ii] ]])) 
				dri.dt[[ nms[ii] ]] <- paste(todo_list[[ nms[ii] ]], collapse = " // ")
	}
	
	if (main.fun.name != "f.spade.multiple"){
		function.txt <- paste0("f.", fun.name)
		dri.dt <- data.frame(EAR.names = " ", AI.names = " ", UL.names = " ") 
		nms <- names(dri.dt)
		for (ii in 1:3)
			if (!is.null(todo_list[[ nms[ii] ]])) 
				dri.dt[[ nms[ii] ]] <- paste(todo_list[[ nms[ii] ]], collapse = " // ")
	} 
	
	tmp.dt <- data.frame (
		SPADE.RIVM = paste(gsub("\\.", "_", packageVersion("SPADE.RIVM")),
			"     /     packaged: ", packageDate("SPADE.RIVM")),
		SPADE.function = function.txt,
		f_fun_formula(fun.name, frml_list)
	)
	
	if (!is.null(frml_list[["frml.ia.never"]])){
		if (!is.na(match("neveruser.index", names(todo_list))))
			tmp.dt <- data.frame(tmp.dt, 
				neveruser.index = todo_list[["neveruser.index"]])
		if (!is.na(match("correct.neverusers", names(todo_list))))
			tmp.dt <- data.frame(tmp.dt, 
				correct.neverusers = todo_list[["correct.neverusers"]]
			)
	}

	tmp.dt <- data.frame(tmp.dt, 
		data     = info_list$data.name,
		compound = info_list$compound.name,
		min.age  = info_list$min.age,
		max.age  = info_list$max.age,
		gender   = info_list$sex.txt,
		seed     = todo_list$seed,
		survey.weights = survey.weights.txt,
		age.classes = age.classes.txt,
		percentiles = paste(100 * todo_list$percentiles, collapse = ","), 
		population.data = pop.txt, 
		cbind_one_element( c(param_list, info_list) ), # internal function, see above
		SPADE.folder = basename(SPADE.OUTPUT.PATH),
		folder.path = 
			if (dirname(SPADE.OUTPUT.PATH) == ".") 
				getwd() 
			else dirname(SPADE.OUTPUT.PATH), 
		stringsAsFactors = FALSE
	)
	
	tmp.dt <- cbind(tmp.dt, dri.dt)
	
	spade_INFO <- 
		cbind(tmp.dt, data.frame(Start_time = date(), stringsAsFactors = FALSE))
	
	return(spade_INFO)
}


