#' Writes a list of data frames to one Excel file with list names for sheet names
#' 
#' @param x, one data frame or a list of data frames or a list of lists of
#'           data frmaes to be written as an Excel workbook
#'           the list (of lists) should be named, and the following names are 
#'           allowed: HI, freq, amnt, LB, UB, LBsd and UBsd
#' @param path.name a string with the pathname, this may be the absolute name 
#'                  or the name relative relative to workdirectory
#' @param file.name is the name of the Excel output file, without .xlsx is allowed
#' @param INFO is a list, made at the beginning of the main function, which
#'             contains all initial information about the analysis 
#' @param list.of.lists boolean, default = FALSE, then a data frame or a
#'                      simple list of data frames is allowed.
#'                      This argument is only set TRUE in f.spade.bootstrap
#'                      since e.g. in f.spade3 7 lists with each a list of
#'                      HI, LB and UB are produced
#' @details this function uses package 'openxlsx'. In this function the 
#' explanation of the sheet names is given on the INFO page as a legend.
#' This function is used in f.spade.backtrans, f.spade.backtrans2,
#' f.spade.bootstrap, f.spade.multiple, f.spade.neverconsumers, 
#' f.spade.supplement, f.spade3, f.spade4
#'
#' @return The SPADE output file in Excel format
#' @examples 
#' call in f.spade : by both f.spade.backtrans as f.spade.backtrans2
#' @export
f.write.xlsx <- function (x, path.name = NULL, file.name, INFO = spade_INFO,
	list.of.lists = FALSE){
	
	#
	# attention: all elements of spade_INFO are strings (not boolean or numeric)
	#
	# Attention: since all output tables are made as a data frame, there is a
	#            problem with a data frame of one row, since this is a named
	#            vector. Extra programming is needed to distinguish these two
	#            cases. This can be avoided by using named arrays, since an
	#            array of 1 x n.prob is still an array
	#
	if (substring(file.name, nchar(file.name)-4) != ".xlsx")
		file.name <- paste0(file.name, ".xlsx")
	
	if (is.na(match("bootstrap.ok", names(INFO)))) {
		tmp <- INFO$fun.name
		if (length(grep("bootstrap", INFO$fun.name)) == 1)
			INFO$bootstrap.ok <- TRUE
		else
			INFO$bootstrap.ok <- FALSE
	}
	
	if (INFO$bootstrap.ok){ # Next line checks if bootstrap gave n.boot results 
		if ( match("boot.se", names(x), nomatch = 0) > 0) {
			bootstrap.txt <- 
				paste("with", as.numeric(INFO$n.boot), "bootstrap replicates")
		} else
			bootstrap.txt <- 
				paste("with only a few, ", as.numeric(INFO$n.boot), "bootstrap replicates")
	} else
		bootstrap.txt <- NULL
	
	seed.txt <- INFO$seed
	model.df <- cbind(data.frame(MODEL_FORMULAS = " "), 
		INFO[, substring(names(INFO),1,7) == "formula"])
	#--------------------------------------------------------------
	# INFO for f.spade                                     f.spade
	#--------------------------------------------------------------
	if (INFO$fun.name == "spade"){
		if (as.numeric(INFO$backtrans.nr) == 1){
			if (INFO$formula.if == "no.if") {
				bt <- "Exact" # bt = backtransformation
				seed.txt <- paste(INFO$seed, " (not used)")
			} else {
				bt <-paste("Monte Carlo simulation with", INFO$n.ppa, "persons per age")
			}
		} else if (as.numeric(INFO$backtrans.nr) >= 2){
			bt <- paste0("Pseudo sampling: ", INFO$n.ppa, " \'pseudo persons\' ",
				"per person (backtrans.nr = ", INFO$backtrans.nr, 	" / n.ppa = ", 
				INFO$n.ppa, ")")
		} 
	}	else if (INFO$fun.name == "spade3"){
		#--------------------------------------------------------------
		# INFO for f.spade3                                   f.spade3
		#--------------------------------------------------------------
		bt <- paste0("Pseudo sampling: ", INFO$n.ppa, " \'pseudo persons\' ",
			"per person (n.ppa = ", INFO$n.ppa, ")")
		model.df <- data.frame(model.df, 
			data.frame(user_never_users_in = INFO[, "supp.user.name"]))
	} else if (INFO$fun.name == "spade4"){
		#--------------------------------------------------------------
		# INFO for f.spade4                                   f.spade4
		#--------------------------------------------------------------
		bt <- paste0("Pseudo sampling: ", INFO$n.ppa, " \'pseudo persons\' ",
			"per person (n.ppa = ", INFO$n.ppa, ")")
		if (!is.na(match("formula.ia.never", names(model.df))))
			model.df <- data.frame(model.df, 
				data.frame(neveruser.name = INFO[, "neveruser.name"],
					neveruser.index = INFO[, "neveruser.index"],
					correct.neverusers = 
						ifelse(INFO[, "correct.neverusers"] == "1", "yes", "no")))
		if (!is.na(match("formula.ia.supp",  names(model.df))))
			model.df <- data.frame(model.df, 
				data.frame(supp_user.name = INFO[, "supp.user.name"]))
	} else if (INFO$fun.name == "spade.neverconsumers"){
		#--------------------------------------------------------------
		# INFO for f.spade.neverconsumers       f.spade.neverconsumers
		#--------------------------------------------------------------
		bt <- paste("Pseudo sampling:", INFO$n.ppa, "\'pseudo persons\' per person")
		model.df <- data.frame(model.df, 
			data.frame(neverusers_in_column = INFO[, "neveruser.name"], 
				neverusers_index = INFO[, "neveruser.index"]))
	} else if ((INFO$fun.name == "spade.maxfort")){
		#--------------------------------------------------------------
		# INFO for f.spade.maxfort                     f.spade.maxfort
		#--------------------------------------------------------------
		bt <- paste("Pseudo sampling:", INFO$n.ppa, "\'pseudo persons\' per person")
		no_columns <- grep("multi", names(model.df))
		model.df <- model.df[, -no_columns]
		model.df <- data.frame(model.df, 
			data.frame(factor.E = INFO$factor.E, MaxFortLevel = INFO$MaxFortLevel, 
				compound.name = INFO$compound))
		INFO[, c("EAR.names", "AI.names", "UL.names")] <- 
			rep("  -  not possible in f.spade.maxfort", 3)
	} else if ((INFO$fun.name == "spade.multiple")){
		#--------------------------------------------------------------
		# INFO for f.spade.multiple   (when f.spade.multiple is used directly)
		#--------------------------------------------------------------
		bt <- paste("Pseudo sampling:", INFO$n.ppa, "\'pseudo persons\' per person")
	}  else if ((INFO$fun.name == "spade.supplement")){
		#--------------------------------------------------------------
		# INFO for f.spade.supplement               f.spade.supplement
		#--------------------------------------------------------------
		bt <- paste("Pseudo sampling:", INFO$n.ppa, "\'pseudo persons\' per person")
		model.df <- data.frame(model.df, 
			data.frame(suppl_user_indicator_column = INFO[, "supp.user.name"]))
	} 
	
	INFO[, "age.classes"] <- gsub("/", ", ", INFO[, "age.classes"])
	
	#
	# Making of the final info data frame
	#
 
	info.df <- cbind(
		data.frame(FUNCTION_INFO = " ", SPADE.RIVM = INFO[, "SPADE.RIVM"],
			SPADE.function = paste(INFO[, "SPADE.function"], bootstrap.txt),
			backtransformation = bt, seed = seed.txt), 
		model.df,
		data.frame(MODEL_DATA = " "), 
		INFO[, c("data", "compound", "gender", "min.age", "max.age",	
				"survey.weights", "population.data")], 
		data.frame(REPORT_DATA = " "),
		INFO[, c("age.classes", "percentiles", "EAR.names", "AI.names","UL.names")], 
		data.frame(OUTPUT = " ", SPADE.folder = INFO$SPADE.folder,
			path_to_folder = INFO$folder.path,
			Start_time = INFO$Start_time))
	
	#--------------------------------------------------------------
	# Make legenda of sheet names dedicated to each SPADE function
	#--------------------------------------------------------------
	
	HI.txt     <- "Habitual intake distribution"
	freq.txt   <- "Frequency distribution (2-part model)"
	amount.txt <- "Amount distribution (2-part model)"
	
	# f.spade 1-part en 2 part model
	legenda.start <- data.frame (Sheet_names = c("Info", "- - -"), 
		Content = c("This sheet with info about the analysis", " "))
	
	legenda.end <- data.frame (Sheet_names = c("- - -", "sessionInfo"), Content = 
			c(" ", "Info on R session with  version numbers of R and the packages"))
	
	if ( !as.logical(INFO$bootstrap.ok) ){
		if (INFO$SPADE.function == "f.spade"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade
			#--------------------------------------------------------------
			if (INFO$formula.if == "no.if")
				legenda <- data.frame ( Sheet_names = "HI", Content = c(HI.txt))
			else
				legenda <- data.frame (Sheet_names = c("HI", "frequency", "amount"),
					Content = c(HI.txt, freq.txt, amount.txt)) 
		} else if (INFO$SPADE.function == "f.spade.neverconsumers"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade.neverconsumers
			#--------------------------------------------------------------
			if (INFO$formula.if == "no.if")
				legenda <- data.frame ( 
					Sheet_names = c("HI", "HI_users_only"), 
					Content =	c(HI.txt, "Habitual intakes distribution for only users"))
			else
				legenda <- data.frame (
					Sheet_names = c("HI", "HI_users_only", "HI_users_only_freq", 
						"HI_users_only_amount"), Content = c(HI.txt, 
						"Habitual intake distribution for only users",
						"Frequency distribution (2-part model) for only users", 
						"Amount distribution (2-part model) for only users")) 
		} else if (INFO$SPADE.function == "f.spade.multiple"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade.multiple
			#--------------------------------------------------------------
			##	if (INFO$formula.if == "no.if")
			legenda <- data.frame ( 
				Sheet_names = c("Total__HI", "compound__HI"), Content =	c( 
					"Habitual intakes distribution of sum of HI over all compounds", 
					"Habitual intakes distribution for separate compound"))
			##					else 
			##						legenda <- data.frame (
			##							Sheet_names = c("Total__HI", "HI_users_only", "frequency_users_only", 
			##							"amount_users_only"), Content = c(HI.txt, 
			##								"Habitual intake distribution for only users",
			##							"Frequency distribution (2-part model) for only users",
			##							"Amount distribution (2-part model with regression tree) for only users")) 
		} else if (INFO$SPADE.function == "f.spade.supplement"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade.supplement
			#--------------------------------------------------------------
			if (INFO$formula.if == "no.if")
				legenda <- data.frame ( 
					Sheet_names = c("HI", "HI_users_only"), Content =	c(HI.txt, 
						"Habitual intakes distribution for only users"))
			else 
				legenda <- data.frame (
					Sheet_names = c("HI", "HI_users_only", "frequency_users_only", 
						"amount_users_only"), Content = c(HI.txt, 
						"Habitual intake distribution for only users",
						"Frequency distribution (2-part model) for only users",
						"Amount distribution (2-part model with regression tree) for only users")) 
		} else if (INFO$SPADE.function == "f.spade3"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade3 (only HI no amounts and frequencies)
			#--------------------------------------------------------------
			legenda <- data.frame ( 
				Sheet_names = c("HItotALL", "HItotUser", "HIfdALL", "HIfdNonU", "HIfdUser", 
					"HIsupALL","HIsupUser"), Content =	c(
					"Habitual intakes distribution from food and suppl. (whole sample)",
					"Habitual intakes distribution from food and suppl. (supplement-users)",
					"Habitual intakes distribution from food (whole sample)",
					"Habitual intakes distribution from food (non-supplement-users)",
					"Habitual intakes distribution from food (supplement-users)",
					"Habitual intakes distribution from supplements (whole sample)",
					"Habitual intakes distribution from supplements (supplement-users)"))
		} else if (INFO$SPADE.function == "f.spade4"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade4 (only HI no amounts and frequencies)
			#--------------------------------------------------------------
			if (substring(names(x), 1, 2)[1] == "HI"){
				legenda <- data.frame ( 
					Sheet_names = c("HI", "HI_compound.name", "HI_combined_names"), 
					Content =	c(paste("Habitual intakes distribution after first shrink,",
							"then add approach for all compounds"),
						"Habitual intakes distribution for each compound.name",
						"Sum of compounds, set by argument extra.output.tables, if any."))
				if (!is.na(match("ADD_SHRINK", names(x))))
					legenda <- rbind(legenda, c("ADD_SHRINK", 
							"Habitual intake distribution of first ADD then SHRINK approach"))
			}  else
				legenda <- data.frame ( 
					Sheet_names = "HI", Content =	"Habitual intakes distribution")
		} else if (INFO$fun.name == "spade.maxfort"){
			#--------------------------------------------------------------
			# LEGENDA for f.spade.maxfort
			#--------------------------------------------------------------
			legenda <- data.frame (
				Sheet_names = 
					c("maxSupplement", paste0("HI_", INFO$compound.name), "HI_Energy"),
				Content =
					c(paste("Max supplement space", INFO$compound,	
							"(negative values == no free space)"),
						paste("Total HI for", INFO$compound.name), "HI for Energy"))
		}
	} else {
		#-----------------------------------------------------
		# Start descriptions for >>> f.spade.bootstrap  <<<
		#-----------------------------------------------------
		if (INFO$SPADE.function == "f.spade") {
			#--------------------------------------------------------------
			# LEGENDA for f.spade.bootstrap / f.spade
			#--------------------------------------------------------------
			# f.spade.bootstrap for f.spade (only HI no amounts and frequnecies)
			# f.spade.bootstrap call f.write.xlsx 2 times for the 2 files with results
			#
			if (match("HI", names(x), nomatch = 0) > 0)
				legenda <- data.frame ( 
					Sheet_names = c("HI", "LB", "UB"), Content =	c(HI.txt, 
						"Habitual intakes distribution for Lower Bound",
						"Habitual intakes distribution for Upper Bound"))
			else 
				legenda <- data.frame ( 
					Sheet_names = c("mean_boot", "boot_sd", "bias", "rel_bias"), Content =	c(
						"Habitual intakes distribution of mean of the bootstrap samples",
						"Habitual intakes distribution of st. dev.  of the bootstrap samples",
						"Habitual intakes distribution of bias of the bootstrap samples",
						"Habitual intakes distribution of relative bias (as percentage)"))
		} else if (INFO$SPADE.function == "f.spade3") {
			#--------------------------------------------------------------
			# LEGENDA for f.spade.bootstrsp / f.spade3
			#--------------------------------------------------------------
			if (names(x[[1]])[1] == "HI")
				# Legenda for HI - LB - UB
				legenda <- data.frame ( 
					Sheet_names = c("---", "HItotALL", "HItotUser","HIfdALL", "HIfdNonU", 
						"HIfdUser", "HIsupALL", "HIsupUser", "---", "", "_LB", "_UB"), 
					Content =	c("- - - First part of the name - - -",
						"Habitual intakes distribution from food and suppl. (whole sample)",
						"Habitual intakes distribution from food and suppl. (supplement-users)",
						"Habitual intakes distribution from food (whole sample)",
						"Habitual intakes distribution from food (non-supplement-users)",
						"Habitual intakes distribution from food (supplement-users)",
						"Habitual intakes distribution from supplements (whole sample)",
						"Habitual intakes distribution from supplements (supplement-users)",
						"- - - Second part of the name - - -",
						"Original output table of ... (one of the names above)", 
						"... Bootstrap Lower Bound of HI distribution for ...",
						"... Bootstrap Upper Bound of HI distribution for ..."))
			else 
				# Legenda for the logbook sheets
				legenda <- data.frame ( 
					Sheet_names = c("---", "HItotALL", "HItotUser","HIfdALL", "HIfdNonU", 
						"HIfdUser", "HIsupALL", "HIsupUser", 
						"---", "mean_boot", "boot_sd", "bias", "rel_bias"), 
					Content =	c("- - - First part of the name - - -",
						"Habitual intakes distribution from food and suppl. (whole sample)",
						"Habitual intakes distribution from food and suppl. (supplement-users)",
						"Habitual intakes distribution from food (whole sample)",
						"Habitual intakes distribution from food (non-supplement-users)",
						"Habitual intakes distribution from food (supplement-users)",
						"Habitual intakes distribution from supplements (whole sample)",
						"Habitual intakes distribution from supplements (supplement-users)",
						"- - - Second part of the name - - -",
						"... bootstrap mean of HI distribution table for ...",
						"... bootstrap st. dev. of HI distribution table for ...",
						"... bootstrap bias of HI distribution table for ...",
						"... bootstrap relative bias (%) of HI distr.table for ..."))
		} else if (INFO$SPADE.function == "f.spade4") {
			#--------------------------------------------------------------
			# LEGENDA for f.spade.bootstrap / f.spade4
			#--------------------------------------------------------------
			if (!inherits(x, "list") || (inherits(x, "list") & !inherits(x[[1]], "list")))
				first.table.name <- names(x)[1]
			else 
				first.table.name <- names(x[[1]])[1]
			if (first.table.name  == "HI")
				legenda <- data.frame ( 
					Sheet_names = c("---", "HI", "HI_variable_name",  "---",
						"HI-name", "_LB", "_UB"), 
					Content =	c("- - - First part of the name - - -",
						"Habitual total intakes distribution (HI) from shrink-then-add",
						"HI distributions of each food source in frml.ia....",
						"- - - Second part of the name - - -",
						"Original output table of ... (one of the names above)", 
						"... Bootstrap Lower Bound of HI distribution for ...",
						"... Bootstrap Upper Bound of HI distribution for ..."))
			else 
				legenda <- data.frame ( 
					Sheet_names = c("---", "HI", "HI_variable_name",  "---",
						"mean_boot", "boot_sd", "bias", "rel_bias"), 
					Content =	c("- - - First part of the name - - -",
						"Habitual total intakes distribution (HI) from shrink-then-add",
						"HI distributions of each food source in frml.ia....",
						"- - - Second part of the name - - -",
						"... bootstrap mean of HI distribution table for ...",
						"... bootstrap st. dev. of HI distribution table for ...",
						"... bootstrap bias of HI distribution table for ...",
						"... bootstrap relative bias (%) of HI distr.table for ..."))
		} else legenda <- 
				data.frame (Sheet_names = "Bootstrap:", Content =	"Still to do")
	}
	
	legenda <- rbind(legenda.start, legenda, legenda.end)
	if ( as.logical(INFO$bootstrap.ok) & match("HI", names(x), nomatch = 0) > 0 )
		legenda <- rbind(legenda, data.frame (
				Sheet_names = c(" - - - ", "Note:"), 
				Content = c(" ", paste("See corresponding _logbook.xlsx file in folder", 
						SPADE.FOLDERS[2]))))
	
	
#============================================================================
# Start writing Info sheet by package openxlsx
#============================================================================
	
	wb <- createWorkbook()
	
	addWorksheet(wb, sheetName = "Info")
	
#
# Write tables or a list of tables or a list of list of tables (bootstrap)
#
#====== spade.writeData ========================== special internal function ===
	##
	## data 20220523 this function is now a SPADE.RIVM function called f.writeData
	##
	## this function is also needed in f.test.difference.with.bootstrap
	## 
	##spade.writeData <- function(y, info = INFO, ...){
#====== spade.writeData ========================== special internal function ===
	
	if (is.data.frame(x)){
		# write only the habitual intakes
		addWorksheet(wb, sheetName = "HI")
		f.writeData(y = x, age.classes = INFO$age.classes, wb = wb, sheet = "HI")
	} else if (!list.of.lists){
		for (nm in names(x)){
			addWorksheet(wb, nm)
			f.writeData(y = x[[nm]], age.classes = INFO$age.classes, wb = wb, 
				sheet = nm)
		} 
	} else {
		n.lists <- length(x)
		names.x <- names(x)
		names.x.list <- names(x[[1]])
		for (ii in 1:n.lists)
			for (nm in names.x.list){
				if (nm == "HI"){
					addWorksheet(wb, names.x[ii])
					f.writeData(y = x[[ names.x[ii] ]][[nm]], wb = wb, 
						sheet = names.x[ii], age.classes = INFO$age.classes)
				} else {
					addWorksheet(wb, paste0(names.x[ii], "_", nm))
					f.writeData(y = x[[ names.x[ii] ]][[nm]], wb = wb, 
						sheet = paste0(names.x[ii], "_", nm),age.classes = INFO$age.classes)
				}
			}
	}
#============================================================================
# End time and explanation of the sheet's contents
#============================================================================ 
	
#--------------
# no bootstrap 
#--------------
	info2.df <- data.frame(End_time = date())
	
#============================================================================
# Formatting Info sheet (coloured headings)
#============================================================================
	lst <- match(c("FUNCTION_INFO", "MODEL_FORMULAS", "MODEL_DATA", 
			"REPORT_DATA", "OUTPUT"),	names(info.df))
	headerSt <- createStyle(fontColour = "#FFFF00", bgFill = "#003366")
	for (ii in lst)
		conditionalFormatting(wb, sheet = "Info", cols = 1:2, rows = ii,
			rule = "",		style = headerSt, type = "contains")
	
	writeData(wb, sheet = "Info", t(cbind(info.df, info2.df)), 
		colNames = FALSE, rowNames = TRUE)
	
	addStyle(wb, sheet = "Info", style = createStyle(wrapText = TRUE, 
			border = c("left", "top",	"right", "bottom"), borderColour = "#003366", 
			borderStyle = "thin", valign = "center", fgFill = "#FFFFFA"),
		rows = 1:(1 + ncol(info.df)), cols = 1:2, gridExpand = TRUE, stack = TRUE)
	
#=============================
# Write LEGEND to Info sheet
#=============================
	nrow.leg <- 3 + nrow(legenda)
	writeData(wb, sheet = "Info", x = data.frame( 
			a = "", b = "LEGEND OF THE SHEET NAMES"), colNames = FALSE, rowNames = FALSE, 
		startCol = 4, startRow = 1, headerStyle = headerSt)
	writeData(wb, sheet = "Info", x = legenda, colNames = TRUE, rowNames = FALSE,
		startCol = 4, startRow = 3, headerStyle = headerSt)
# Set outer border style
	addStyle(wb, sheet = "Info", style = createStyle(	border = c("left", "top",
				"right", "bottom"), borderColour = "#003366", borderStyle = "thin", 
			valign = "center", fgFill = "#FFFFFA"),
		rows = 3:nrow.leg, cols = 4, gridExpand = FALSE, stack = FALSE)
	addStyle(wb, sheet = "Info", style = createStyle(	border = c("left", "top",
				"right", "bottom"), borderColour = "#003366", borderStyle = "thin", 
			valign = "center", fgFill = "#FFFFFA"),
		rows = 3:nrow.leg, cols = 5, gridExpand = FALSE, stack = FALSE)
	addStyle(wb, sheet = "Info", style = createStyle(border = "bottom",
			borderColour = "#003366", borderStyle = "thin"),
		rows = nrow.leg, cols = 4:5, gridExpand = FALSE, stack = TRUE)
# colour header
	addStyle(wb, sheet = "Info", style = headerSt, rows = 1:2, cols = 4:5,
		gridExpand = TRUE, stack = FALSE)
# colour other cells of legenda filling with a colour has some difficulties
	addStyle(wb, sheet = "Info", style = createStyle(# bgFill = "#F5F5F5",
			fontColour = "#003366"),	rows= 3:(nrow.leg + 3), cols = 4:5, 
		gridExpand = TRUE, stack = TRUE)
	setColWidths(wb, sheet = "Info", cols = 1:5, widths = c(28, 60, 3, 19, "auto"))
	
#============================================================================
#  Sheet sessionInfo
#============================================================================
	f.add.sessionInfo(wb)
	
#============================================================================
# Saving the workbook
#============================================================================
	if (!is.null(path.name)){
#			cat("\n", file.name, "saved in" , SPADE.FOLDERS[3], "in", path.name,"\n")
		saveWorkbook(wb, paste0(path.name,"/", SPADE.FOLDERS[3], "/", file.name), 
			overwrite = TRUE)
	} else{
		saveWorkbook(wb, file.name, overwrite = TRUE)
	}
	return(invisible())
}