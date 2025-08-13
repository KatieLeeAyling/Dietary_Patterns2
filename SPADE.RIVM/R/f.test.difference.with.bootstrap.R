#' Calculate from 2 bootstrap arrays with identical dimensions the difference 
#' table with confidence interval
#' 
#' @param spade.input.path  string with the complete path to folder 
#'  \code{"4_r_binaries/} when argument \code{bin.dir = NULL} 
#'  OR the path where the folder \code{"4_r_binaries/} is located and
#'  \code{bin.dir = "4_r_binaries/"}. The folder \code{"4_r_binaries/"} should
#'  contains the \code{..._arrays.bin} files wit the bootstrap arrays.
#' @param bin.dir = NULL (default), then \code{spade.input.path} should include
#'   also "4_r_binaries/". Otherwise use \code{bin.dir = "4_r_binaries/"}
#' @param file.names default value NULL starts the interactive mode of 
#'   this function, otherwise a character vector with 1 or 2 file names of files
#'   present in \code{spade.input.path(/4_r_binaries)}, 
#'   which should be imported/loaded
#' @param age.class.name string with the name of an age.class in case 
#'   \code{f.spade subgroups.bootstrap} is used, 
#'   age.class.name = NULL means that the given file contains NO age.classes
#' @param table.names  names of the tables to be compared, 
#'   if \code{length(x) = 1}: two table names are needed //
#'   if \code{length(x) = 2}: only one table name is needed OR the imported array
#'     is already an array. In this case define \code{table.names = 0}
#' @param column.name default \code{"AM"}, the columns name for which you want  
#'                            the bootstrap results for all age classes
#' @param alpha numerical, the confidence level, \code{default = 0.05} 
#' @param spade.output.path the folder name to save the OUTPUT Excel file,
#'                          default is in the actual workdirectory
#' @param output.file.name  string, name of the Excel output file
#'                            default \code{"test_difference_bootstrap.xlsx"}
#' 
#' @details Carrying out a bootstrap in SPADE, for each output table, a 
#'   so-called, bootstrap array is saved in _array.bin, which contains 
#'   the original table and the \code{n.boot} bootstrap tables.
#'   The output of \code{f.spade.(subgroups.)bootstrap} can be one array, 
#'   e.g. for the 1-part model without subgroups, or one list of 7 arrays for 
#'   \code{f.spade.bootstrap(FUN = f.spade3, ...)} or a list of lists of arrays 
#'   in case of \code{f.spade.subgroups} , with one or more types of age classes.  
#'   This function provides a test if two output tables are significant 
#'   different, by taking the difference of output table and the \code{n.boot}
#'   bootstrap tables, then constructs the alpha CI of the difference table
#'   and one can check if zero is contained or not.
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' \emph{Interactive use of this function}
#' 
#' f.test.difference.with.bootstrap()
#' 
#' \emph{Batch use of the function to test folate intake between men and women
#' obtained by \code{f.spade.bootstrap(FUN = f.spade, ...)}}
#' 
#' pth <- paste0("develop_SPADE/test_bootstrap_240213")
#' f.test.difference.with.bootstrap(
#'       spade.input.path = pth, bin.dir = "/4_r_binaries", 
#'       file.names = c("boot_spade_DNFCSmanual_folate_m_1_79_array.bin",
#'            "boot_spade_DNFCSmanual_folate_f_1_79_array.bin"),
#'      spade.output.path = paste0(pth, "/3_excel_tables/"))

#' @export
f.test.difference.with.bootstrap <- function(
	spade.input.path = NULL, bin.dir = NULL, file.names = NULL, 
	age.class.name = NULL, table.names = NULL, column.name = "AM", alpha = 0.05, 	
	spade.output.path =	NULL, 	
	output.file.name = "test_difference_bootstrap.xlsx", 
	dgts.distr = 7, verbose = TRUE){
	
	# Start with the interactive part to fill in all arguments needed
	# Next, do the checks and then the calculations
	
	if (is.null(spade.input.path)){
		cat("\nf.test.difference.with.bootstrap:\n", 
			"   please, choose interactively the folder with the arrays.\n",
			"   If no popup browser appears, click in the taskbar on Java icon.\n")
		spade.input.path <- choose.dir(getwd())
		bin.dir <- ""
	}
	
	SPADE.FOLDERS <- c("1_plots", "2_logbooks", "3_excel_tables", "4_r_binaries")
	if (is.null(bin.dir))
		bin.dir <- paste0(SPADE.FOLDERS[4], "/")
	if (length(grep(SPADE.FOLDERS[4], spade.input.path)) == 0)
		pth <- paste0(spade.input.path,"/", bin.dir, "/")
	else 
		pth <- paste0(spade.input.path, "/")
	
	n.files2import <- length (file.names)
	if (n.files2import > 2)
		stop("At most 2 file names may be provided")
	
	list_arrays <- list.files(path = pth,		pattern = "_array.bin")
	if (length(list_arrays) == 0)
		stop("Folder  ", pth, "  does not contains any _array.bin files")
	if (is.null(file.names)){
		flnm.y <- NULL
		n.files2import <- menu(1:2, title = 
				"How many files with bootstrap arrays do you want to import (0 = STOP) ?")
		if (n.files2import == 0) 
			stop("You stopped the program.")
		
		ans <- menu(list_arrays, title = 
				"Please, choose the first file (0 = STOP)\n")
		if (ans == 0) return(invisible())
		flnm.x <- list_arrays[ans]
		file.names <- flnm.x
		
		
		if (n.files2import == 2){
			list_arrays2 <- list_arrays[-ans]
			ans <- menu(list_arrays2,, 
				"Please, choose the second file (0 = STOP)\n")
			flnm.y <- list_arrays2[ans]
			file.names <- c(file.names, flnm.y)
		} 
	} 

# Check if files are present (in case the names are given in function call)
	if (!is.na(match(file.names[1], list_arrays, nomatch = NA)) )
		flnm.x <- file.names[1]
	else
		stop(paste(file.names[1], " is not present in ", pth))
	if (n.files2import == 2)
		if (!is.na(match(file.names[2], list_arrays, nomatch = NA)) )
			flnm.y <- file.names[2]	
		else
			stop(file.names[2], " is not present in ", pth)

	# load the files and make x, y, and their corresponding names flnm.x, flnm.y
	load(paste0(pth, flnm.x), envir = globalenv(), verbose = TRUE)
	flnm.x <- substring(flnm.x, 1, nchar(flnm.x) - 4) # needed for Info sheet
	x <- get(flnm.x, pos = 1) 
	remove(list = flnm.x, pos = 1)
	if (n.files2import == 2) {
		load(paste0(pth, flnm.y), envir = globalenv(), verbose = TRUE)
		flnm.y <- substring(flnm.y, 1, nchar(flnm.y) - 4) # needed for Info sheet
  y <- get(flnm.y, pos = 1) 
		remove(list = flnm.y, pos = 1)
	}

	if (is.null(age.class.name)){
		if (length(grep("SUB", file.names)) == 0) # no subgroups
			age.class.name <- ""
		else {
			if (length(names(x)) == 1){
				age.class.name <- names(x)
				cat("f.test.difference.with.bootstrap:\n   age.class.name = ", 
					age.class.name, "\n")
			} else {
				age.class.name <- names(x)
				ans <- menu(age.class.name, , "Please, choose age class type (0 == STOP)")
				if (ans == 0) return(invisible())
				age.class.name <- age.class.name[ans]
			}
		}
	} else if (is.na(match(age.class.name, names(x))))
		stop("age.class.name ", age.class.name,  " is not in ", flnm.x)
	
	if (is.null(table.names))
		if (age.class.name == "") {
			table.names <- c("", "")
		}	else {
			tab.names <- names(x[[age.class.name]])
			ans <- menu(tab.names, , "Choose a table name for comparison (0 = STOP)")
			if (ans == 0) return(invisible())
			table.names <- tab.names[ans]
			
			if (n.files2import == 1){
				tab.names <- tab.names[-ans]
				ans <- 
					menu(tab.names, , "Choose second table name for comparison (0 = STOP)")
				if (ans == 0) return(invisible())
				table.names <- c(table.names, tab.names[ans])
			}
		}
	
	n.files2import <- length(file.names)
	
	if (age.class.name != "" & table.names[1] != "" & table.names[2] != ""){
		if (!is.null(age.class.name))
			if (is.na(match(age.class.name, names(x))))
				stop(age.class.name, " is not in list of first bootstrap result")
		if (n.files2import == 2)
			if (is.na(match(age.class.name, names(y))))
				stop(age.class.name, " is not in list of second bootstrap result")
	
		# Check if number of table.names corresponds with n.files2import
		if (!is.null(table.names)) {
			if (n.files2import == 1 & length(table.names) != 2)
				stop("One file name  : exactly two table.names are needed and allowed")
			if (n.files2import == 2 & length(table.names) != 1)
				stop("Two file names :  only ONE table.name is allowed")
		}
	
	if (sum(is.na(match(table.names, names(x[[age.class.name]])))) > 0)
		stop("At least one of table names ", table.names, " is not present in ",
			age.class.name, " of first bootstrap result")
	if (n.files2import == 2)
		if (sum(is.na(match(table.names, names(y[[age.class.name]])))) > 0)
			stop("At least one of table names ", table.names, " is not present in ",
				age.class.name, "of second bootstrap result")
	}
	
	# Select now the tables
	if (n.files2import == 1){
		if (age.class.name != ""){
			x <- x[[ age.class.name ]]
			y <- x[[ table.names[2] ]]
			x <- x[[ table.names[1] ]]
		} else if (table.names[1] != "" & table.names[2] != "") {
			y <- x[[ table.names[2] ]]
			x <- x[[ table.names[1] ]]
		}
	} else {
		if (age.class.name != ""){
			x <- x[[ age.class.name ]]
			x <- x[[table.names]]
			y <- y[[ age.class.name ]]
			y <- y[[table.names]]
		} else if (table.names[1] != "" & table.names[2] != ""){
			x <- x[[table.names]]
			y <- y[[table.names]]
		}
	}
	
# Check dimension / age classes / percentiles
	if (!all.equal(dim(x),  dim(y)))
		stop("The dimensions of ", flnm.x, " and ", flnm.y, " are different" )
	if (!all.equal(dimnames(x[, , 1])[[1]], dimnames(y[, , 1])[[1]]))
		stop("The age classes of ", flnm.x, " and ", flnm.y, " are different" )
	if (!all.equal(dimnames(x[, , 1])[[2]],dimnames(y[, , 1])[[2]]))
		stop("The percentiles of ", flnm.x, " and ", flnm.y, " are different" )
	
	if (!is.null(column.name)) {
# Create three extra sheets for the workbook w
# sheet 1 :  x - selected column    n.boot columns orig bw_1 ... bw_n.boot
# sheet 2 :  y - selected column    n.boot columns
# sheet 3 : x-y of selected colums  n.boot columns
		if (match(column.name, colnames(x[, , 1]), nomatch = 0) == 0){
			print(colnames(x[, , 1]))
			stop(paste("f.test.difference.with.bootstrap:\n", 
					column.name , "is not a column of the in output table\n"))
		} else {
			xx.col <- x[, column.name, ]
			col.names <- c("_orig", paste0("_", colnames(xx.col)[-1]))
			colnames(xx.col) <- paste0(column.name, col.names)
			
			yy.col <- y[, column.name, ]
			colnames(yy.col) <- paste0(column.name, col.names)
			
			diff.col <- xx.col - yy.col
			colnames(diff.col) <- 
				paste0(paste0("x-y_", column.name), col.names)
		}
	}  
	
# Make diff.array
	diff.array <- x
	for (ii in 1:dim(x)[3])
		diff.array[,,ii] <- x[,,ii] - y[,,ii]

# Bootstrap tables of diff.array 
	apply.index <- c(1,2)  # no vector implemented here !!!!
	boot_mean <- apply(diff.array[,,-1], apply.index, mean, na.rm = TRUE)
	boot_mean[is.nan(boot_mean)] <- NA
	boot_sd <- sqrt(apply(diff.array[,, -1],	apply.index,	var, na.rm = TRUE))
	LB <- boot_mean + qnorm(alpha / 2) * boot_sd
	UB <- boot_mean +	qnorm(1 - alpha / 2) * boot_sd
	res.diff <- list(HI_diff = diff.array[, , 1], LB_diff = LB, UB_diff = UB)
	
	if (is.null(table.names))
		table.names <- rep("HI", 2)
	
	if (n.files2import == 1){
		info.df <- data.frame (
			Info = c("Date", "File name", "Table x", "Table y", "Difference"),
			Values = c(date(), file.names,  table.names, "x-y"))
	} else 
		info.df <- data.frame (
			Info = c("Date", "bootstrap.x", "bootstrap.y", "Table", "Difference"),
			Values = c(date(), flnm.x, flnm.y , table.names[1], "x-y"))
	
# Start writing to Excel
#	message(">>> Package openxlsx is attached")

	wb <- createWorkbook()
	modifyBaseFont(wb, fontSize = 10, fontName = "Verdana")
	addWorksheet(wb, sheetName = "Info")
	setColWidths(wb, sheet = "Info", cols = c(1,2), widths = c(25,80))
	writeDataTable(wb, sheet = "Info", info.df, withFilter = FALSE)
	names.sheets <- names(res.diff)
	names.age.classes <- dimnames(res.diff[[1]])[[1]]
	
	for (ii in 1:length(names.sheets)){
		addWorksheet(wb, sheet = names.sheets[ii])
		writeData(wb, sheet = names.sheets[ii], 
			x = round(res.diff[[names.sheets[ii]]], digits = dgts.distr),
			withFilter = FALSE, rowNames = TRUE)
		
#			x = data.frame(class = names.age.classes, res.diff[[names.sheets[ii]]]))
	}
	
	if (!is.null(column.name)){
		# Write now the bootstrap columns of column.name
		last.2.sheets <- 
			paste0( c("x", "y"), paste0("_", column.name))
		for (jj in 1:2) {
			addWorksheet(wb, sheet = last.2.sheets[jj])
			switch(jj,
				{
					writeData(wb, sheet = last.2.sheets[jj], x = round(xx.col, digits = dgts.distr), rowNames = TRUE)
				}, {
					writeData(wb, sheet = last.2.sheets[jj], 
						x = round(yy.col, digits = dgts.distr), rowNames = TRUE)
				}
			)
		}
	}
	
	nchar.output <- nchar(output.file.name)
	if (substring(output.file.name, nchar.output -4) != ".xlsx")
		output.file.name <- paste0(output.file.name, ".xlsx")
	if (is.null(spade.output.path))
		saveWorkbook(wb, output.file.name, overwrite = TRUE) 	
	else
		saveWorkbook(wb, paste0(spade.output.path, "/", output.file.name), 
			overwrite = TRUE) 	
	if (verbose){
		message("\nf.test.difference.with.bootstrap: \n")
		message("Output saved in ")
		if (is.null(spade.output.path))
			message(paste0("  ",getwd(),  "/",				output.file.name))
		else
			message(paste0("  ",spade.output.path,  "/",				output.file.name))
		message("\nThis function is a prototype.")
		message("EAR-AI-UL values are not handled correctly, but as a percentile.")
	}
	
	return(invisible())
}
