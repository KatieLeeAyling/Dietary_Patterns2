#' Calculate from 2 bootstrap arrays with identical dimensions the difference table with CI
#' 
#' @param x = one bootstrap array (only one, not a list)
#' @param y = one bootstrap array wih same dimension as x
#'    
#' @param column.names names of at least *two columns* to use in comparison 
#'                     
#' @param age.class = string the age.class used in thsi 2 dimensional array
#'                    e.g. age.class = "(19, 45]"
#'  
#' @param alpha numerical, the confidence level, default = 0.05
#' @param spade.output.path = as always, default SPADE.OUTPUT.PATH
#' @param output.file.name = string default "test_difference_bootstrap.xlsx"
#' 
#' @param digits = integer indicating the number of significant digits
#' @param verbose = boolean, TRUE = print to the screen, FALSE = no printing
#' @return description of what the function returns (side effects??)
#' 
#' #@examples 
#' f.test.difference.2dim.array(
#'	x = t(boot_spade_DNFCS1216_food_f_1_79_PW_zn_P_cat_array[1, , ]),
#'	y = t(boot_spade3_DNFCS1216_fs_chbage_zn_f_20_45_freq_array[["HI"]][1, ,]), 
#'	compare.info = "type here the info about the comparison",
#'	age.class = "(19,45]")
#' 
#' @export
f.test.difference.2dim.array <- function(x, y, column.names = NULL, 
	age.class = NULL, alpha = 0.05, compare.info = NULL, 
	spade.output.path =	SPADE.OUTPUT.PATH, 
	output.file.name = "test_difference_bootstrap.xlsx", 
	dgts.distr = 5, verbose = TRUE){
	
	if (length(dim(x)) != 2){
		if (length(dim(x)) == 3)
			stop("Please use f.test.difference.3dim.array")
		else
			stop("x has too many dimensions (only 2 is allowed")
	}
	# Check dimension / age classes / percentiles for 3 dim arrays
	
	if (!all.equal(dim(x),  dim(y)))
		stop("The dimensions of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[1,]), dimnames(y[1,])))
		stop("The percentiles of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[,1]), dimnames(y[,1])))
		stop("Thebootstraps of ", x, " and ", y, " are different" )
	
	if (is.null(age.class))
		age.class <- as.character(
			readline("Please, give age class as (min.age, max.age] and give return"))
	
	SPADE.FOLDERS <- c("1_plots", "2_logbooks", "3_excel_tables", "4_r_binaries")
	
	x.name <- as.character(substitute(eval(x)))[2]
	y.name <- as.character(substitute(eval(y)))[2]
	
	if (!is.null(column.names)) {
		col.nms <- colnames(x)
# Create three extra sheets for the workbook w
# sheet 1 :  x - selected column    n.boot columns orig bw_1 ... bw_n.boot
# sheet 2 :  y - selected colimn    n.boot columns
# sheet 3 : x-y of selected colums  n.boot columns
		if (sum(match(column.names, col.nms, nomatch = 0) == 0) > 0){
			print(col.nms)
			stop(paste("f.test.difference.with.bootstrap:\n", 
					column.names , "is not a column of the in output table\n"))
		} else {
			xx <- x
			yy <- y
		}
		xx.col <- xx[, column.names]
		col.names <- c("_orig", paste0("_", colnames(xx.col)[-1]))
		
		yy.col <- yy[, column.names]
		
		diff.col <- xx.col - yy.col
		names(diff.col) <- paste0("x-y_", column.names)
	} 

	# column.names = NULL
	if (length(col.names) < 2)
		stop("Please, this function needs at least two column names.")
	column.names <- names(x)
	diff.col <- x - y
	names(diff.col) <- paste0("x-y_", column.names)
	
	# Bootstrap tables of 2 dimensional diff.col 
	boot_mean <- apply(diff.col[-1, ], 2, mean, na.rm = TRUE)
	boot_mean[is.nan(boot_mean)] <- NA
	boot_sd <- sqrt(apply(diff.col[-1,],	2,	var, na.rm = TRUE))
	LB <- boot_mean + qnorm(alpha / 2) * boot_sd
	UB <- boot_mean +	qnorm(1 - alpha / 2) * boot_sd
	res.diff <- list(HI = diff.col[1, ], LB = LB, UB = UB)
	
	info.df <- data.frame (
		Info = c("Date", "x dataset", "y dataset", "Info on comparison",
			"Difference"),
		Values = c(date(), x.name, y.name , compare.info, "x-y"))
	
	# Start writing to Excel
	message(">>> Package openxlsx is attached")
	library(openxlsx)
	wb <- createWorkbook()
	modifyBaseFont(wb, fontSize = 10, fontName = "Verdana")
	addWorksheet(wb, sheetName = "Info")
	setColWidths(wb, sheet = "Info", cols = c(1,2), widths = c(25,80))
	writeDataTable(wb, sheet = "Info", info.df, withFilter = FALSE)
	names.sheets <- names(res.diff)
	
	for (ii in 1:length(names.sheets)){
		addWorksheet(wb, sheet = names.sheets[ii])
		writeData(wb, x = t(names(res.diff[[ii]])), sheet = names.sheets[ii], 
			startCol = 2, startRow = 1, withFilter = FALSE, rowNames = FALSE,
			colNames = FALSE)
		writeData(wb, x = age.class, sheet = names.sheets[ii], 
			startCol = 1, startRow = 2, rowNames = FALSE, colNames = FALSE)
		writeData(wb,	x = t(signif (res.diff[[names.sheets[ii]]], digits = dgts.distr)),
			sheet = names.sheets[ii], startCol = 2, startRow = 2,  
			rowNames = FALSE, colNames = FALSE)
		
#			x = data.frame(class = names.age.class, res.diff[[names.sheets[ii]]]))
	}
	
	if (!is.null(column.names)){
		# Write now the bootstrap columns of column.names
		last.3.sheets <- 
			paste0( c(flnm.x, flnm.y, "difference"), paste0("_", column.names))
		for (jj in 1:3){
			addWorksheet(wb, sheet = last.3.sheets[jj])
			switch(jj,
				writeData(wb, sheet = last.3.sheets[jj], 
					x = round(xx.col, digits = dgts.distr)),
				writeData(wb, sheet = last.3.sheets[jj], 
					x = round(yy.col, digits = dgts.distr)),
				writeData(wb, sheet = last.3.sheets[jj], 
					x = round(diff.col, digits = dgts.distr))
			)
		}
	}
	
	saveWorkbook(wb, paste0(spade.output.path, "/", SPADE.FOLDERS[3], "/",
			output.file.name), overwrite = TRUE) 	
	if (verbose){
		message("\nf.test.difference.with.bootstrap: \n")
		message("   Output saved in ")
		message(paste0("  ",spade.output.path, "/", SPADE.FOLDERS[3], "/",
				output.file.name))
		message("\nThis function is a prototype.")
		message("AI.p is not handled correctly, but as a percentile.")
	}
	
	return(invisible())
}

