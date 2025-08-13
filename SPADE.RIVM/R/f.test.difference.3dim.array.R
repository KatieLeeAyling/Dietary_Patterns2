#' Calculate from 2 bootstrap arrays with identical dimensions the difference table with CI
#' 
#' @param x = one bootstrap array
#' @param y = one bootstrap array wih same dimension as x
#'            
#' @param alpha numerical, the confidence level, default = 0.05
#' @param spade.output.path = as always, default SPADE.OUTPUT.PATH
#' @param output.file.name = string default "test_difference_bootstrap.xlsx"
#'
#' @return description of what the function returns (side effects??)
#' 
#' 
#' @export
f.test.difference.3dim.array <- function(x, y,  column.names = NULL, 
	alpha = 0.05, compare.info = "type here the info about the comparison", 
	spade.output.path =	SPADE.OUTPUT.PATH, 
	output.file.name = "test_difference_bootstrap.xlsx", 
	dgts.distr = 5, verbose = TRUE){
	
	# Check dimension / age classes / percentiles for 3 dim arrays
	if (length(dim(x)) != 3){
		if (length(dim(x)) == 2)
			stop("Please use f.test.difference.2dim.array")
		else
			stop("x has too many dimensions (only 3 dimensions are allowed")
	}
	
	if (!all.equal(dim(x),  dim(y)))
		stop("The dimensions of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[,1,1])[[1]],dimnames(y[,1,1])[[1]]))
		stop("The age classes of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[,1,1])[[2]],dimnames(y[,1,1])[[2]]))
		stop("The percentiles of ", x, " and ", y, " are different" )
	
	SPADE.FOLDERS <- c("1_plots", "2_logbooks", "3_excel_tables", "4_r_binaries")
	
	x.name <- as.character(substitute(eval(x)))[2]
	y.name <- as.character(substitute(eval(y)))[2]
	
	if (!is.null(column.names)) {
		col.nms <- colnames(x[,,1])
		if (sum(match(column.names, col.nms, nomatch = 0) == 0) > 0){
			print(col.nms)
			stop(paste("f.test.difference.with.bootstrap:\n", 
					column.names , "is not a column of the in output table\n"))
		} else {
			xx <- x
			yy <- y
		}
		xx.col <- xx[, column.names, ]
		column.names <- c("_orig", paste0("_", colnames(xx.col)[-1]))
		colnames(xx.col) <- paste0(column.names, column.names)
		
		yy.col <- yy[, column.names, ]
		colnames(yy.col) <- paste0(column.names, column.names)
		
		diff.col <- xx.col - yy.col
		colnames(diff.col) <- 
			paste0(paste0("x-y_", column.names), column.names)
	}  
	
	# Make diff.array
	diff.array <- x
	for (ii in 1:dim(x)[3])
		diff.array[,,ii] <- x[,,ii] - y[,,ii]
	
	
	# Bootstrap tables of diff.array 
	apply.index <- c(1,2)  
	boot_mean <- apply(diff.array[,,-1], apply.index, mean, na.rm = TRUE)
	boot_mean[is.nan(boot_mean)] <- NA
	boot_sd <- sqrt(apply(diff.array[,, -1],	apply.index,	var, na.rm = TRUE))
	LB <- boot_mean + qnorm(alpha / 2) * boot_sd
	UB <- boot_mean +	qnorm(1 - alpha / 2) * boot_sd
	res.diff <- list(HI = diff.array[, , 1], LB = LB, UB = UB)
	
	info.df <- data.frame (
		Info = c("Date", "x dataset", "y.dataset", "Info on comparison",
			"Difference"),
		Values = c(date(), x.name, y.name, compare.info, "x-y"))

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
		writeData(wb, x = dimnames(res.diff[[1]])[[1]], sheet = names.sheets[ii], 
			startCol = 1, startRow = 2, rowNames = FALSE, colNames = FALSE)
		writeData(wb, x = t(dimnames(res.diff[[1]])[[2]]), sheet = names.sheets[ii], 
			startCol = 2, startRow = 1, rowNames = FALSE, colNames = FALSE)
		writeData(wb,	x = signif (res.diff[[names.sheets[ii]]], digits = dgts.distr),
			sheet = names.sheets[ii], startCol = 2, startRow = 2,  
			rowNames = FALSE, colNames = FALSE)
		
#			x = data.frame(class = names.age.classes, res.diff[[names.sheets[ii]]]))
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
		message("AI is not handled correctly, but as a percentile.")
	}
	
	return(invisible())
}

