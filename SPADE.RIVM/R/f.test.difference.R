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
#' @examples 
#' pth <- paste0("develop_SPADE/test_bootstrap_240213/4_r_binaries/")
#' load(paste0(pth, "boot_spade_DNFCSmanual_folate_m_1_79_array.bin"))
#' load(paste0(pth, "boot_spade_DNFCSmanual_folate_f_1_79_array.bin"))
#' f.test.difference(boot_spade_DNFCSmanual_folate_m_1_79_array,
#'  boot_spade_DNFCSmanual_folate_f_1_79_array, column.names = "AM")
#' @export
f.test.difference <- function(x, y,  column.names = NULL, alpha = 0.05, 
	spade.output.path =	SPADE.OUTPUT.PATH, 
	output.file.name = "test_difference_bootstrap.xlsx", 
	dgts.distr = 7, verbose = TRUE){
	
	# Check dimension / age classes / percentiles
	if (!all.equal(dim(x),  dim(y)))
		stop("The dimensions of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[,1,1])[[1]],dimnames(y[,1,1])[[1]]))
		stop("The age classes of ", x, " and ", y, " are different" )
	if (!all.equal(dimnames(x[,1,1])[[2]],dimnames(y[,1,1])[[2]]))
		stop("The percentiles of ", x, " and ", y, " are different" )
	
	if (!is.null(column.names)) {
# Create three extra sheets for the workbook w
# sheet 1 :  x - selected column    n.boot columns orig bw_1 ... bw_n.boot
# sheet 2 :  y - selected colimn    n.boot columns
# sheet 3 : x-y of selected colums  n.boot columns
		if (match(column.names, colnames(x[, , 1]), nomatch = 0) == 0){
			print(colnames(x[, , 1]))
			stop(paste("f.test.difference.with.bootstrap:\n", 
					column.names , "is not a column of the in output table\n"))
		} else {
				xx <- x
				yy <- y
			}
			xx.col <- xx[, column.names, ]
			col.names <- c("_orig", paste0("_", colnames(xx.col)[-1]))
			colnames(xx.col) <- paste0(column.names, col.names)
			
			yy.col <- yy[, column.names, ]
			colnames(yy.col) <- paste0(column.names, col.names)
			
			diff.col <- xx.col - yy.col
			colnames(diff.col) <- 
				paste0(paste0("x-y_", column.names), col.names)
	}  
	
	# Make diff.array
	diff.array <- x
	for (ii in 1:dim(x)[3])
		diff.array[,,ii] <- x[,,ii] - y[,,ii]
	
	
	# Bootstrap tables of diff.array 
	apply.index <- c(1,2)  # no vector implemented here
	boot_mean <- apply(diff.array[,,-1], apply.index, mean, na.rm = TRUE)
	boot_mean[is.nan(boot_mean)] <- NA
	boot_sd <- sqrt(apply(diff.array[,, -1],	apply.index,	var, na.rm = TRUE))
	LB <- boot_mean + qnorm(alpha / 2) * boot_sd
	UB <- boot_mean +	qnorm(1 - alpha / 2) * boot_sd
	res.diff <- list(HI = diff.array[, , 1], LB = LB, UB = UB)
	
#	
#	if (is.null(list.name.xy ))
#		list.name.xy <- "HI"
	if (nr_arrays_2read == 1)
		info.df <- data.frame (
			Info = c("Date", "File name", "bootstrap.x", "bootstrap.y", "Table",
				"Difference"),
			Values = c(date(), file.name, flnm.x, flnm.y , list.name.xy, "x-y"))
	else 
		info.df <- data.frame (
			Info = c("Date", "bootstrap.x", "bootstrap.y", "Table", "Difference"),
			Values = c(date(), flnm.x, flnm.y , list.name.xy, "x-y"))
	
	# Start writing to Excel
	message(">>> Package openxlsx is attached")
	library(openxlsx)
	wb <- createWorkbook()
	modifyBaseFont(wb, fontSize = 10, fontName = "Verdana")
	addWorksheet(wb, sheetName = "Info")
	setColWidths(wb, sheet = "Info", cols = c(1,2), widths = c(25,80))
	writeDataTable(wb, sheet = "Info", info.df, withFilter = FALSE)
	names.sheets <- names(res.diff)
	names.age.classes <- dimnames(res.diff[[1]])[[1]]
	
	for (ii in 1:length(names.sheets)){
		addWorksheet(wb, sheet = names.sheets[ii])
		f.writeData(wb, age.classes = NULL, sheet = names.sheets[ii], 
			x = round(res.diff[[names.sheets[ii]]], digits = dgts.distr),
			withFilter = FALSE, rowNames = TRUE)
		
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
		message("EAR-AI-UL are not handled correctly, but as a percentile.")
	}
	
	return(invisible())
}

