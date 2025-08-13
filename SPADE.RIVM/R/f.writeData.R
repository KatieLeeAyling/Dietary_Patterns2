#' This function uses openxlsx::writeData for data frames (also with nrow = 1)
#' 
#' @param y list of data.frames or list of list of data frames
#' @param age.classes character vector with age classes, usually from INFO
#'        in f.spade/f.spade3/f.spade4/...
#'
#' @return same as openxlsx::writeData for data frames, extra also for
#'   named vector = data.frame of 1 row)
#' 
#' @examples 
#' f.writeData(y = x, age.classes = INFO$age.classes, wb = wb, sheet = "HI")
#' 
#' @export
f.writeData <-function(y, age.classes, ...){
	#
	# This version of writeData (openxlsx) writes
	# a named vector as a data frame with only one row
	# So, the Excel sheets of one or more age.classes are consistent
	# also layout for these sheets 1rst column left 1rst row centered
	dim.y <- dim(y)
	if (is.null(dim.y)) {
		
		# write the age.class, a character
		writeData(x = age.classes, startCol = 1, startRow = 2, ...)
		# write the transposed of the vector named numerics
		writeData(x = t(y), startCol = 2, startRow = 1, ...)
		
		addStyle(style = createStyle(halign = "center", valign = "center",
				textDecoration = "bold"), rows = 1, cols = 2:(3 + length(y)), ...)
		addStyle(style = createStyle(halign = "right", valign = "center",
				textDecoration = "bold"), rows = 2, cols = 1, ...)
		
	}	else {
		
		writeData(x = y, rowNames = TRUE, ...)
		
		addStyle(style = createStyle(halign = "center", valign = "center",
				textDecoration = "bold"),	rows = 1, cols = 2 : (3 + dim.y[[2]]), ...)
		addStyle(style = createStyle(halign = "right", valign = "center",
				textDecoration = "bold"), rows = 2 :(3 + dim.y[[1]]), cols = 1, ...)
		
	}
	return(invisible())
}



