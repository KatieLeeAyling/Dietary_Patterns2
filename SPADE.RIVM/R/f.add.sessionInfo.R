#' Prepares the sessionInfo sheet for the SPADE output in Excel
#' 
#' @param wb the workbook to which the sessionInfo should be added
#'
#' @return sessionInfo sheet in (active) workbook wb in R
#' 
#' @examples 
#' ### in function f.write.xlsx
#' 	f.add.sessionInfo(wb)
#' ### in function f.spade.subgroups
#' 	f.add.sessionInfo(wb.HI)
#' ### in function f.spade.subgroups.bootstrap
#' 	f.add.sessionInfo(wb)
#' @export
f.add.sessionInfo <- function (wb) {
	addWorksheet(wb, "sessionInfo")
	tmp <- sessionInfo()
	p1 <- data.frame(System_and_R = names(tmp[[1]]), Info = unlist(tmp[[1]]))
	p1 <- rbind(p1, data.frame(System_and_R = c(" ","platform_sys", " ", "locale", 
				"  ", "Running", " ",	paste0("RNGkind_", 1:length(tmp[["RNGkind"]]))),  
			Info = c(" ", tmp[[2]], " ", 	
				substring(tmp[["locale"]], nchar(tmp[["locale"]])-21), " ",
				unlist(tmp[["running"]]), " ", unlist(tmp[["RNGkind"]]))
		)
	)
	p.base <- data.frame(Base_packages =  tmp[["basePkgs"]])
	p.oth <- data.frame(Ohter_packages = names(tmp[["otherPkgs"]]), Version_nr = 0)
	for (ii in 1:nrow(p.oth))
		p.oth [ii, 2] <- tmp[["otherPkgs"]][[ii]]$Version
	p.load <- data.frame(Loaded_only = names(tmp[["loadedOnly"]]), Version_nr = 0)
	for (ii in 1:nrow(p.load))
		p.load [ii, 2] <- tmp[["loadedOnly"]][[ii]]$Version
	
	hs1 <- createStyle(fgFill = "#003366", halign = "LEFT", 
		textDecoration = "Bold", border = "Bottom", fontColour = "#FFFF00") 
	
	writeData(wb, "sessionInfo", p1, rowNames = FALSE, headerStyle = hs1)
	writeData(wb, "sessionInfo", p.base, startCol = 4, headerStyle = hs1)
	writeData(wb, "sessionInfo", p.oth,  startCol = 6, headerStyle = hs1)
	writeData(wb, "sessionInfo", p.load, startCol = 9, headerStyle = hs1)
	setColWidths(wb, sheet = "sessionInfo", 
		cols = 1:10, widths = c(13.5, 37, 3, 16, 3, 20, 11.5, 3, 20, 11.5))
	
}