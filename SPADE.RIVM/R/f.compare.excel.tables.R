#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' f.compare.excel.tables() # works interactively
#' @export
f.compare.excel.tables <- function(path.1 = NULL, file.1 = NULL, sheet.1 = NULL, 
	path.2 = NULL, file.2 = NULL,	sheet.2 = NULL, digits = 2, 
	only.relative.diff.ok = FALSE, verbose = TRUE) {
	
	if (is.null(path.1)){
		cat("\npath.1 is not given.\n Please, select with menu the SPADE ",
			"output folder which contains the right \"3_excel_tables\" folder.\n")
		path.1 <- choose.dir(default = getwd(), "See java icon on taskbar") 
		message(path.1)
	}
	
	if (is.null(file.1)){
		cat("\nfile.1 is not given.\n Please, select with menu file.1")
		files2choose <- 
			list.files(paste0(path.1, "/3_excel_tables/"))
		ans <- menu(files2choose,	,"Select the first Exel file to be compared")
		if (ans > 0)
			file.1 <- files2choose[ans]
		else 
			stop("You stopped f.compare.excel.tables")
	}
	
	# sheets2choose is also needed to check the given sheet name
	sheets2choose.1 <- 
		openxlsx::getSheetNames(paste0(path.1, "/3_excel_tables/", file.1))
	if (is.null(sheet.1)){
		cat("\n1sheet.1 is not given.\n Please, select with menu sheet.1")
		sheets2choose.1<- 
			openxlsx::getSheetNames(paste0(path.1, "/3_excel_tables/", file.1))
		ans <- menu(sheets2choose.1,	,"Select the Excel sheet to be compared")
		if (ans > 0)
			sheet.1 <- sheets2choose.1[ans]
		else 
			stop("You stopped f.compare.excel.tables")
	} else if (length(sheets2choose.1[grep(sheet.1, sheets2choose.1)]) == 0)
		stop(sheet.1, " is not in ", file.1)
	
	
	if (is.null(path.2)){
		cat("\npath.2 is not given.")
		ans <- menu(c("Yes", "No"),, "Is path.2 equal to path.1?")
		if (ans == 0)
			stop("You stopped f.compare.excel.tables")
		else if (ans == 1)
			path.2 <- path.1
		else{
			cat("\n Please, select with menu the SPADE",
				"output folder which contains the right \"3_excel_tables\" folder.\n")
			path.2 <- choose.dir(default = getwd(), "See java icon on taskbar") 
		}
	}
	
	if (is.null(file.2)){
		cat("\file.2 is not given.\n Please, select with menu file.2")
		files2choose <- 
			list.files(paste0(path.2, "/3_excel_tables/"))
		ans <- menu(files2choose,	,"Select second Exel file to be compared")
		if (ans > 0)
			file.2 <- files2choose[ans]
		else 
			stop("You stopped f.compare.excel.tables")
	} 
	
	sheets2choose.2 <- 
		openxlsx::getSheetNames(paste0(path.2, "/3_excel_tables/", file.2))
	if (is.null(sheet.2)){
		cat("\nsheet.2 is not given.\n Please, select with menu sheet.2")
		sheets2choose.2 <- 
			openxlsx::getSheetNames(paste0(path.2, "/3_excel_tables/", file.2))
		ans <- menu(sheets2choose.2,	, "Select the Excel sheet to be compared")
		if (ans > 0)
			sheet.2 <- sheets2choose.2[ans]
		else 
			stop("You stopped f.compare.excel.tables")
	} else {
		# Change sheet name for f.spade3 new version
		# The names of the 7 sheets in sheets2choose.3 are in the order
		# of the 5 names in sheets2choose.1
		if (length(grep("spade3", file.2)) > 0){
			if (length(grep("boot_spade3", file.2)) > 0) 
				sheets2choose.3 <- c("Info", "HItotALL", "HItotALL_LB", "HItotALL_UB", 
					"HIfdNonU", "HIfdNonU_LB", "HIfdNonU_UB", 
					"HIfdUser", "HIfdUser_LB", "HIfdUser_UB", 
					"HIsupUser", "HIsupUser_LB", "HIsupUser_UB", 
					"HItotUser", "HItotUser_LB", "HItotUser_UB")
			else if (length(grep("spade3", file.2)) > 0) 
				sheets2choose.3 <- 
					c("Info", "HItotALL", "HIfdNonU", "HIfdUser", "HIsupUser", "HItotUser")
			
			sheet.2 <- sheets2choose.3[ match(sheet.1, sheets2choose.1) ]
			sheets2choose.2 <- sheets2choose.3
			if (verbose)
				message("Sheet name ", sheet.1, " is for new data changed into ", sheet.2)
		}
		if (length(grep(sheet.2, sheets2choose.2)) == 0 || is.na(sheet.2))
			stop(sheet.2, " is not in new file", file.2)
	}
	
	flnm.1 <- paste0(path.1, "/3_excel_tables/", file.1)
	flnm.2 <- paste0(path.2, "/3_excel_tables/", file.2)
	
	tab.1 <- openxlsx::read.xlsx(flnm.1, sheet = sheet.1)
	tab.2 <- openxlsx::read.xlsx(flnm.2, sheet = sheet.2)
	
	oldWidth <- options()$width
	on.exit(options(width=oldWidth))
	options(width=200)
	
	difference <- cbind(tab.1[,1],round(tab.1[,-1]-tab.2[,-1], digits = digits))
	if ( !only.relative.diff.ok	& verbose) {
		cat("Original table first one at left side, second one at right side\n")
		print(cbind(tab.1[,1],round(tab.1[,-1],digits=digits),
				round(tab.2[,-1], digits = digits)))
	}
	
	names(difference) <- c("",paste0("diff_", names(tab.1)[-1]))
	
	if (verbose){
		cat("\nThe difference between the two tables is\n\n")
		print(difference)
	} else {
		return( sum(abs(difference[, -1]), na.rm = TRUE))	
	}
	
	if (verbose){
		cat("\nThe relative difference (percentage) between the two tables is\n\n")
		# Extra work to do, since there can be NA's and tab.1 values can be zero
		# in case of nevercosnumers
		tmp <- tab.1[, -1]
		tmp.diff <- difference[, -1]
		for (ii in 1:ncol(tmp)) {
			ndx <- which(tmp[, ii] > 0)
			tmp.diff[ndx, ii] <- 
				round(100 * tmp.diff[ndx, ii] / tmp[ndx, ii], digits = digits - 1)
		}
		
		rel.diff <- cbind(tab.1[,1], tmp.diff)
		names(rel.diff)[1] <- ""
		print(rel.diff)
	}
	return(invisible())
}


