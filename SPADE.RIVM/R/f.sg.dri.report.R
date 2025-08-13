#' Function to report the used DRI's in INFO and the DRI.dataframe with the 
#' used values
#' 
#' @param x named vector if one element of a sheet.INFO list
#' 
#' @details Since the names of the used DRI objects are not available
#'          in f.spade.subgroups, but only the used values, these
#'          values are reported in a data frame in second last sheet 
#'          called Dietary Reference Intakes
#'          Also  
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 		dri.info <- f.sg.dri.report(info.df) # result is a list of 2 elements
#'			info.df <- dri.info[[1]]         # For the INFO sheet
#'			DRI.dataframe <- dri.info[[2]]   # For the DRI sheet
#' @export
f.sg.dri.report <- function(info = sheet.INFO[[kk]]){
	# New June 2022: since the names of the DRI files are not preserved
	#                in the list, the used DRIs are printed in the second last
	#                sheet called Dietary Reference Intakes
	for (sx in c("men", "women")){
		for (dri in c("EAR", "AI", "UL")){
			dri.name <- paste0(dri, ".", sx)
			x <- get(paste0("SP.", dri.name), pos = 1)
			dri.name <- paste0("names_", dri.name)
			if (!is.null(x)){
				info[dri.name] <- paste(names(x), collapse = " / ")
				info[dri.name] <- paste(info[dri.name],	
					" (see sheet Dietary Reference Intakes)")
			}	
		}
	}
	
	DRI.list <- NULL
	for (gender in c("men", "women")) {
		for (dri in c("EAR", "AI", "UL")) {
			tmp <- get(paste0("SP.", dri, ".", gender), pos = 1)
			if (!is.null(tmp))
				DRI.list[[paste0(dri, ".", gender)]] <- tmp
		}
	}
	DRI.dataframe <- NULL
	if (!is.null(DRI.list)){
		DRI.dataframe <- do.call(cbind, DRI.list[[1]])
		names(DRI.dataframe) <- paste0(names(DRI.list)[1], "_", names(DRI.dataframe))
		if (length(DRI.list) > 1)
			for (ii in 2:length(DRI.list)){
				next.part <- do.call(cbind, DRI.list[[ii]])
				names(next.part) <- paste0(names(DRI.list)[ii], "_", names(next.part))
				DRI.dataframe <- cbind(DRI.dataframe, next.part)
			}	
		names(DRI.dataframe)[1] <- "age"
		ndx <- grep("age", names(DRI.dataframe))
		DRI.dataframe <- DRI.dataframe[ , -ndx[-1] ]
	}
	return(list (Sheet.info = info, DRI.dataframe = DRI.dataframe))
}


