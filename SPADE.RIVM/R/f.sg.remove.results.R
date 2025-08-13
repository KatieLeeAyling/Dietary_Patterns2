#' What the function does (one line)
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.sg.remove.results <- function (spade.output.path, output.name, group.names,
	sg.folders = SPADE.FOLDERS, bootstrap.ok){
	n.groups <- length(group.names)
	if (dev.cur() > 1)
		dev.off()
	if (n.groups == 1 && group.names[1] ==  "sex") {
		for (fldr in sg.folders) {
			lst <- list.files(path = paste0(spade.output.path, fldr, "/"), 
				pattern = output.name)
			if (length(lst) > 0)
				file.remove(paste0(spade.output.path, fldr, "/" , lst))
		} 
	} else {
		for (fldr in sg.folders) {
			for (ff in c("sex", "men", "women")){
				#		print(paste0(spade.output.path, fldr, "/"))
				#  print(paste0(output.name, ff))
				lst <- list.files(path = paste0(spade.output.path, fldr, "/"), 
					pattern = paste0(output.name, ff))
				# do not remove the names with an "&"
				# print(lst)
				amp_lst <- c(grep("&", lst), grep("only", lst))
				if (length(amp_lst) > 0)
					lst <- lst[-amp_lst]
				# print(lst)
				if (length(lst) > 0)
					file.remove(paste0(spade.output.path, fldr, "/" , lst))
			}
			if (n.groups == 2){
				for (ff in c("sex", "men", "women")){
					#		print(paste0(spade.output.path, fldr, "/"))
					#		print(paste0(output.name, paste(c(ff,group.names[2]), collapse = "&")))
					lst <- list.files(path = paste0(spade.output.path, fldr, "/"), pattern = 
							paste0(output.name, paste(c(ff,group.names[2]), collapse = "&")))
					if (length(lst) > 0)
						file.remove(paste0(spade.output.path, fldr, "/" , lst))
				}
			}
		}
	}
	return(invisible())
}