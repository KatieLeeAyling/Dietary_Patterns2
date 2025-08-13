#' This function opens the NEWS file of SPADE.RIVM in notepad
#' 
#' @details 
#' The NEWS file of SPADE.RIVM contains the changelogs of the SPADE versions
#' from version 2.05 (August 8, 2011) and is made visible in Notepad.
#' 
#' @return opens NEWS in Notepad
#' 
#' @examples 
#' f.read.spade.news()
#' @export
spade.news <- function(){
	system(paste0("notepad ", .libPaths()[1], "\\SPADE.RIVM\\NEWS"), 
		invisible = FALSE)
	return(invisible())
}