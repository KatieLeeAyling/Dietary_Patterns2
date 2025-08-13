#' Closes al graphical devices and set .spade.plot.nr to zero, see IMPORTANT
#'
#' @details
#' If you need to count further with _nr.jpg e.g.
#' and you have to close the graphics device
#' use  \code{graphics.off()}
#' 
#' @return closes all graphic devices and sets .spade.plot.nr to zero
#' @examples 
#' f.dev.off()
#' @export
f.dev.off <- function()
{
#---------------------------------------------------
# f.dev.off
#===========
# function for closing all open graphic devices
# and sets .spade.plot.nr equal to zero
#==========================================
#   IMPORTANT     IMPORTANT     IMPORTANT  
#==========================================	
# If you need to count further with _nr.jpg e.g.
# and you have to close the graphics device
# use  graphics.off()
#---------------------------------------------------
	nn <- dev.list()
  if (!is.null(nn))
  	nn <- nn[length(nn)]
  else {
		assign(".spade.plot.nr", 0, pos=1)
		return(invisible())
	}
  if (nn > 1)
		for (ii in nn:2)
			dev.off(ii)
	assign(".spade.plot.nr", 0, pos = 1)
	if (length(grep("RSTUDIO",names(Sys.getenv())))==0)
    .Device <- "RStudioGD"
	return(invisible())
}
