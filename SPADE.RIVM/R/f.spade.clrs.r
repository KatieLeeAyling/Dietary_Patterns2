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
f.spade.clrs <- function(colours.ok = TRUE)
{
#------------------------------------------------------------------
# f.spade.clrs
#-------------
# f.spade.clrs stands for f.spade.colours and sets the colours
# for colours.ok= TRUE or for the grey scale (colours.ok = FALSE)
# truehist = colour of truehist histogram bars
# red      = colour of model mean
# green    = colour of distribution percentiles for classes
# blue     = colour of smoothed curves
#------------------------------------------------------------------
	if (colours.ok)
		return(list(truehist="cyan",red="red",green="green",black="black",
		blue="blue"))
	else
		return(list(truehist="lightgrey",red="darkgrey",
		green="grey",black="black",blue="darkgrey"))
}