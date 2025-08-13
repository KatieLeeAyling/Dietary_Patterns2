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
f.percentiles <- function (x, prb){
	res <- c(mean(x, na.rm = TRUE), quantile(x, probs = prb, na.rm = TRUE)) 
	names(res)[1] <- "AM"
	return(res)
}