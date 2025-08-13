#' Checks if data is a tibble 
#' 
#' @param x data.frame or tibble
#'
#' @return boolean
#' 
#' @examples 
#' f.is.tibble(data.frame(one = c(1,1), two = c(2,2)))
#' #FALSE
#' @export
f.is.tibble <- function (x) {
	inherits(x, "tbl_df")
}



