#' Compares the observated (weighted) mean with the mean of the HIs 
#' 
#' @param sample.stats is a list with numerics or (if not a list) 
#'                     the (weighted) observed mean
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.comparison.means <- function (sample.stats, HIdata, y.var.name, 
	weights.name = NULL, dt.pop = NULL, digits, where2print = 3)
{
	if (is.data.frame(HIdata))
		HI.mean <- mean(HIdata[, "HI"])
	else if (is.numeric(HIdata) & length(HIdata) == 1)
		HI.mean <- HIdata
	if (is.list(sample.stats))
		if (!is.null(sample.stats$w.sample.AM))
			orig.mean <-  sample.stats$w.sample.AM
		else
			orig.mean <-  sample.stats$sample.AM
	else if (is.numeric(sample.stats) & length(sample.stats) == 1)
		orig.mean <- sample.stats
	
# 20210305 NExt three lines are not used since always spade.weights present
# or with weights or with only ones.
#	if (!is.null(weights.name) & length(unique()))
#		f.catSink(txt = paste("\n Survey weights         : ", weights.name, "\n"),
#			wh = where2print)
	if (!is.null(dt.pop))
		f.catSink("\n Post stratification by : dt.pop\n",	wh = where2print)
# Do not print next lines
#	if (is.null(weights.name) & is.null(dt.pop))
#		f.catSink("\n No survey weights or post stratification involved\n",
#			wh = where2print)
# Attention: unname removes the column name 
	res <- unname( data.frame (
			res = c(
				round(orig.mean, digits = digits),
				round(HI.mean, digits = digits), 
				round(100*(HI.mean - orig.mean)/orig.mean, digits = 1)), 
			P   = c(" "," ","%")))
	row.names(res) <- c("      Mean of (weighted) observed intakes", 
		"      Mean of habitual intakes", "      Percentage of difference")
	f.catSink(obj = res, wh = where2print, digits = digits) 
	
	return(invisible())
}