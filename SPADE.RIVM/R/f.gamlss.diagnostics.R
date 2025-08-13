#' Gives the diagnostics moments of a gamlss object
#' 
#' @param x output object of gamlss(...)
#' @param xvar numeric vector of the x var, age in our case
#'
#' @return text output with the first 5 moments of gamlss residuals which 
#' have to be equal to 

f.gamlss.diagnostics <- function(x, xvar = NULL, verbose, subgroups.ok, 
	bootstrap.ok) {
#
# Used in f.spade to write the diagnostics of gamlls to .Last_spade
#                 and to where2print in f.catSink
#
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)
 wh2pr <- wh2pr[["wh2pr"]]
	
	if (!is.gamlss(x)) 
		stop(paste("This is not an gamlss object", "\n", ""))
	if (is.null(x$residuals)) 
		stop(paste("There are no quantile residuals in the object"))
	
	residx <- suppressWarnings(resid(x))
	w <- x$weights
	xlabel <- if (!missing(xvar)) 
			deparse(substitute(xvar))
		else deparse(substitute(index)) 
	
	if (length(residx) == x$N) {
		fittedvalues <- if (is.null(fitted(x))) 
				fitted(x, "sigma")
			else fitted(x)
		if (is.null(xvar)) 
			xvar <- seq(1, length(residx), 1)
	}
	else {
		fittedvalues <- rep(if (is.null(fitted(x))) fitted(x, 
						"sigma") else fitted(x), w)
		xvar <- if (is.null(xvar)) 
				seq(1, length(residx), 1)
			else rep(xvar, w)
	}
	
	qq <- as.data.frame(qqnorm(residx, plot = FALSE))
	Filliben <- cor(qq$y, qq$x)
	m.1 <- mean(residx)
	m.2 <- var(residx)
	n.obs <- sum(w)
	m.3 <- sum((residx - m.1)^3)/n.obs
	m.4 <- sum((residx - m.1)^4)/n.obs
	b.1 <- m.3^2/m.2^3
	sqrtb.1 <- sign(m.3) * sqrt(abs(b.1))
	b.2 <- m.4/m.2^2
	
	res.gamlss.diag <- data.frame(
		check = c("mean", "variance", "coef. of skewness","coef. of kurtosis", 
			"Filliben_correlation_coefficient"), 
		rResiduals = c(m.1, m.2, sqrtb.1, b.2, Filliben),
		theory = c(0, 1, 0, 3, 1)
	)
	
	f.catSink("\n**************************************************************",
		where2print = wh2pr)
	if (identical(x$type, "Continuous")) {
		f.catSink(txt = paste("\n\t", "     Summary of the Quantile Residuals\n\n"),
			obj = res.gamlss.diag, where2print = wh2pr)
	}
	else {
		f.catSink(
			txt = paste("\n\t", "Summary of the Randomised Quantile Residuals\n\n"),
			obj = res.gamlss.diag, where2print = wh2pr)
	}
	f.catSink("**************************************************************\n",
		where2print = wh2pr)
	return(res.gamlss.diag)
}


