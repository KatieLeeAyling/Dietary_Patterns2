#' This function plots the habitual intakes / amounts/ freqs as function 
#' of \code{age}
#' 
#' @param sim.data  matrix or dataframe with ages and intakes/amounts/freqs
#' @param out.data  output table with age classes and precentile values, in 
#'        \code{f.spade} it is the version without age classes.
#' @param yrs vector of years to be plottedm often yes2predict, which stands
#'            for the years present in the use data
#' @param sample.age.mean vector with (weighted) mean per age
#' @param fitted.nu vector with the predicted mean intake as function of age
#'        on the back-transformed scale ((??Why not fitted.mu??)
#' @param prob quantiles in out.data
#' @param plot.dev as usual, see \code{f.spade}, lines 56-60
#' @param plot.type type of plot : 
#'   habitual intakes ("habitual"or "h" / amounts ("amount", "a") /
#'   frequencies ("frequency", "f")
#' @param clrs palet with colours (or gray scale)
#' @param spade.output.path string with the \code{spade.output.path}
#' @param output.name string with the output name
#' @param main string with the main text of the plot
#' @param cex.main cex value for the main text
#' @param smooth.ok boolean default smooth.ok = FALSE, to avoid errors
#' @param yrs.class vector with age classes
#' @param output the SPADE output table / matrix
#' 
#' @details 
#' This function is used in a number of SPADE functions to plot the results
#' of the habitual intakes/habitaul amounts/frequencies as a function of age.
#' The results can be also smoothed with argument \code{smooth.ok}.
#' This function is used in SPADE functions \code{f.HI2table}, 
#' \code{f.spade.backtrans}, \code{f.spade.backtrans2}, \code{f.spade.multiple},
#' \code{f.spade.pseudo.sampling}, \code{f.spade.supplement}.      
#' 
#' @return default plots in the pdf output file in spade.output.path subfolder
#' \code{1_plots}
#' 
#' @examples 
#' === f.spade.backtrans.nr
#' f.age.distr.plot(NULL, out.data = output.nc, yrs = yrs,
#'				sample.age.mean = sam.mean, fitted.nu = NULL,	prob = prb,	
#'				plot.dev = plot.dev, plot.type = "h", clrs = clrs,spade.output.path = 
#'					spadeModel2$spade.output.path, output.name = output.name,	
#'				main = paste("Habitual intake distribution for ", y.var.name,
#'					"in ", txt.dt.name, sex.age.line, ttll), cex.main = 0.75, 
#'				smooth.ok = FALSE,
#'				yrs.class = yrs.class, output = output[-1, ])
#' @export

f.age.distr.plot  <- function(sim.data, out.data = NULL,yrs = NULL,
	sample.age.mean, fitted.nu = NULL,	prob,	plot.dev, plot.type, clrs = clrs,
	spade.output.path, output.name,	main = NULL, cex.main = 1, smooth.ok = FALSE,
	yrs.class = NULL, output = NULL)
{
#---------------------------------------------------------------------------
# f.age.distr.plot
# for plotting the intake disitributions (freq,amount,habitual) per age
# used by f.spade.backtrans / f.spade.pseudosampling / f.spade3
#
# INPUT
#        sim.data = matrix or data.frame met age en intakes
#        out.data = output matrix (table with age classes and AM/percentiles)
# sample.age.mean = vector with mean per age
# 			fitted.nu = fitted mean as function of age
#          	 prob = prob for quantiles of distribution
#        plot.dev = plot.dev from 
#            type = type of plot : habitual intake or amounts, frequencies
#            clrs = colours for plot
# spade.output.path, output.name,main,cex.main as usual
#---------------------------------------------------------------------------
	rage <- as.numeric(names(sample.age.mean))
	# At least 5 years are needed for smoothing results (added 20050607)
	if (length(rage) < 5)
		smooth.ok <- FALSE # since nothing to smooth
	if (is.null(out.data)) {
# for backtrans = 1 (2-part) or backtrans.nr = 2 with pseudo sample
		if (is.null(yrs))
			yrs <- as.numeric(dimnames(sim.data)[[2]])
		if (is.matrix(sim.data)){
			data.mean <- apply(sim.data, 2, mean)
			data.quant <- apply(sim.data, 2, quantile, prob = prob)
			data.dt <- data.frame(t(rbind(data.mean, data.quant)))
		} else if (is.data.frame(sim.data)) {
			rage <- sort(unique(sim.data[ ,1]))
			data.mean <- as.vector(tapply(sim.data[ ,2], sim.data[ ,1], mean))
			data.quant <- tapply(sim.data[, 2], sim.data[ ,1], uantile, prob = prob)
			data.quant <- data.frame(
				matrix(unlist(data.quant), ncol = length(prob), byrow = TRUE))
			data.dt <- cbind(data.mean, data.quant)
		} 		
		names(data.dt) <- c("AM", paste0("P", prob))
		if (smooth.ok) {
			smooth.dt <- f.smooth(data.dt, rage)
			y.rng <- range(c(range(data.dt, na.rm = TRUE), range(smooth.dt),
					range(sample.age.mean, na.rm = TRUE)))
		} else 
			y.rng <- range(c(range(data.dt, na.rm = TRUE),
					range(sample.age.mean, na.rm = TRUE)))		
	} else {
# for backtrans.nr = 1 with output.nc exact or Monte Carlo
		data.dt <- out.data
		if (smooth.ok){
			out.data <- as.data.frame(out.data)
# In case missing ages and backtrans.nr = 1 there is a small problem
# since out.data has all years (made by f.spade.backtrans)
#	and yrs the observed years. Therefore the next correction is made
			if (nrow(out.data) > length(yrs))
				yrs <- min(yrs) : max(yrs)
			smooth.dt <- try(f.smooth(out.data, yrs), silent = TRUE)
		}
		y.rng <- range(out.data, sample.age.mean, na.rm = TRUE)
	}
	legend.place = "topleft"
	if (plot.type == "habitual" || substring(plot.type,1,1) == "h") {
		ylab.txt <- "habitual intake"
#		legend.place="bottomright"
	}	else if (plot.type == "amount" || substring(plot.type,1,1) == "a") {
		ylab.txt <- "habitual amount"		
#		legend.place="bottomright"
	} else if (plot.type == "frequency" || substring(plot.type,1,1) == "f"){
		y.rng = c(0, 1.4)
		ylab.txt <- "intake frequency"
		legend.place <- "topleft"
	} else
		ylab.txt<- "habitual intake"
	x.rng <- range(c(rage,yrs))
	x.rng <- c(x.rng[1]  -2, x.rng[2] +  5.5)
	for (dev.ii in plot.dev){
		f.dev.on(dev.ii, spade.output.path, output.name)
		plot(c(x.rng[1], x.rng[2]), y.rng, type = "n", xlab = "age", ylab = ylab.txt,
			main = main, cex.main = cex.main)
		if (!is.null(fitted.nu)){
			if (length(fitted.nu) > length(yrs))
				yrs.nu <- min(yrs):max(yrs)
			else
				yrs.nu <- yrs
			lines(yrs.nu,  fitted.nu, lwd = 1.8, col = clrs$red)
		} else if (length(yrs) == nrow(data.dt)){
			lines(yrs, data.dt[,1], lwd = 1.8, lty = 1, col=clrs$red)
		} else 
			smooth.ok <- FALSE
		#=====================================================================
		# Still to be resolved  7-2-2017
		#=====================================================================
#		if (!is.null(yrs.class)){
#			n.class <- length(yrs.class)
#			for (ii in 1:n.class){
#				for (jj in 2:(length(prob)+1))
#					lines(yrs.class[[ii]], rep(output[ii, jj],
#							length(yrs.class[[ii]])),	lwd = 2, col = clrs$green)
#			}
#		}
		if (smooth.ok) {
			matlines(yrs, as.matrix(smooth.dt), lwd = 1.5, lty = 4, col = clrs$blue)
			matlines(yrs, data.dt[, -1], lwd = 1.5, lty = 2,  col = clrs$black)
			text(rep(max(yrs) + 1, ncol(smooth.dt)), smooth.dt[nrow(smooth.dt), ],
				labels=names(smooth.dt), cex = 0.6, adj = 0)
			if (!is.null(legend.place))
				legend(legend.place, legend = c("sample mean per age", "model fit",
						"mean/percentiles", "smoothed mean/percentiles"),
					col = c(clrs$red, clrs$red, clrs$black, clrs$blue), pch = c(1, 0, 0, 0),
					lty = c(0, 1, 2, 2), lwd = c(0, 1.5, 1.5, 1.5), cex = 0.75)
		} else {
			text(rep(max(yrs) + 0.5, ncol(data.dt)), data.dt[nrow(data.dt),],
				labels=c("AM", paste0("P", prob)), cex = 0.6, adj = 0)
		}
		points(as.numeric(names(sample.age.mean)),sample.age.mean,col=clrs$red)
		if (!smooth.ok){
			matlines(yrs, data.dt[,-1], lwd = 1.5, lty = 2,  col = clrs$black)
			if (!is.null(legend.place)){
				legend(legend.place, legend = c("(weighted) sample mean per age", 
						"model fit",	"percentiles"),
					col = c(clrs$red, clrs$red, clrs$black), pch = c(1, 0, 0),
					lty = c(0, 1, 2), lwd = c(0, 1.5, 1.5), cex = 0.75)
			}
		}
		if (dev.ii == 2 || dev.ii == 3) graphics.off()	
	}
	return(invisible())
}
