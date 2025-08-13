f.spade3.plot <- function (HI.pseudo.sample, output.calc = NULL, dt.name, 
	dt.work, y.var.name,	supp.var.name = NULL,	age.classes = age.classes, 
	weights.name = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, 
	colours.ok = colours.ok, plot.dev = plot.dev,	main = NULL, 
	spade.output.path = SPADE.OUTPUT.PATH, output.name, automatic.ok = TRUE)
{
#---------------------------------------------------------------------------
# f.spade3.plot :
#----------------
# function for plotting the final results of f.spade3
# for HI.pseudo.nonsu, HI.pseudo.su and HI.total
# plots
# the percentiles against age
# the densities of hi for plot.ages=c( 10, 20, 30, 40, 50) , default
# the cumulative disdtribution function of hi for ages 10, 20, 30, 40, 50
#---------------------------------------------------------------------------
# if (plot.dev == 4) no graphical device will be opened, since this is done
#                    in f.spade3 itself for the pdf files
#print(output.calc)
	
	### Change 26 May, 2021 no smoothing anymore
	### only.smooth.ok = FALSE removed from arguments
	only.smooth.ok <- SMOOTH.OK <- FALSE
	output.calc <- output.calc[-1,]
	clrs <- f.spade.clrs(colours.ok)
	n.prb <- length(prb)
	output.age <- f.spade.pseudo.calc (HI.pseudo.sample, y.var.name, prb=prb)
	yrs <- sort(unique(HI.pseudo.sample$age))
	if (!is.null(age.classes)){
		yrs.class <- split(yrs, cut(yrs, age.classes,include = FALSE), drop = TRUE)
		n.class <- length(yrs.class)
	} else
		n.class <- Inf
	
		if (!is.null(supp.var.name))
		dt.work[, y.var.name] <- dt.work[,y.var.name] + dt.work[,supp.var.name]
#--------------------------------------------------
# Plot 1
#--------------------------------------------------
	output.age <- output.age[-1,] # remove overall row  = first row
	if (plot.dev[1] > 0) {
		for (dev.ii in plot.dev) {
			if (dev.ii == 2 || dev.ii == 3)
				f.dev.on (dev.ii, spade.output.path, output.name)
			if (is.null(weights.name))
				mn.ui <- tapply(dt.work[,y.var.name], dt.work$age, mean)
			else {
				sort.age <- sort(unique(dt.work$age))
				mn.ui <- rep(-1, length(sort.age))
				for (ii in 1:length(sort.age))
					tmp.wm <- dt.work[dt.work[, "age"] == sort.age[ii], ]
					mn.ui[[ii]] <- weighted.mean(tmp.wm[,y.var.name], tmp.wm[, weights.name] )
					names(mn.ui) <- as.character(sort.age)
			}
			
			# added length(yrs) >  in order to  let work f.smooth smoothly
			if (length(yrs)>3 & SMOOTH.OK){  # no smooth anymore
				out.smooth <- f.smooth(output.age,yrs)
				SMOOTH.OK <- TRUE
			} else {
				SMOOTH.OK <- FALSE
				out.smooth <- NA
			}
			if (SMOOTH.OK){
				if (!only.smooth.ok) {
					range.output <- range(c(output.age, out.smooth , mn.ui), na.rm = TRUE)
					range.output[1] <- max(0,range.output[1], na.rm = TRUE)
				} else {
					range.output <- range(out.smooth, mn.ui)
					range.output[1] <- max(0,range.output[1], na.rm = TRUE)
				} 
			} else {
				range.output <- range(c(output.age, mn.ui), na.rm = TRUE)
				range.output[1] <- max(0, range.output[1], na.rm = TRUE)				
			}
			
			plot(c(min(yrs), max(yrs) + 2.5), range.output,	type = "n", xlab =
					"age", ylab = "habitual intake")
			title(main = main,	cex.main = 0.75)
			points(as.numeric(names(mn.ui)), as.numeric(mn.ui), col = "red")
			if (!only.smooth.ok) {
				lines(yrs, output.age[,"AM"],lty=1, col="red", lwd = 1.5)
				matlines(yrs, output.age[,-1], lty = 2, col = "black",lwd = 1.5)
				text(rep(max(yrs)+.5, n.prb), output.age[nrow(output.age),],
					label = names(output.age),	cex = 0.6, adj = 0)
			}
			legend("topleft", legend = c("sample mean per age", "model fit",
					"mean/percentiles"),
				col = c(clrs$red, clrs$red, clrs$black), pch = c(1, 0, 0),
				lty = c(0, 1, 2), lwd = c(0, 1.5, 1.5), cex = 0.75)
			if (SMOOTH.OK){
				lines(yrs, out.smooth[,"AM"],lty=1,col=clrs$red)
				matlines(yrs, out.smooth[,-1], lty = 2,col=clrs$green)
			}
			if (n.class < max(yrs)-min(yrs) + 1) {
#			print(output.calc)
#			print(n.prb)
				for (ii in 1:n.class){
					for (jj in 0:n.prb)
						lines(yrs.class[[ii]],rep(output.calc[ii,jj+1],
								length(yrs.class[[ii]])),	lwd=2, col=clrs$green)
				}
			}
			if (dev.ii == 2 || dev.ii == 3) graphics.off()
		}
		f.ask.return(automatic.ok)
	}
	return(invisible())
}