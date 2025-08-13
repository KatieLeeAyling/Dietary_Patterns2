#' Plots some QQ-plots and the final plot of f.spade.bootstrap a
#' 
#' @param boot.model list in f.spade.bootstrap with the settings and in 
#'                   between calculation results of the function
#'                   Default = NULL i.e. select interactively boot.array
#'                             which means boot.model -array - table
#' @param boot.array - a 3-dimensional array with 'depth' = 1 + n.boot and
#'                     where the first table is HI from the original data
#'                   - boot.array can also be a list with these 3 dim arrays 
#'                   Default = NULL i.e. select interactively boot.array
#'                             which means boot.model -array - table
#' @param boot.table - a list with 7 final tables: 
#'                     HI, LB, UB, boot_mean, boot_sd, bias and rel_bias
#'                   - or a list of these lists
#'                   Default = NULL i.e. select interactively boot.array
#'                             which means boot.model -array - table
#' @param data.name name of the original data, default = NULL, the name
#'                  comes from boot.model
#' @param spade.output.path string indicating the path to the spade output
#'                  Default spade.output.path = SPADE.OUTPUT.PATH
#' @param dgts integer indicating the number of digits in the model outcomes
#'        default dgts = 3 
#' @param dgts.distr integer number, digits in percentiles (default = 0)
#' @param dgts.dri integer  number, digits in percentages (default = 1) 
#' @param plot.dev integer, plot.dev = 0 no plots at all
#'                                   = 1 Screen
#                                    = 2 JPG (one plot per numbered file)
#                                    = 3 WMF (one plot per numbered file)
#                                    = 4 one pdf file (default)
#' @param colours.ok boolean to set colours (T, default) or gray scale (F)
#' 
#' @description f.spade.boot.plots should make the following QQ-plots of the
#' bootstrap results in boot_array for the over-all age.class and if
#' possible for the first and last age class. For each age class 4 qqplots
#' (if possible) are made: AM, Pmin(prb), P50 and Pmax(prb), if P50 is in the
#' middle of prb. 
#' Next, the habitual intakes for AM, Pmin(prb), P50 and Pmax(prb) as function
#' of age are plotted (per age and per age class) with LB and UB for the
#' age classes. Here, attention should be payed, for \code{f.spade3} and
#' \code{f.spade4}, since more variables are involved.
#' 
#' f.spade.boot.array can be used interactively or in a function.
#' 
#' f.spade.boot.array should work for each list in boot_array, for all possible
#' SPADE array's: f.spade - list is HI, LB and UB, f.spade3 is the same list
#' for each element in the list of 5 elements HI, HI_food_non_users, 
#' HI_food_supp_users, HI_supp_supp_users and HI_supp_users
#' 
#' @return Plots, saved in spade.output.path/1_plots/output.name_plots.... 
#' @examples 
#' See function f.spade.bootstrap
#' f.spade.boot.plots(boot.model = boot_model, boot.array = boot.array,
#'		boot.table = output.tables, plot.dev = plot.dev)
		
#' @export 
f.spade.boot.plots <- function(boot.model = NULL, boot.array = NULL, 
	boot.table = NULL, data.name = NULL, spade.output.path = SPADE.OUTPUT.PATH,
	dgts = 2, dgts.distr = 0, dgts.dri = 1, plot.dev = 4, x.legend = "topleft",
	colours.ok = TRUE, boot.dt.name = NULL,	add2model.name = NULL){
	#===========================================================================
	# INTERNAL FUNCTION to calculate the (weighted) mean per age
	#
	f.mean.per.age <- function(x, y.var.name, weights.name){
		#
		#         x = data.frame (data.dt) with the original data
		# data.mean = output data frame with two columns "age" and "correct.mean"
		#
		data.mean <- data.frame(age = yrs, correct.mean = 0)
		
		if (is.null(weights.name.in.call))
			data.mean$correct.mean <- as.vector(tapply(x[, y.var.name], 
					x[, "age"], mean, na.rm = TRUE))
		else 	for (ii in 1:nrow(data.mean)){
				w.name <- weights.name.in.call
				tmp <- x[x$age == data.mean[ii, "age"], c("age", y.var.name, w.name)]
				data.mean[ii, 2] <- weighted.mean(tmp[, y.var.name], w = tmp[, w.name])
			}
		return(data.mean)
	}
	#
	# INTERNAL FUNCTION to calculate the (weighted) mean per age
	#===========================================================================
	SPADE.FOLDERS <<- c("1_plots", "2_logbooks", "3_excel_tables", "4_r_binaries")
	
	#
	# If no model and array are given, select **interactively** the one file
	#
	
	if (is.null(boot.model) || is.null(boot.array) || is.null(boot.table)){
		interactive.ok <- TRUE
		bin.path <- paste0(spade.output.path, "/4_r_binaries")
		lst <- list.files(path = bin.path,	pattern="array")
		ans <- menu(lst, graphics = FALSE, 
			"Please, select an array; table/model will also be loaded (0 = STOP)")
		if (ans == 0) stop("You asked for stopping this function")
		output.name <- substring(lst[ans], 1, nchar(lst[ans]) - 10)
		# load the THREE bootstrap output binary files: _array, _model, _table
		for (type in c("_array", "_model", "_table"))
			load(paste0(bin.path, "/", output.name, type, ".bin"))
		boot.array <<- boot.array <- get(paste0(output.name, "_array"))
		boot.model <<- boot.model <- get(paste0(output.name, "_model"))
		boot.table <<- boot.table <- get(paste0(output.name, "_table"))
		
		output.name <- paste0("0_", output.name)
		
		rm(list = ls(pat = output.name))
	} else{
		output.name <- boot.model$output.name
		interactive.ok <- FALSE
	}
	#print(boot.table)
	#
	# Start with taking information from the boot model
	# In plot 1 : boot.array is needed for the 11-plots
	# In plot 2 : boot.tables is needed for the point estimates with CI (LB/UB)
	#
	if (is.null(data.name))
		dt.name <- boot.model$dt.name.original
	else
		dt.name <- data.name
	weights.name.in.call <- boot.model$weights.name.in.call
	yrs <- as.numeric(boot.model$obs.per.age$age)
	n.yrs <- length(yrs)
	n.pred <- 1 + length(boot.model$prb)
	n.class <- length(boot.model$age.classes) - 1 
	if (is.null(boot.model$fun.name))
		fun.name <- "f.spade"
	else 
		fun.name <-boot.model$fun.name
	if (fun.name != "f.spade4")
		y.var.name <- boot.model$y.var.name
	else 
		# attention, check further on if compound.name is available in the data
		y.var.name <- boot.model$compound.name
		
	if (is.list(boot.array)) {
		n.list <- length(boot.array)
		list.names <- names(boot.array)
	} else {
		n.list <- 1
		list.names <- "HI"
	}
	
	for (kk in 1:n.list) {
		if (n.list > 1){
			tb.array <- boot.array[[kk]]
			tb.table <- boot.table[[kk]]
			table.yrs <- boot.model$table.years[[kk]]
		} else {
			tb.array  <- boot.array
			tb.table  <- boot.table
			table.yrs <- boot.model$table.years # table for all years
		}
		
		# Compose first part of main.text for main title in plots
		main.text <- paste0(dt.name, " ", y.var.name, "  ", boot.model$sex.label.txt, 
			"  ", 		boot.model$min.age, "-", boot.model$max.age, "\n", list.names[kk])
		
		dmnms <- dimnames(tb.array[, , 1])
		dim.tb.array <- dim(tb.array)
		#
		# Define the qq-plots to show:
		# first two lines = overall mean and the lowest age class
		# last line = highest age class
		#
		if (dim.tb.array[1] >= 3)
			class2plot <- c(1, 2, n.class + 1)
		else
			class2plot <- 1:dim.tb.array[1]
		
		if (dim.tb.array[2] >= 4){
			if (sum(boot.model$prb ==  0.5) == 1){
				prb2plot <- c(1, 2, 1 + match(0.50, boot.model$prb), n.pred)
			} else{
				prb2plot <- c(1, 2, ceiling((n.pred - 1)/2) + 1, n.pred)
			}
		} else
			prb2plot <- 1:dim.tb.array[2]
		
		clrs <- f.spade.clrs(colours.ok)
		
#---------------------------------------------------------------------------
# Plot 1 : only QQplots of the output.tables
#---------------------------------------------------------------------------
		
		for (dev.ii in plot.dev) {
			if (dev.ii == 4)
				model.name <- output.name
			else 
				model.name <- paste0(output.name, "_plots")	
			for (ii in class2plot) {
				nr.plot <- 0
				f.dev.on (dev.ii, boot.model$spade.output.path, model.name)
				if (n.class > 1){
					par(mfrow=c(2,2))
					for (jj in prb2plot) {
						qqnorm(tb.array[ii,  jj, -1], cex.main = 1, 	main = paste0(main.text,
								"\n class =", dmnms[[1]][ii], " ", dmnms[[2]][jj]))
						qqline(tb.array[ii, jj, -1])
						nr.plot <- nr.plot + 1
					}
				} else {
					for (jj in prb2plot) {
						f.dev.on (dev.ii, boot.model$spade.output.path, model.name)
						par(mfrow=c(1,1))
						qqnorm(tb.array[1,jj, -1], cex.main=0.75,
							main=paste(main.text,
								"\nNormal QQ-plot\n", dmnms[[2]][jj], dmnms[[1]][1]))
						qqline(tb.array[1,jj, -1])
						nr.plot <- nr.plot + 1
					}
				}
			}
			# Only at the end, close all open jpg or wmf devices
		}
		
#---------------------------------------------------------------------------
# Plot 2 : Plot final result with curves over age and per age class and CI's
#---------------------------------------------------------------------------
		
		if (n.yrs == 1) {
			cat("\n\nf.spade.boot.plots: only one year present,",
				"so the final plots with age cannot be provided\n\n")
		}	else {
			for (dev.ii in plot.dev) {
				if (dev.ii == 4)
					model.name <- output.name
				else 
					model.name <- paste0(output.name, "_plots")	
				
				f.dev.on (dev.ii, boot.model$spade.output.path, model.name)
				par(mfrow=c(1,1))
				
				data.dt <- get(dt.name, pos = 1)
				data.dt <- f.select(data.dt, boot.model)
				#
				# f.spade4 is a little bit more complicated
				#
				if (fun.name=="f.spade4"  &	length( boot.model$yvar.names) > 1){
					if (kk == 1) {# HI is total
						data.dt["y.var4"] <- apply(data.dt[, boot.model$yvar.names], 1, sum)
					} else 
						data.dt["y.var4"] <- data.dt[, boot.model$yvar.names[kk-1]]
					data.mean <- f.mean.per.age(data.dt, "y.var4", weights.name.in.call )
				} else {
					# 20220608: bug fixed in case one component, and compound.name is NOT
			  #           in the data
					# check if y.var.name (= compound.name) is in data
			  if (is.na(match(y.var.name, names(data.dt))))
						y.var.name <- boot.model$y.var.name
					data.mean <- f.mean.per.age(data.dt, y.var.name, weights.name.in.call)
				}
				
				if (n.class > 1)
					y.range <- range(c(
							range(tb.table$HI[, 1:n.pred], na.rm = TRUE), 
							range(tb.table$LB[, 1:n.pred], na.rm = TRUE), 
							range(tb.table$UB[, 1:n.pred], na.rm = TRUE),
							range(table.yrs[, 1:n.pred], na.rm = TRUE)
						)) else
					y.range <- range(c(
							range(tb.table$HI[1:n.pred], na.rm = TRUE), 
							range(tb.table$LB[1:n.pred], na.rm = TRUE), 
							range(tb.table$UB[1:n.pred], na.rm = TRUE),
							range(table.yrs[1:n.pred], na.rm = TRUE)
						))
				plot(c(min(yrs), max(yrs) + 5), y.range, type = "n", main = main.text,
					xlab = "age",	ylab = "habitual intake", cex.main = 0.75)
#
# Next part is independent of formula.if
#        
				prb2plot <- prb2plot[-1] # Only three percentile smallest, P50, highest
				if (!is.null(boot.model$age.classes)) {
					yrs.class <- split(data.frame(age = yrs)[,1], 
						cut(data.frame(age = yrs)[,1], boot.model$age.classes, include = FALSE), 
						drop = TRUE)
					for (jj in prb2plot)
						for (ii in 1:n.class){
							if (n.class == 1){
								n.yrs <- length(yrs.class[[1]])
								polygon(c(yrs.class[[1]], rev(yrs.class[[1]])),
									c(rep(tb.table$UB[jj], n.yrs),	rep(tb.table$LB[jj], n.yrs)),
									border = NA, col = clrs$green)
								lines(yrs.class[[1]], rep(tb.table$HI[jj], n.yrs),
									lwd = 1.5, col = "black", lty = 1)
							} else {
								n.yrs <- length(yrs.class[[ii]])
								polygon(c(yrs.class[[ii]], rev(yrs.class[[ii]])),
									c(rep(tb.table$UB[1 + ii , jj], n.yrs),	
										rep(tb.table$LB[1+ ii, jj], n.yrs)),	border = NA,col = clrs$green)
								lines(yrs.class[[ii]], rep(tb.table$HI[1 + ii, jj], n.yrs),
									lwd = 1.5, col = "black", lty = 1)
							}
						}
				} else { # No age classes
					for (jj in prb2plot) {
						polygon (c(yrs, rev(yrs)), 
							c(tb.table$LB[-1, jj], rev(tb.table$UB[-1, jj])), 
							border = NA, col = clrs$green)
						lines(yrs, tb.table$HI[-1, jj], lwd = 1.5, lty = 1, col = "black")
					}
				}
				## Plot the percentiles per year
				# yrs is determined here directly from the table to be plotted
				# to be plotted to avoid problems. 
				# The right hand side gsub eliminates the left hand side of the interval in
				# rownames(table.yrs)[[1]][-1] and then the other gsub eliminates the "]"
				yrs <- rownames(table.yrs)[-1]
				yrs <- as.numeric(gsub("\\]", "", gsub("\\(([0-9]+)," , "", yrs)))
				matlines(yrs,  table.yrs[-1, prb2plot], lty  = 1, col = clrs$red)
				## Plot AM of original model
				if (colours.ok) {
					lines(yrs, table.yrs[-1, 1], lwd = 1.5, col = clrs$red)
					text(boot.model$max.age + 0.5, table.yrs[nrow(table.yrs),"AM"],
						label = "AM", cex = 0.6, adj = c(0,0), col=clrs$red)	
				} else {
					lines(yrs,table.yrs[,1], lwd=1.5,col = clrs$red)
					text(boot.model$max.age + 0.75, table.yrs[nrow(table.yrs),"AM"],
						label = " AM", cex = 0.6, adj = c(0,0), col = clrs$red)
				}
				
				text(rep(boot.model$max.age + 0.75, length(prb2plot)),
					table.yrs[nrow(table.yrs), prb2plot],	label =
						paste0("P", 100 * boot.model$prb[prb2plot - 1]), cex = 0.6, adj = c(0,1))
				abline (h = 0)
				
				# Plot (weighted) means
				if (!( length(grep("spade3", fun.name)) == 1 && kk > 1) ){
					points(data.mean[, "age"], data.mean[, "correct.mean"], col = "red")
					legend( x= x.legend,  legend = c("(weighted) mean observed intakes", 
							"HI (per age unit)", "HI (per age class)", "confidence interval"), 
						lty = c(NA, 1, 1, 1),  
						cex = 0.80, pch = c("o", NA, NA, NA), lwd = c(NA, 2, 2, 4),	
						col = c(clrs$red, clrs$red, "black", "green"))
				} else { 
					# fun.name == "spade3" & kk > 1, complicated, not yet implemented
					# in this case the data should be split to calculate the 
					# weighted mean intake per age for nonUsers and users of supplement
					# not implemented, since priority: writing the manual 20210510
					legend( x= x.legend,  legend = c(
							"f.spade3: (weighted) mean observed intakes not plotted", 
							"HI (per age unit)", "HI (per age class)", "confidence interval"), 
						lty = c(NA, 1, 1, 1), cex = 0.80, pch = c(" ", NA, NA, NA), 
						lwd = c(NA, 2, 2,4),	col = c(clrs$red, clrs$red, "black", "green"))
				}
			}					
		}
	} # end of kk - loop of array list
	
	if (plot.dev==2 || plot.dev==3)	f.dev.off()
	if (interactive.ok && plot.dev == 4) f.dev.off()
	return(invisible())
}