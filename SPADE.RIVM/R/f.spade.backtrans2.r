f.spade.backtrans2 <-
	function (spadeModel2, HI.pseudo2 = NULL, output.name = NULL,
		EAR.names2 = NULL,  AI.names2 = NULL, UL.names2 = NULL, age.classes = NULL, 
		plot.dev = 1,	dgts = 3, dgts.distr = 0, 
		dgts.dri=2,	spade.output.path = NULL, R.ok = FALSE,colours.ok = TRUE,	
		distr.freq = NULL,	distr.amnt = NULL,	bootstrap.ok = FALSE, 
		subgroups.ok = FALSE, boot.dt.name = NULL, verbose = TRUE, 
		spade_INFO = spade_INFO, fun.name = "f.spade")
{
#------------------------------------------------------------------------
# f.spade.backtrans2 :  VERSION October 6, 2012
#
# f.spade.backtrans2 is f.spade.backtrans for simulated data and
# used in f.spade.backtrans for episodically intakes and in
# f.spade in case backtrans.nr == 2
# 
# f.spade.backtrans2 handles the back-transformation with all calculations 
# in case MC sampling or pseudo-sampling is used.
#
# This function covers
# 1) back-transformation inside f.spade and also after running f.spade
#    with f.spade.backtrans2(...) a back-transformation can be carried out
# 2) back-transformation inside f.spade.bootstrap without any output on
#    te screen (covered by bootstrap.ok == TRUE)
# 3) back-transformation of only intake amounts (frml.if=="no.if")
#    and of and both ia and intake frequency (frml.if != "no.if")
# 4) the case of age.classes or no age classes
# 5) the case of no.norms asked of the case of at least one norm needed
# 6) allows for co-variables (which is indicated by is.null(yyy), the result
#    of yyy.predict. In this case res.lmer is uses to predict on spade.dt.ia
#
# Structure of this function:
# 1) preparing the data and results of f.spade and preparing the output
#    depending on no.norms and at least one norm
# 2) back-transformation in case formula.if == "no.if" AND only age as covar.
#    ==in this case no simulations are needed exact solutions==
#    2.1 Calculations if no age.classes are needed
#    2.2 Calculations for age.classes
#    norms are allowed: two norms for EAR and UL, only 1 for AI
# 3) back-transformation in case formula.if != "no.if"
#    ==now simulations (PSEUDO POPULATION) are needed => no exact solutions==
#    Note for Beta-Binomial model simulation uses 
#    .Last_spade$Start.RSeed.BB and simulation is carried out here
#    Two types of PSEUDO POPULATION
#    a) only age as covariable: model based with n.ppa pseudo indiv per age
#    b) with other covariables: NCI type of back-transformation
#    Both approaches result in HI.dens
# 5) figures
# 6) output
#------------------------------------------------------------------------
# In f.spade.bootstrap
# 1rst call bootstrap.ok = FALSE (usual calc) && !is.null(boot.dt.name) 
#           return only the output table (therefore boot.dt.name is needed)
# 2nd  call in bootstrap cycle then bootstrap.ok = TRUERUE
#---------------------------------------------------------

# preparing selection on age and sex
	no.norms <- is.null(EAR.names2) & is.null(AI.names2) & is.null(UL.names2)
	width.old <- options()$width
	on.exit(options(width=width.old),add = TRUE)
	clrs <- f.spade.clrs(colours.ok)
	if (is.character(spadeModel2)){
		spadeModel2.name <- spadeModel2
		output.name <- substring(spadeModel2.name,1,nchar(spadeModel2.name)-6)
		if (spadeModel2.name != "boot.model")
			load(paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/",
					spadeModel2,".bin"), .GlobalEnv)
		spadeModel2 <- get(spadeModel2.name,pos=1)
	} else if (is.null(output.name)){
		output.name <- paste0("spade.",spadeModel2$y.var.name,".",
			substring(spadeModel2$sex.label,1,1),".", spadeModel2$min.age,".",
			spadeModel2$max.age0)
		spadeModel2.name <- paste0(output.name,"_model")
	} else
		spadeModel2.name <- output.name
	weights.name <- spadeModel2$weights.name
	if (is.null(HI.pseudo2))
		HI.pseudo2 <- spadeModel2$pseudo.sample
	sex.label <- spadeModel2$sex.label
	min.age <- spadeModel2$min.age
	max.age <- spadeModel2$max.age
	dt.name <- spadeModel2$dt.name
	if (is.null(boot.dt.name))
		txt.dt.name <- dt.name
	else
		txt.dt.name <- boot.dt.name
	y.var.name <- spadeModel2$y.var.name
	sex.age.line <- paste0("\n",	spadeModel2$sex.label.txt, " ; age ",min.age, "-",
		max.age, "  ")
	#
	# Next line is for the smoothing over years (ages), but only
	# for the OBSERVED ages
	#
	yrs <- as.numeric(names(spadeModel2$sample.AM.page))
	n.yrs <- length(yrs)
	if (is.null(age.classes))
		age.classes <- spadeModel2$age.classes
	if (is.null(age.classes)) {
		if (length(unique(yrs)) > 0)
			age.classes <- c(min(yrs)-min(diff(yrs)), yrs)
		else
			age.classes <- c(yrs-1,yrs)
	} 
	n.class <- length(age.classes) - 1
	n.ppa <- spadeModel2$n.ppa
	if (is.null(spade.output.path))
		spade.output.path <- spadeModel2$spade.output.path
#------------------------------------------
# take other variables from both models
#------------------------------------------
	dt.name.ia <- spadeModel2$dt.name.ia
	var.between.ia <- spadeModel2$var.between.ia
	var.inner.ia <- spadeModel2$var.inner.ia
	sigma.b <- sqrt(var.between.ia)
	sigma.w <- sqrt(var.inner.ia)
	lambda <- spadeModel2$lambda
	if (is.null(n.ppa))
		n.ppa <- spadeModel2$n.ppa
	dt.intake <- get(dt.name)
	dt.intake <- f.select(dt.intake, spadeModel2)
	assign("spade.dt.ia", dt.intake[dt.intake[, y.var.name] > 0, ], pos = 1)
	if (is.null(spadeModel2$prb))
		prb <- c(0.05, 0.25, 0.5, 0.75, 0.95)
	else
		prb <- spadeModel2$prb
	n.prb <- length(prb)
	n.pred <- n.prb+1
	if (is.null(spadeModel2$weights.name.orig)) {
		if (weights.name=="spade.weights")
			dt.intake$spade.weights <- rep(1,nrow(dt.intake))
	} else
		dt.intake$spade.weights <- dt.intake[, spadeModel2$weights.name.orig]
#------------------------------------------------------------------------
# Calculation of mean and percentiles per age class based on
# pseudo sampling densities in HI.pseudo2 with
# age in  HI.pseudo2$age
# Habitual Intakes in HI.pseudo2$HI
#--------------------------------------------------------------------------
	
	res.AM.class <- rep(-999, n.class)
	res.quant.class <- data.frame(matrix(rep(-999, n.class*n.prb), nrow = n.class))
#-----------------------------------------------
# Split HI.pseudo2$HI in age classes
#-----------------------------------------------
	HI.class <- 
		split(HI.pseudo2$HI, cut(HI.pseudo2$age,	age.classes, include = FALSE), 
			drop = TRUE)
	yrs.class <- split(yrs,cut(yrs, age.classes, include = FALSE), drop = TRUE)
#	for (ii in 1:n.class) {
#		res.AM.class[ii] <- mean(HI.class[[ii]])
#		res.quant.class[ii,] <- quantile(HI.class[[ii]],prb)
#	}
	res.AM.class <- do.call(what = rbind, args = lapply(HI.class,mean))
	res.quant.class <- do.call(what = rbind, 
		args =lapply(HI.class, quantile, prob = prb))
	output <- cbind(res.AM.class,res.quant.class)
	dimnames(output)[[2]] <- c("AM",paste0("P", 100* prb))
	if (n.yrs==1)
		dimnames(output)[[1]] <- paste0("(",yrs-1,",",yrs,"]")
	output <- data.frame(output)
#--------------------------------------------------------------------------
# Calculation of mean and percentiles per age in yrs
# based on the PSEUDO POPULATION
#--------------------------------------------------------------------------
	if (n.class < n.yrs) {
		HI.yrs <- split(HI.pseudo2$HI,cut(HI.pseudo2$age,c(-1,yrs),include = FALSE),
			drop = TRUE)
		output.nc <- cbind(matrix(sapply(HI.yrs,mean),ncol=1),
			t(sapply(HI.yrs, quantile, prb)))
		dimnames(output.nc)[[2]] <- 	c("AM",paste0("P", 100 * prb))
	} else
		output.nc <- data.frame(output)
	if (n.yrs==1) 
		dimnames(output.nc)[[1]] <- paste0("(", yrs-1, ",", yrs, "]")
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
	assign(paste0(output.name,"_HIpseudo"), HI.pseudo2, pos = 1)
	output <- f.spade.pseudo.calc(HI.pseudo2[, c("age", "HI")], dt.name = dt.name, 
		y.var.name = y.var.name, prb = prb,	EAR.names = EAR.names2, 
		AI.names = AI.names2, 
		UL.names = UL.names2, age.classes = age.classes,	output.name = output.name)
	if (n.yrs==1) 
		dimnames(output)[[1]] <- paste0("(", yrs-1, ",", yrs, "]")
	if (bootstrap.ok || !is.null(boot.dt.name)){
		# return output only in bootstrap cycle
		return(output)
	}
#--------------------------------------------------------------
# Plot 1 if n.class < n.yrs: plot 1 or plot 3 with class mean
# FINAL plot of f.spade with backtrans.n = 2
# earlier plots are made in f.spade (data and diagnostic plot)
# f.spade.pseudo.sampling
#--------------------------------------------------------------
	if (n.class < n.yrs) {
		if (plot.dev[1] > 0) {
			sam.mean <- spadeModel2$sample.AM.page
			if (spadeModel2$backtrans.nr == 1)
				ttll <- paste("\nwith on average",n.ppa,"simulated persons per age")
			else if (spadeModel2$backtrans.nr == 2)
				ttll <- paste("\n",n.ppa, "pseudo persons per person are simulated")
# Next check is needed since in f.spade4.bootstrap some times
# some age units are missing
			f.age.distr.plot(NULL, out.data = output.nc, yrs = yrs,
				sample.age.mean = sam.mean, fitted.nu = NULL,	prob = prb,	
				plot.dev = plot.dev, plot.type = "h", clrs = clrs,spade.output.path = 
					spadeModel2$spade.output.path, output.name = output.name,	
				main = paste("Habitual intake distribution for ", y.var.name,
					"in ", txt.dt.name, sex.age.line, ttll), cex.main = 0.75, 
				smooth.ok = FALSE,
				yrs.class=yrs.class,output=output[-1,])
		}  # End of plot 1
	}
	rm.exist(c("spade.dt.ia", "spade.dt.if"))
#--------------------------------------------
# Start summary of the final results
#--------------------------------------------
	if (plot.dev[1] == 4 & fun.name != "spade.supplement") 
		graphics.off()
	
	##	on.exit( if (sink.number()>0) sink(), add = TRUE)
	
	if (verbose) 
		wh2pr <- 1:3
	else
		wh2pr <- 3
	
	spade.mean <- mean(HI.pseudo2$HI)
	spade.age.mean <- mean(tapply(HI.pseudo2$HI, HI.pseudo2$age, mean))
	spade.HI.AM <- mean(HI.pseudo2$HI)
	qqq <- f.round.table(output, n.pred = n.pred,  dgts.distr = dgts.distr,
		dgts.dri = dgts.dri, print.ok = FALSE)
	
	for (ii_dev in wh2pr){ # loop for f.spade.final.stats
		f.spade.final.stats(spadeModelFS = spadeModel2, dtIntakeFS = dt.intake,
			output.name = output.name, where2print = ii_dev, R.ok = R.ok, 
			dgts=dgts, dgts.distr=dgts.distr,spade.HI.AM.page = tapply(HI.pseudo2$HI,
				HI.pseudo2$age, mean), spade.HI.AM = spade.HI.AM)	
		
		f.catSink(txt = paste0("\nspade output table for  ", y.var.name, "\n"),
			obj = qqq, width = 150, close = TRUE, wh = ii_dev)
		
		if ((!bootstrap.ok & is.null(boot.dt.name)) & !subgroups.ok){
			f.catSink(paste(
					"\nConfidence intervals: check first the plots and logbooks,",
					"\n                      next use f.spade.bootstrap.\n"), 
				close = FALSE, wh = ii_dev)
			f.catSink(.MESSAGE_FOLDERS,  wh = ii_dev)
		}
	}
	
	if (match("freq", names(HI.pseudo2), nomatch = 0) > 0 ){
		distr.amnt <- f.spade.pseudo.calc(HI.pseudo2[, c("age", "amount")], prb = prb,
			age.classes = age.classes)
		distr.freq <- f.spade.pseudo.calc(HI.pseudo2[, c("age", "freq")], prb = prb,
			age.classes = age.classes)
		output <- list(HI = output, frequency = distr.freq, amount = distr.amnt)
	}
	
	assign(paste0(output.name, "_table"), output,pos=1)
	save(list=paste0(output.name, "_table"), file =
			paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/", output.name,
				"_table.bin"))
	f.write.xlsx(output,	spade.output.path, output.name)
	
	# attention: do not remove _table, since this is imported by f.spade.bootstrap
	rm.exist(c(spadeModel2.name, paste0(output.name,"_HIpseudo")), pos = 1)
	rm.exist(".spade.plot.nr")
	return(invisible())
} 

