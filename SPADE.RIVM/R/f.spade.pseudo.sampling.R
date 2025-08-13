f.spade.pseudo.sampling <- function(spade.model, n.ppa = 100,
	prb = c(5, 10, 25, 50 , 75, 90, 95)/100, plot.dev = 4, dgts = 3, R.ok = FALSE,
	automatic.ok = TRUE,	spade.output.path = SPADE.OUTPUT.PATH, verbose = TRUE,
	multiple.output.name = NULL, colours.ok = TRUE, boot.dt.name = NULL, 
	bootstrap.ok = FALSE)
{
#----------------------------------------------------------
# f.spade.pseudo.sampling
#========================
# generates a pseudo sample based on spade.model and spade.dt.pred
# with n.ppa = number of replicates per person
# since every person is 2 times in pseudo.sample)
# the program uses /2
#----------------------------------------------------------
	if (is.character(spade.model)){
		spade.model.name <- spade.model
		output.name <- substring(spade.model.name,1,nchar(spade.model.name)-6)
		if (spade.model.name != "boot.model"){
			load(paste0(spade.output.path, "/",SPADE.FOLDERS[4], "/",
					spade.model, ".bin"),	.GlobalEnv)
		}
		spade.model <- get(spade.model.name,pos=1)
	} else
		spade.model.name <- as.character(substitute(eval(spade.model)))[2]
	if (!is.null(multiple.output.name)) {
		output.name <- multiple.output.name
		spade.model.name <- paste0(output.name,"_model")
	}
	clrs <- f.spade.clrs(colours.ok)
	dt.name <- spade.model$dt.name
	if (is.null(boot.dt.name))
		txt.dt.name <- dt.name
	else
		txt.dt.name <- boot.dt.name
	y.var.name <- spade.model$y.var.name
	sigma.b <- sqrt(spade.model$var.between.ia)
	sigma.w <- sqrt(spade.model$var.inner.ia)
	lambda <- spade.model$lambda
	model.type <- spade.model$model.type
	n.prb <- length(prb)
#------------------------------------------------------------------------------
#  replicates per individual
#------------------------------------------------------------------------------
#   spade.model$pseudo.sample contains the columns (2-part model, backtr. = 2)
#   id recDay sex age y.var.name spade.weights food.alpha food.beta 
#    spade times (= weights * n.ppa) food.fit
#------------------------------------------------------------------------------
	pred.dt <- spade.model$pseudo.sample
	pred.dt$id <- as.numeric(as.character(pred.dt$id)) # to ensure not a factor
	n.ps <- sum(pred.dt$spade.times)
#-------------------------------------------------------------
# Start of generating HI.pseudo with columns age HI freq amount
#-------------------------------------------------------------
	if (!bootstrap.ok)
		f.catSink(paste("f.spade.pseudo.sampling:\n   pseudo sample spade.ps has",
				n.ps,	"rows\n"))
	spade.ps <- pred.dt [rep(1:nrow(pred.dt), pred.dt$spade.times), ]
	dimnames(spade.ps)[[2]] <- names(pred.dt)
#-----------------------------------
# Habitual Amounts part (
# We start with HI, okay for 1-part, but these are  amnts in 2-part model
# Make the pseudo intakes on the linear scale and back-transform them
#-----------------------------------
	HI.pseudo <- data.frame(age = spade.ps[,"age"], HI = spade.ps[,"food.fit"])
	n.yrs <- length(unique(HI.pseudo$age))
	HI.pseudo$HI <- HI.pseudo$HI + rnorm(n.ps, 0, sigma.b)
	HI.pseudo$HI <- f.gauss.quad(HI.pseudo$HI, sigma.w, lambda, R.ok=R.ok)
#--------------------------------------------------
# In case episodical intakes, take the convolution
#--------------------------------------------------
	if (spade.model$formula.if != "no.if") {
		HI.pseudo$amount <- HI.pseudo$HI
		##		.Random.seed <- spade.model$Start.RSeed.BB
		if (model.type == "BCNfpBBcs")
			intake.prob <- data.frame(age=spade.ps$age, freq =
					rbeta(n.ps, spade.ps[,"food.alpha"], spade.ps[,"food.beta"]))
		else
			intake.prob <- data.frame(age=spade.ps$age, freq = f.logit.inverse(
					rnorm(n.ps, spade.ps[,"food.nu"], spade.ps[,"food.sigma"])))
		HI.pseudo$freq <- intake.prob$freq
		HI.pseudo$HI<- HI.pseudo$amount * HI.pseudo$freq
	}
	if (bootstrap.ok)
		return(HI.pseudo)
	if (spade.model$formula.if != "no.if") {
		spade.AM.amount.page <- tapply(HI.pseudo$amount, HI.pseudo$age, mean)
		spade.AM.freq.page <- tapply(HI.pseudo$freq, HI.pseudo$age, mean)
		# save in spade.model
		spade.model$spade.AM.amount.page <- spade.AM.amount.page
		spade.model$spade.AM.freq.page <- spade.AM.freq.page
	} else {
		spade.model$spade.AM.amount.page <- NULL
		spade.model$spade.AM.freq.page <- NULL
	}
	spade.HI.AM <- mean(HI.pseudo$HI)
	spade.HI.AM.page <- tapply(HI.pseudo$HI, HI.pseudo$age, mean)
# save in spade.model
	spade.model$spade.HI.AM <- spade.HI.AM
	spade.model$spade.HI.AM.page <- spade.HI.AM.page
	assign(spade.model.name, spade.model, pos = 1)
	save(list=spade.model.name,
		file=paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/", 
			spade.model.name,".bin"))
#---------------------------------------------------------------------
# preparations for making plots
#---------------------------------------------------------------------
	if (n.yrs == 1){
		plot.dev <- 0
		if (!bootstrap.ok)
			f.catSink(paste("\nf.spade.pseudo.sampling:",
					"only one year present, so no final plots are provided\n\n"))
	}
	sex.age.line <- paste0("\n ",	spade.model$sex.label.txt, " ; age ",
		spade.model$min.age, "-",spade.model$max.age, "  ")
	pseudo.line <- paste("\nper person",n.ppa,"simulated pseudo persons")
	ttl.h <- paste("Habitual intake distribution for ",y.var.name,
		" in ",txt.dt.name)
	ttl.a <- paste("Habitual amount distribution for ",y.var.name,
		" in ",txt.dt.name)
#--------------------------------------------------
# Plot 1
#--------------------------------------------------
# plot for Beta-Binomial model with fitted mean intake prob per age
# or plot for logit Normal model with fitted mean intake prob per age
	if (spade.model$formula.if != "no.if"){
		if (plot.dev[1] > 0) {
			freq.tbl <- f.HI2table(HI.pseudo[, c("age", "freq")], prob = prb)
			if (model.type == "BCNfpBBcs")
				ttl.freq <-paste("BB model: intake frequency distribution for ",
					y.var.name," in ", txt.dt.name, sex.age.line,pseudo.line)
			else
				ttl.freq <- paste("Logit-normal model: intake frequency",
					"distribution for ", y.var.name," in ",txt.dt.name, 
					sex.age.line,pseudo.line)
			if (is.null(spade.model$var.between.if))
				fitted.nu.if <- spade.model$fitted.nu.if[,"mu"]
			else {
				fitted.nu.if <- spade.model$fitted.nu.if
			}
			sam.if <- spade.model$sample.AM.freq.page
			f.age.distr.plot(NULL, freq.tbl$distr, yrs = freq.tbl$yrs,
				sample.age.mean = sam.if, fitted.nu =	fitted.nu.if,	prob = prb,	
				plot.dev = plot.dev, plot.type = "f", clrs = clrs, 
				spade.output.path =	spade.output.path, output.name = output.name,	
				main=ttl.freq,cex.main=0.75, smooth.ok = FALSE)
		}
#----------------------------------------------------------------------------
# PLOT 2 : the habitual amount distribution per age for the conditional HI's
#----------------------------------------------------------------------------
		sam.pos <- spade.model$sample.AM.pos.page
		if (plot.dev[1] > 0) {
# Note yrs are the ages in the sample so can be different from min.age:max.age 	
			amount.tbl <-	f.HI2table(HI.pseudo[, c("age", "amount")], prob = prb)
			f.age.distr.plot(NULL, amount.tbl$distr, yrs= amount.tbl$yrs,
				sample.age.mean=sam.pos, NULL, prob=prb,plot.dev=plot.dev,clrs=clrs,	
				spade.output.path=spade.output.path, output.name=output.name,
				main=paste(ttl.a, sex.age.line,pseudo.line), cex.main=0.75,
				smooth.ok = FALSE ,plot.type="amount")		 
		}
	}
#-------------------------------------------------------------------
# Plot 1 (or 3) Habitual intake plot 1-part model (or 2-part model)
#-------------------------------------------------------------------
if (plot.dev[1] > 0) {
	sam.all <- spade.model$sample.AM.page
	HI.tbl <-	f.HI2table(HI.pseudo[, c("age", "HI")], prob = prb)
	f.age.distr.plot(NULL, HI.tbl$distr, yrs = HI.tbl$yrs,
		sample.age.mean = sam.all, NULL, prob = prb,plot.dev=plot.dev, clrs = clrs,	
		spade.output.path=spade.output.path, output.name=output.name,
		main=paste(ttl.h, sex.age.line,pseudo.line), cex.main=0.75,
		smooth.ok= FALSE, plot.type = "HI")	
#---------------------------------------------------------------
# Notes
# 1) here age.classes may not be NULL, so create yrs.class
# 2) saving amounts and frequencies ONLY when no bootstrapping!
#---------------------------------------------------------------
	
	if (is.null(spade.model$age.classes)) {
		yrs.class <- sort(unique(HI.pseudo$age))
		if (length(yrs.class > 1))
			yrs.class <- c(min(yrs.class)-min(diff(yrs.class)),yrs.class)
	}
	else 
		yrs.class <- spade.model$age.classes
}
	## 20201010 	if (spade.model$formula.if != "no.if"){
	## 20201010 f.write.csv(f.HI2table(HI.pseudo,prob=prb,age.classes=yrs.class),	
	## 20201010 spade.output.path, filename=output.name,type="am")
	## 20201010 	f.write.csv(f.HI2table(HI.pseudo,prob=prb,age.classes=yrs.class),
	## 20201010 	spade.output.path,	filename=output.name,type="fr")
	## 20201010 	}
#---------------------------------------------------------
# Plot 3 Habitual intake plot (only in case 2 part model)
#---------------------------------------------------------
# Next lines not needed anymore 2021, March 08
#	f.catSink(paste(
#			"\nf.spade.pseudo.sampling:",
#			"\n          (weighted ) sample mean =",	round(spade.model$sample.AM,dgts),
#			"\n            mean habitual intakes =", round(mean(HI.pseudo$HI),dgts),
#			"\n"))
#	
# For 2-part model statistics for positive intakes/ habitual amount
#
	if (spade.model$formula.if != "no.if") {
		f.catSink(paste(
				"\nStatistics for only the positive intakes and habitual amounts",
				"\n         (weighted ) sample mean =", 
				round(spade.model$sample.AM.pos,dgts),
				"\n      mean pseudo sample amounts =",
				round(mean(HI.pseudo$amount),dgts),"\n"))
#
# Statistics for frequencies
#		cat("\nStatistics for intake frequencies\n")
		f.catSink(paste(
				"\n         (weighted ) sample mean =",
				round(spade.model$sample.AM.freq, dgts), "\n",
				"\n  pseudo sample mean probability =",
				round(mean(intake.prob$freq),dgts),"\n"))
	}		
	
	return(HI.pseudo)
}