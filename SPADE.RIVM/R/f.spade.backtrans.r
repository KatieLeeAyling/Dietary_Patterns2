f.spade.backtrans <-
	function (spade.model, output.name = NULL, yrs2predict = NULL,
		dt.pop = spade.dt.pop, EAR.names = NULL, AI.names = NULL, UL.names = NULL, 
		age.classes = NULL, 
		plot.dev = 4, dgts = 3, dgts.distr = 0, dgts.dri = 2, automatic.ok = TRUE, 
		eps.prob = 0.0001, eps.norm = 0.0001, weights.name = NULL, colours.ok = TRUE, 
		boot.dt.name = NULL, fun.name = "spade", verbose = TRUE, 
		spade.output.path = SPADE.OUTPUT.PATH, R.ok = FALSE, bootstrap.ok = FALSE)
{
#------------------------------------------------------------------------
# f.spade.backtrans :  VERSION February 9, 2011
#
# This function covers
# 1) backtransformation inside and outside f.spade
# 2) backtransformation inside f.spade.bootstrap with demands for
#    very sparse output (covered by bootstrap.ok = TRUE)
# 3) backtransformation of only intake amounts ("no.if")
#    and of and both ia and intake frequency (!no.if")
# 4) the case of age.classes or no age classes
# 5) the case of no.norms asked or the case of at least one norm needed
#
# Structure of this function:
# 1) preparing the data and results of f.spade and preparing the output
#    depending on no.norms and at least one norm
# 2) backtransformation in case formula.if = "no.if"
#    ==in this case no simulations are needed exact solutions==
#    2.1 Calculations if no age.classes are needed
#        ==in this case we suppose no norms (can be programmed)==
#    2.2 Calculations for age.classes
#        norms are allowed: two norms for EAR and UL, only 1 for AI
# 3) backtransformation in case formula.if != "no.if"
#    ==now simulations are needed no exact solutions==
#    Note for Beta-Binomial model simulation uses 
#    .Last_spade$Start.RSeed.BB and simulation is carried out here
# 4) figures
# 5) output
#------------------------------------------------------------------------
# In f.spade.bootstrap
# 1rst call bootstrap.ok = FALSE (usual calc) && !is.null(boot.dt.name) 
#           return only the output table (therefore boot.dt.name is needed)
# 2nd  call in bootstrap cycle then bootstrap.ok = TRUE
#---------------------------------------------------------
# preparing selection on age and sex
#---------------------------------------------------------
	#EAR.distr <- EAR.vc <- NULL # NOT USED
	if (verbose)
		wh2pr <- 1:3
	else
		wh2pr <- 3
	
	clrs <- f.spade.clrs(colours.ok)
#-----------------------------------------------------------------------  
# Attention: do not change this sequence, since the bootstrap would not
# work any more!
#-----------------------------------------------------------------------
	if (!automatic.ok) plot.dev <- 1
	no.norms <- is.null(EAR.names) & is.null(AI.names) & is.null(UL.names)
	if (!no.norms){
		nn.EAR <- length(EAR.names)
		if (nn.EAR > 2)
			stop("f.spade.backtrans: maximum 2 EAR norms allowed")
		nn.AI <- length(AI.names)
		if (nn.AI > 2)
			stop("f.spade.backtrans: maximum 1 AI norm allowed")
		nn.UL <- length(UL.names)  # Numbers of EARs, AI, ULs
		if (nn.UL > 2)
			stop("f.spade.backtrans: maximum 2 UL norms allowed")
		#-----------------------------------------------------------------
		# normAI.start is indicator for
		#	removing old *_AI2.csv file normAI.start = TRUE and write new one
		# appending to existing *_AI2.csv file if normAI.start = FALSE
		#-----------------------------------------------------------------
		normAI.start <- TRUE 
		AI2fln <- paste0(spade.output.path, "/", SPADE.FOLDERS[3], "/",
			output.name, "_AI2.csv")
	}
	clrs <- f.spade.clrs(colours.ok)
	if (is.character(spade.model)){
		spade.model.name <- spade.model
		output.name <- substring(spade.model.name,1,nchar(spade.model.name)-6)
		if (spade.model.name != "boot.model")
			load(paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/",
					spade.model,".bin"), .GlobalEnv)
		spade.model <- get(spade.model.name,pos=1)
	} else if (is.null(output.name)){
		output.name <- paste0("spade.",spade.model$y.var.name,".",
			substring(spade.model$sex.label,1,1),".", spade.model$min.age,".",
			spade.model$max.age0)
		spade.model.name <- paste0(output.name,"_model")
	} else
		spade.model.name <- paste0(output.name,"_model")
	sex.label <- spade.model$sex.label
	min.age <- spade.model$min.age
	max.age <- spade.model$max.age
	dt.name <- spade.model$dt.name
	n.yrs <- length(yrs2predict)
	if (is.null(boot.dt.name))
		txt.dt.name <- dt.name
	else
		txt.dt.name <- boot.dt.name
	y.var.name <- spade.model$y.var.name
	sex.age.line <- paste0("\n ",	spade.model$sex.label.txt, " ; age ",
		min.age, "-",	max.age)
	if (n.yrs==1) {
		plot.dev <- 0
		if (verbose & !bootstrap.ok)
			f.catSink(paste("\nf.spade.backtrans: only one year present,",
					"so no final plots with age are provided\n\n"))
	}
# Next lines are needed in f.spade.bootstrap case backtrans.nr==1
	if (is.null(age.classes))
		age.classes <- spade.model$age.classes
	if (is.null(age.classes)) 
		age.classes <- c(yrs2predict[1]- 1, yrs2predict)
	n.class <- length(age.classes) - 1
	
	if (is.null(spade.model$var.between.if))
		BB.pars <- spade.model$fitted.nu.if[,c("alpha","beta")]
#------------------------------------------
# take other variables from both models
#------------------------------------------
	dt.name.ia <- spade.model$dt.name.ia
	var.between.ia <- spade.model$var.between.ia
	var.inner.ia <- spade.model$var.inner.ia
	sigma.b <- sqrt(var.between.ia)
	sigma.w <- sqrt(var.inner.ia)
	lambda <- spade.model$lambda
	n.ppa <- spade.model$n.ppa
	dt.intake <- get(spade.model$dt.name)
	dt.intake <- f.select(dt.intake,spade.model)
	if (sum(names(dt.intake)==spade.model$weights.name.orig)==0) {
		dt.intake$spade.weights <- rep(1,nrow(dt.intake))
		weights.name <- "spade.weights"
	} else
		dt.intake$spade.weights <- dt.intake[, spade.model$weights.name.orig]
#---------------------------------------------
# Initiation objects for norm: EAR / AI / UL
# Initiation res.ear3 = estimated by simulation and fixed norm EAR.names[1]
# Initiation res.ear4 = estimated by simulation and probabilistic norm
#---------------------------------------------
	
	if (!no.norms) {
		# norm.xy is the list of nrm.xy splitted in the age classes
		norm.EAR1 <- norm.EAR2 <- norm.AI <- norm.UL1 <- norm.UL2 <- NULL
		res.ear1 <- res.ear2 <-	res.ai <- res.ul1 <- res.ul2 <- NULL
#--------------------------------------------
# Make age.classes for EAR's AI and UL's
# norm.EAR1 is for R calculations in classes
# nrm.11 is for Fortran calculation: vector (deze zijn er niet meer 210213)
#--------------------------------------------
#===========================================================================
# INTERNAL Function to prepare the dri.EAR1 ...                        START
#===========================================================================	
		f.prepare.norm <- function (dri.name, yrs2p = yrs2predict, 
			age.class = age.classes){
			if (exists(dri.name)) {
				tmp.dri <- get(dri.name, pos = 1)
				if (!is.na(match(y.var.name, names(tmp.dri)))) {
					tmp.dri <- tmp.dri[, c("age", y.var.name)]
					tmp.dri[,2] <- as.numeric(as.character(tmp.dri[,2]))
					lst <- match(yrs2p, tmp.dri[, "age"])
					if (sum(is.na(lst)) > 0)
						stop("f.spade.backtrans: still ages missing in ", dri.name)
					tmp.dri <- tmp.dri[lst[!is.na(lst)],]
					tmp.dri.class <- split(tmp.dri,
						cut(tmp.dri[, "age"], age.class, include = FALSE), drop = TRUE)
					return(tmp.dri.class)
				}
			}
		}
#===========================================================================
# INTERNAL Function to prepare the norm.tables                           END
#===========================================================================			
		#-----------------------------------------
		# EAR
		#-----------------------------------------
		switch(nn.EAR,
			{
				norm.EAR1 <- f.prepare.norm(dri.name = EAR.names[1])
				res.ear1 <- data.frame (EAR1 = rep(NA, n.class), EAR1.p = rep(NA, n.class))
			}, 
			{
				norm.EAR1 <- f.prepare.norm(dri.name = EAR.names[1])
				res.ear1 <- data.frame (EAR1 = rep(NA, n.class), EAR1.p = rep(NA, n.class))
				norm.EAR2 <- f.prepare.norm(dri.name = EAR.names[2])
				res.ear2 <- data.frame (EAR2 = rep(NA, n.class), EAR2.p = rep(NA, n.class))
			}		
		)
		#-----------------------------------------
		# AI
		#-----------------------------------------
		if (nn.AI == 1){
			norm.AI <-	f.prepare.norm(dri.name = AI.names)
			res.ai <- data.frame (AI = rep(NA, n.class), AI.p = rep(NA, n.class))
		}            
		#-----------------------------------------
		# UL
		#-----------------------------------------
		switch(nn.UL,
			{
				norm.UL1 <- f.prepare.norm(dri.name = UL.names[1])
				res.ul1 <- data.frame (UL1 = rep(NA, n.class), UL1.p = rep(NA, n.class))
			}, 
			{
				norm.UL1 <- f.prepare.norm(dri.name = UL.names[1])
				res.ul1 <- data.frame (UL1 = rep(NA, n.class), UL1.p = rep(NA, n.class))
				norm.UL2 <- f.prepare.norm(dri.name = UL.names[2])
				res.ul2 <- data.frame (UL2 = rep(NA, n.class), UL2.p = rep(NA, n.class))
			}		
		)
	}		
#-----------------------------------------------------------------------------
# SPADE.team decission: this is not vailable in  SPADE.RIVM version 4.x.yz 
#-----------------------------------------------------------------------------		
#		if (!is.null(EAR.distr)&!is.null(EAR.vc)){
#			res.ear1 <- cbind(res.ear1,data.frame (EAR1.sim.p=rep(NA,n.class),
#					EAR1.prob.p=rep(NA,n.class)))
#		} else if (!(is.null(EAR.distr)&is.null(EAR.vc)))
#			stop("Both EAR.distr and EAR.vc should be given.")
#-------------------------------
	
	prb <- spade.model$prb
	if (is.null(prb))
		prb <- c(0.05, 0.25, 0.5, 0.75, 0.95)
	n.pred <- 1 +length(prb)
#--------------------------------------------------------------------------
# Start backtransformation in case of daily intakes frml.if == "no.if"
#--------------------------------------------------------------------------
	if (sex.label == "both")
		dt.pop$pop.both <- dt.pop$pop.male + dt.pop$pop.female
	lst <- match(yrs2predict, dt.pop[, "age"], nomatch = 0)
	if (sum(lst == 0) > 0){
		f.catSink("\nThe following years are missing in dt.pop:\n", 
			obj = yrs2predict[lst == 0])
		stop("f.spade.backtrans: please, check dt.pop")
	}
	dt.pop <- dt.pop[lst,]
	pop.label <- paste0("pop.",sex.label)
	if (n.class <= n.yrs && n.yrs > 1) {
		age.classes <- age.classes[age.classes <= max.age]
		age.classes <- age.classes[age.classes >= min.age - 1]
		npop <- split(dt.pop[, pop.label],
			cut(dt.pop[,1],age.classes,include = FALSE),	drop = TRUE)
	}  
	
	ttl.h <- paste("Habitual intake distribution for  ",y.var.name,
		"\nin ",txt.dt.name)
	ttl.f <- paste("Intake frequency distribution for  ",y.var.name,
		"\nin ",txt.dt.name)
	ttl.a <- paste("Habitual amount distribution for  ",y.var.name,
		"\nin ",txt.dt.name)
	
#--------------------------------------------------------------------------
# Start of back-transformations in case of DAILY intakes
# the structure is a matrix with 
# - rows are years
# - columns are yrs2predict - nu (transformed scale) mu (original scale)
#--------------------------------------------------------------------------
	if (spade.model$formula.if == "no.if"){
		yyy <- spade.model$fitted.nu.ia
		res.quant <- outer(qnorm(prb, 0, sigma.b), yyy, "+")
		res.quant.yrs <- apply(res.quant, 2, f.gauss.quad, sigma.w,lambda,R.ok=R.ok)
		res.AM.yrs <- f.gauss.quad(yyy, sqrt(var.between.ia + var.inner.ia), lambda,
			R.ok=R.ok)
		output <- t(rbind(res.AM.yrs,res.quant.yrs))
		dimnames(output) <- list(as.character(yrs2predict),
			c("AM",paste0("P",prb)))
		output.nc <- output
		dt.yyy <- data.frame(age = yrs2predict, yyy = yyy, mean = res.AM.yrs)
		if (max.age - min.age > 0){		
			yrs.class <- split(dt.yyy[,1], cut(dt.yyy[, 1],
					c(min(yrs2predict) - min(diff(yrs2predict)), yrs2predict), 
					include = FALSE), drop = TRUE)
		} else {
			yrs.class <- NULL
		}
		dimnames(output) <- list(names(yrs.class),c("AM",paste0("P", 100 * prb)))
		spade.HI.AM.page <- res.AM.yrs
		
		# If there are missing ages in the sample, AND if there is no population data
		# and no survey weights, dt.pop is constructed only for the available
		# ages to reflect the number of observations per age
		# So add zero's to dt.pop for the missing ages
		if (substring(spade_INFO$population.data, 1, 6) == "no pop"){
			if (length(spade.HI.AM.page) > nrow(dt.pop)){
#				cat("\nf.spade:\n   call to data with missing ages in the sample",
#					   " and without population data.",
#								"\n   Please use option backtrans.nr = 2 in the call to f.spade.\n\n")
#				stop("      Reason: see message above")
				dt.pop <- merge(data.frame(age = yrs2predict), dt.pop, 
					by = "age", all.x = TRUE)
				dt.pop[is.na(dt.pop)] <- 0
			} 
		}
		# 2021_02_12 Check the ages in spade.HI.AM.page 
		spade.HI.AM <- weighted.mean(spade.HI.AM.page, dt.pop[, pop.label])
		spade.AM.amount.page <- NULL
		spade.AM.freq.page <- NULL
		if (n.class <= n.yrs & max.age - min.age > 0) {
			output.nc <- output # nc = no.classes == n.class = n.yrs
#------------------------------------------------------
# Start calculations for age.classes for daily intakes
#------------------------------------------------------
			yrs.class <- split(dt.yyy[, 1],
				cut(dt.yyy[,1], age.classes, include = FALSE), drop = TRUE)
			yyy.class <- split(dt.yyy[,2],
				cut(dt.yyy[, 1], age.classes , include = FALSE), drop = TRUE)
			res.AM.per.class <- split(dt.yyy[, 3], 
				cut(dt.yyy[, 1],	age.classes,	include = FALSE), drop = TRUE)
			n.class <- length(yyy.class)
			res.AM.class <- res.AM.per.class 
			res.quant.class <- data.frame(matrix(rep(-999, n.class * length(prb)),
					nrow = n.class))
			names(res.quant.class) <- paste0("P", 100 * prb)
			npp <- split(dt.pop[, c("age", pop.label)],
				cut(dt.pop[,1],age.classes,include = FALSE),	drop = TRUE)
			#
			# Start calculation over n.class
			#
			for (ii in 1:n.class) {
#----------------------------------------------------------------------
# Calculation percentiles per age class with use of absolute values
# of population numbers per age and sex in f.quant.class, which uses
# also the f.bisection
#----------------------------------------------------------------------
				res.AM.class[[ii]] <- 
					weighted.mean(res.AM.per.class[[ii]], w = npp[[ii]][,2])
				res.quant.class[ii,] <-	f.quant.class(yrs.class[[ii]], yyy.class[[ii]],
					sigma.b, sigma.w, lambda, prb, eps.prob , eps.norm, npp[[ii]],
					R.ok = R.ok)
#--------------------------------
# f.norm.calc for EAR and UL
#--------------------------------
				f.norm.calc <- function(yrs.class, yyy.class, norm, npop, ...)
				{
					# Start calculation portion < threshold = norm (only EAR and UL)
					if (sum(is.na(norm)) == 0) {
						tmp <- f.bisection(yrs = yrs.class, nu = yyy.class, sigma.b = sigma.b,
							sigma.w = sigma.w, lambda = lambda,	norm = norm[,2], 
							eps.prob = eps.prob, eps.norm = eps.norm, R.ok = R.ok)
						res.ear <- c(norm[1,2],
							100 * sum(npop * tmp) / sum(npop))
					} else
						res.ear <- c(NA, NA)
					return(res.ear)
				}
#--------------------------------
# norm.table for EAR
#--------------------------------			
				if (!no.norms){
					switch(nn.EAR,
						res.ear1[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
							norm.EAR1[[ii]], npop[[ii]]),
						{
							res.ear1[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
								norm.EAR1[[ii]], npop[[ii]])
							res.ear2[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
								norm.EAR2[[ii]], npop[[ii]])
						}
					)
					switch(nn.UL,{
							res.ul1[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
								norm.UL1[[ii]], npop[[ii]])
							res.ul1[ii, 2] <- 100 - res.ul1[ii, 2]  ## res.ul = 1 - res.ear
						},
						{
							res.ul1[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
								norm.UL1[[ii]], npop[[ii]])
							res.ul1[ii, 2] <- 100 - res.ul1[ii, 2]
							res.ul2[ii,] <- f.norm.calc(yrs.class[[ii]], yyy.class[[ii]],
								norm.UL2[[ii]], npop[[ii]])
							res.ul2[ii, 2] <- 100 - res.ul2[ii, 2]  
						}
					)
#-----------------------------------------------------------------------------
# SPADE.team: do not make this available in  SPADE.RIVM version 4.x.yz 
#-----------------------------------------------------------------------------
#							if (!is.null(EAR.distr)){
#								if (tolower(EAR.distr) == "normal"){
#									n.nrm <- length(norm.EAR1[[ii]])
#									ear.nrms <- matrix(rep(norm.EAR1[[ii]],each=n.ppa),nrow=n.ppa)+
#										matrix(rnorm(n.nrm  *n.ppa, 0, rep(norm.EAR1[[ii]] * EAR.vc,
#													each = n.ppa)), nrow = n.ppa)
#								}
#								if (tolower(EAR.distr) == "lognormal"){
#									n.nrm <- length(norm.EAR1[[ii]])
#									ear.nrms <- t(outer(norm.EAR1[[ii]]-0.5*log(1+EAR.vc^2),
#											rlnorm(n.ppa, 0,	sqrt(log(1 + EAR.vc^2))), "+"))
#								}
#								### replaced on 20151109
#								###uis <- t(outer (yyy.class[[ii]],spade.model$rnorm.amount,"+"))
#								### has to be the next line
#								###print(yyy.class[[ii]]);stop(333)
#								uis <- t(outer(yyy.class[[ii]],rnorm(n.ppa,0,sigma.b),"+"))
#								uis <- matrix(f.gauss.quad(uis,sigma.w,lambda),ncol=ncol(uis))
#								### tmp1 replaced on 20151109 by mean norm per age
#								###tmp1 <- apply(uis < matrix(rep(norm.EAR1[[ii]],each=n.ppa),
#								###				nrow=n.ppa),2,sum)/n.ppa
#								tmp1 <- t(apply(ear.nrms,2,mean))
#								tmp2 <- apply(uis < ear.nrms,2,sum)/n.ppa
#								res.ear1[ii,3] <- tmp1
#								res.ear1[ii,4] <- 100*sum(npop[[ii]]*tmp2)/	sum(npop[[ii]])
#							}
					
#--------------------------------
# norm.table for AI
#--------------------------------
					if (nn.AI == 1)
						if (sum(is.na(norm.AI[[ii]][,2])) == 0) {
#--------------------------------------------------------------------------
# Calculate the median for each age
# Then make the follwoing comparison for each age: median < AI norm
# Three results (per age classe)
# 0 = all medians are less then the corresponding AI per age
# 1 = all medians w.r.t AI's are greater or equal
# 2 = some zero's and some one's occur
#--------------------------------------------------------------------------
							median.yrs <- f.gauss.quad(qnorm(0.50, yyy.class[[ii]],sigma.b),
								sigma.w, lambda, R.ok = R.ok)
							tmpres.ai <- median.yrs >= norm.AI[[ii]][,2]
							if (sum(tmpres.ai == 1) == length(tmpres.ai))
								res.ai[ii,] <- c(norm.AI[[ii]][1,2],1)
							else if (sum(tmpres.ai==1) == 0)
								res.ai[ii,] <- c(norm.AI[[ii]][1,2],0)
							else {
								res.ai[ii,] <- c(norm.AI[[ii]][1,2],2)
								#---------------------------------------------------------------------
								# Make now csv file with detailed AI results, if not during bootstrap
								#---------------------------------------------------------------------
								if (!bootstrap.ok){
									resAI2 <- cbind(norm.AI[[ii]], data.frame(P50 = median.yrs,
											res.AI =as.numeric(tmpres.ai)))
									##print(resAI2)
									if (normAI.start) {
										if (file.exists(AI2fln))	file.remove (AI2fln)
										write("sep=;",file=AI2fln,append = FALSE,sep="")
										write(c("age", "AI", "Median", "AI.p"), AI2fln, append = TRUE,
											sep = ";", ncol = 4)
										normAI.start <- FALSE
									} 
									write.table(resAI2, file=AI2fln,	na=".",append = TRUE, row.names = FALSE,
										sep=";",col.names = FALSE)
								}
							}
						}	else
							res.ai[ii,] <- c(NA,NA)
#-------------------------------
# norm.table for UL
#-------------------------------
				} # End of !no.norms                                           
			} # End of for loop over n.class
			output <- cbind(res.quant.class[,1],unlist(res.AM.class),
				res.quant.class)[,-1]
			dimnames(output)[[2]][1] <- "AM"
			if (!no.norms){
				if (nn.EAR == 1)  output <- cbind(output, res.ear1)
				if (nn.EAR == 2)	 output <- cbind(output, res.ear1, res.ear2)
				if (nn.AI  == 1) 	output <- cbind(output, res.ai)
				if (nn.UL  == 1) 	output <- cbind(output,	res.ul1)
				if (nn.UL  == 2)  output <- cbind(output, res.ul1, res.ul2)
			}
		} else # end of n.class < n.yrs  in "no.if"
			stop("more age.classes than years to predict")
#=====================================================================
# Extra calculation for percentage < EAR and percentage > UL
# for total age class ( min.age.class , min(max.age.class, max.age) ]
#=====================================================================
		spade.AM.hi <- weighted.mean(res.AM.yrs, dt.pop[,	pop.label]) 
# start calculations for AM and percentiles HI-distribution
# check if dt.yyy.cl is needed
		if (min(age.classes) < min.age & max(age.classes)==max.age){
			pred.all <- c(spade.AM.hi, f.quant.class(dt.yyy$age,dt.yyy$yyy,
					sigma.b, sigma.w,lambda,	prb,eps.prob,eps.norm,dt.pop[,pop.label],
					R.ok=R.ok))
		} else {
			dt.yyy.cl <- dt.yyy[dt.yyy$age > min(age.classes),]
			dt.yyy.cl <- dt.yyy.cl[dt.yyy.cl$age <= max(age.classes),]
			dt.pop.cl <- dt.pop[dt.pop$age > min(age.classes),]		
			dt.pop.cl <- dt.pop.cl[dt.pop.cl$age <= max(age.classes),]
			pred.all.AM <- weighted.mean(dt.yyy.cl$mean, dt.pop.cl[, pop.label]) 
			pred.all <- c(pred.all.AM, f.quant.class(dt.yyy.cl$age,dt.yyy.cl$yyy, 
					sigma.b, sigma.w,lambda,	prb,eps.prob,eps.norm,dt.pop.cl[,pop.label],
					R.ok=R.ok))
		}
# start calculations for proportions/percentiles if needed
		if (n.class <= n.yrs && n.class > 1){
			nms <- dimnames(output)[[1]]
			output <- rbind(output[1,],output)
			dimnames(output)[[1]] <- c(paste0("(",min(age.classes),",",
					max(age.classes),"]"),nms)
			output[1,] <- NA
			if (!no.norms){
				tot.pop.class <- sapply(npop, sum, simplify = TRUE)
				switch(nn.EAR,{
						if (length(unique(output[-1,"EAR1"])) == 1)  # norm is equal for all ages
							output[1, "EAR1"] <- output[2, "EAR1"]     # so put norm also for overall
						output[1, "EAR1.p"] <- sum(tot.pop.class * output$EAR1.p[-1]) /
							sum(tot.pop.class)
					},{
						if (length(unique(output[-1,"EAR1"])) == 1)
							output[1, "EAR1"] <- output[2, "EAR1"]
						output[1, "EAR1.p"] <- sum(tot.pop.class * output$EAR1.p[-1]) /
							sum(tot.pop.class)
						if (length(unique(output[-1,"EAR2"]))==1)
							output[1,"EAR2"] <- output[2,"EAR2"]
						output[1,"EAR2.p"] <- sum(tot.pop.class * output$EAR2.p[-1]) /
							sum(tot.pop.class)
					}
				)
#				if ( !is.null(EAR.distr)) {
#					output[1,"EAR1.sim.p"] <- sum(tot.pop.class*
#							output$EAR1.sim.p[-1]) / sum(tot.pop.class)
#					output[1,"EAR1.prob.p"] <- sum(tot.pop.class*
#							output$EAR1.prob.p[-1]) / sum(tot.pop.class)
#				}
				switch(nn.UL,{
						if (length(unique(output[-1,"UL1"])) == 1) 
							output[1, "UL1"] <- output[2, "UL1"]
						output[1, "UL1.p"] <- sum(tot.pop.class * output$UL1.p[-1]) /
							sum(tot.pop.class)
					},{
						if (length(unique(output[-1,"UL1"])) == 1)
							output[1, "UL1"] <- output[2, "UL1"]
						output[1, "UL1.p"] <- sum(tot.pop.class * output$UL1.p[-1]) /
							sum(tot.pop.class)
						if (length(unique(output[-1,"UL2"]))==1)
							output[1,"UL2"] <- output[2,"UL2"]
						output[1,"UL2.p"] <- sum(tot.pop.class * output$UL2.p[-1]) /
							sum(tot.pop.class)
					}
				)
			}
			output[1,1:n.pred] <- pred.all
		} 
#--------------------------------------------------------------------------
# Plot 1: distribution habitual intakes (daily intakes) or 
#         for habitual amounts  to compare
#         with dt.intake and spade.dt.ia$intake respectively
#--------------------------------------------------------------------------
		if (plot.dev[1] > 0) {                                                  
# Plot habitual intakes for unweighted or weighted observations
			main.title.EX <- paste(ttl.h, sex.age.line, 
				"\nExact results, no simulation", sep="")
			f.age.distr.plot(NULL,output.nc, yrs=yrs2predict, 
				sample.age.mean = spade.model$sample.AM.page,
				fitted.nu=NULL, prob=prb, plot.dev=plot.dev, plot.type="habitual",	
				clrs=clrs, spade.output.path=spade.output.path, output.name=
					output.name, main=main.title.EX,cex.main=0.75,smooth.ok = FALSE)
		} # end of plot 1
#-------------------------------------------------------------
# Plot 4 if n.class < n.yrs: plot 1 or plot 3 with class mean
#-------------------------------------------------------------
		if (n.class < n.yrs) {
			if (plot.dev[1] > 0) {
				f.age.distr.plot(sim.data=NULL,output.nc,yrs=yrs2predict,	
					sample.age.mean=spade.model$sample.AM.page,
					fitted.nu=NULL,	prob=prb,	plot.dev,plot.type="h", clrs=clrs,
					spade.output.path=spade.output.path,output.name=output.name,	
					main=main.title.EX,cex.main=0.75,smooth.ok = FALSE,
					yrs.class=yrs.class,output=output[-1,])
			}
		}
		if (!bootstrap.ok & !is.null(boot.dt.name)){
			assign(paste0(output.name, "_table"), output, pos = 1)
			return(invisible())
		}
	} # end of only intake amounts to transform back (= DAILY intakes)
#
#
#============================  EPISODICAL PART ============================
#--------------------------------------------------------------------------
# Start with EPISODICALLY INTAKES
# both intake frequency and intake amout by convolution
# if.predict is data.frame with only age (until now)
#--------------------------------------------------------------------------
	if (spade.model$formula.if != "no.if") {
#------------------------------------------------------------------------
# Start episodically intakes
# Simulation of the expected frequency for nobs.age individuals per age
# where nobs.age are the weighted n.ppa according to population numbers
#------------------------------------------------------------------------
		if (nrow(dt.pop) < nrow(BB.pars)){
			# in this case there are ages missing in the data set so 
			missing.ages <- setdiff(min(dt.pop$age):max(dt.pop), dt.pop$age)
			dt.pop  <- rbind(dt.pop, data.frame(age = missing.ages, pop.male = 0,
					pop.female = 0, pop.both = 0))
			dt.pop <- dt.pop[order(dt.pop$age),]
			spade.model$dt.pop <- dt.pop
		}
		nobs.age <- ceiling(n.ppa * dt.pop[, pop.label] / mean(dt.pop[, pop.label]))
		tot.nobs <- sum(nobs.age)
		if (!bootstrap.ok & verbose)
			f.catSink("\n\nf.spade.backtrans:  START OF SIMULATION, please wait ...\n\n")
#---                     -------------
# Monte Carlo simulation probabilities
#---                     -------------
		if (spade.model$model.type=="BCNfpBBcs") {
# gamlss logit BetaBinomial
			if.pred <- spade.model$fitted.nu.if[,"mu"]
			intake.freq <- BB.pars[rep(1:nrow(BB.pars),nobs.age),c("alpha","beta")]
			intake.freq <- rbeta(tot.nobs,intake.freq[,"alpha"],intake.freq[,"beta"])
			if (verbose & !bootstrap.ok){
				f.catSink(paste(
						"\n  mean of modelled intake probabilities =",
						round(weighted.mean(spade.model$fitted.nu.if[,"mu"],nobs.age),dgts),
						"\n    mean simulated intake probabilities =",
						round(mean(intake.freq),dgts),"\n\n"), wh = wh2pr)
			}
		} else {
# logistic Normal model (lmer)  spade.model$model.type=="BCNfpLfp
			if.pred <-  as.numeric(unlist(spade.model$fitted.nu.if))
			intake.freq <- rep(if.pred,nobs.age)
			intake.freq <- f.logit.inverse(rnorm(tot.nobs,intake.freq,
					sqrt(spade.model$var.between.if)))
			f.catSink(paste(
					"\n   mean of modelled intake probabilities =",
					round(weighted.mean(f.GQlogit.inverse(spade.model$fitted.nu.if,
								sqrt(spade.model$var.between.if),100),nobs.age),digits=dgts),
					"\n  mean of simulated intake probabilities =",
					round(mean(intake.freq),digits=dgts),"\n\n"), wh = wh2pr)
		}
#---                     -------
# Monte Carlo simulation amounts
#---                     -------
		amount <- rep(spade.model$fitted.nu.ia,nobs.age)+rnorm(tot.nobs,0,sigma.b)
		amount <- f.gauss.quad(amount, sigma.w,lambda, R.ok = R.ok)
		HI.dens <- data.frame(age=rep(yrs2predict, nobs.age), 
			HI = intake.freq * amount, freq = intake.freq, amount = amount)
#---------------------------------------------------------------------
# preparations for making plots
#---------------------------------------------------------------------
		spade.AM.freq.page <- tapply(HI.dens$freq, HI.dens$age, mean)
		spade.AM.amount.page <- tapply(HI.dens$amount, HI.dens$age, mean)
		mc.line <- paste("\nwith on average ",	n.ppa," simulated persons per age",
			sep="")
		MC.title <- paste(sex.age.line, "\nMonte Carlo results", mc.line, sep="")
#--------------------------------------------------
# Plot 1
#--------------------------------------------------
# plot for Beta-Binomial model with fitted mean intake prob per age
# or plot for logit Normal model with fitted mean intake prob per age
		if (plot.dev[1] > 0) {
			if (spade.model$model.type == "BCNfpBBcs") {
				ttl.freq <-paste("BB model: intake frequency distribution for ",
					y.var.name," in ", txt.dt.name, sex.age.line, mc.line)
				fitted.nu.if <- if.pred
			} else {
				ttl.freq <- paste("Logit-normal model: intake frequency distribution",
					"for ", y.var.name," in ",txt.dt.name, sex.age.line,mc.line)
				fitted.nu.if <- spade.model$fitted.nu.if
			}
			sam.if <- spade.model$sample.AM.freq.page
# Note yrs are the yrs2predict in the sample so can be different from 
# min.age:max.age 
			yrs.HI.dens <- sort(unique(HI.dens$age))
			f.age.distr.plot(HI.dens[,c("age","freq")],NULL,yrs=yrs.HI.dens,
				sample.age.mean=sam.if, fitted.nu =	fitted.nu.if,	prob=prb,	
				plot.dev=plot.dev, plot.type="f", clrs=clrs, spade.output.path=
					spade.output.path, output.name=output.name,	
				main=ttl.freq,cex.main=0.75,smooth.ok = TRUE)
		}
#----------------------------------------------------------------------------
# PLOT 2 : the habitual amount distribution per age for the conditional HI's
#----------------------------------------------------------------------------
		sam.all <- spade.model$sample.AM.page
		sam.pos <- spade.model$sample.AM.pos.page
		if (plot.dev[1] > 0) {
			f.age.distr.plot(HI.dens[,c("age","amount")],NULL,yrs=yrs.HI.dens,
				sample.age.mean=sam.pos, NULL, prob=prb,plot.dev=plot.dev,clrs=clrs,	
				spade.output.path=spade.output.path, output.name=output.name,
				main=paste(ttl.a, sex.age.line,mc.line), cex.main=0.75,
				smooth.ok = TRUE,plot.type="amount")		 
		}
#----------------------------------------------------------------
# End of plot 2	
#----------------------------------------------------------------
#----------------------------------------------------------------------------
# PLOT 3 : the habitual intake distribution per age
#----------------------------------------------------------------------------
		if (plot.dev[1] > 0) {
# Note yrs2predcit are the yrs in the sample so can be different 
# from min.age:max.age 	
			f.age.distr.plot(HI.dens[,c("age","HI")],NULL,yrs=yrs.HI.dens,
				sample.age.mean=sam.all, NULL, prob=prb,plot.dev=plot.dev,clrs=clrs,	
				spade.output.path=spade.output.path, output.name=output.name,
				main=paste(ttl.h, sex.age.line,mc.line), cex.main=0.75,
				smooth.ok = TRUE,plot.type="habitual")		 
		}
#----------------------------------------------------------------
# End of plot 3	
#----------------------------------------------------------------
		if (!bootstrap.ok || !is.null(boot.dt.name)) {
			# run f.spade.backtrans2 outside f.spade.bootstrap or
			# it is the first run in the bootstrap in the original data
			f.spade.backtrans2(spadeModel2=spade.model, HI.pseudo2 = HI.dens, 	
				output.name= output.name, EAR.names2=EAR.names, AI.names2=AI.names, 
				UL.names2=UL.names, age.classes = age.classes,plot.dev=plot.dev,	
				dgts = dgts, dgts.distr=dgts.distr, dgts.dri=dgts.dri, R.ok=R.ok,
				spade.output.path=spade.output.path, colours.ok=colours.ok, boot.dt.name=NULL,
				distr.freq=NULL, distr.amnt = NULL,verbose = verbose)
			return(invisible())
		} else {
			# run f.spade in the bootstrap on a bootstrap sample
			output <- f.spade.backtrans2(spadeModel2=spade.model, HI.pseudo2 = HI.dens, 	
				output.name = output.name, EAR.names2=EAR.names, AI.names2=AI.names, 
				UL.names2=UL.names, age.classes = age.classes,plot.dev=plot.dev,	
				dgts = dgts, dgts.distr=dgts.distr, dgts.dri=dgts.dri, R.ok=R.ok,
				spade.output.path=spade.output.path, colours.ok = colours.ok, 
				bootstrap.ok = bootstrap.ok, boot.dt.name = NULL, fun.name = fun.name,
				verbose = verbose)
			return(output)
		}
	} 
#------------------------------------------------------------------------------	
# =======  End of estimating habitual intakes for EPISODICALLY intakes =======
#------------------------------------------------------------------------------
	rm.exist(c("spade.dt.ia","spade.dt.if"))
	if (fun.name == "spade")
		rm.exist("spade.dt.pred")
#--------------------------------------------
# Start summary of the final results
#--------------------------------------------
	if (plot.dev[1] == 4) f.dev.off()
#-------------------------------------------------------------------------
# Calculation of sam.mean / sam.age.mean / w.sam.mean and w.sam.age.mean
# needed in next plot sam.age.mean or w.sam.age.mean and in 
# f.spade.final.stats
#-------------------------------------------------------------------------
	if (!bootstrap.ok) { # Deze check kan eigenlijk weg (20201102)
		if (dim(output)[1] == 1 & is.null(dimnames(output)[[1]]))
			dimnames(output)[[1]] <- paste0("(",yrs2predict-1,",",yrs2predict,"]")
		output <- as.data.frame(output, )
		qqq <- f.round.table(output, n.pred = n.pred, dgts.distr = dgts.distr,
			dgts.dri = dgts.dri)
		
		if (spade.model$formula.if == "no.if") {
			if (verbose)
				for (ii_dev in 1:3){
					
					f.spade.final.stats(spadeModelFS = .Last_spade, dtIntakeFS = dt.intake, 
						output.name = output.name, where2print = ii_dev,
						R.ok = R.ok, dgts = dgts, dgts.distr = dgts.distr, dgts.perc = gts.perc,
						spade.HI.AM = spade.HI.AM,	spade.HI.AM.page = spade.HI.AM.page, 
						spade.AM.amount.page = spade.AM.amount.page, 
						spade.AM.freq.page = spade.AM.freq.page, verboseFS = verbose)
					
					f.catSink(txt = paste("\nspade output table for", y.var.name, "\n"),
						obj = qqq, width = 150, close = FALSE, wh = ii_dev)
					f.catSink(paste(
							"\nConfidence intervals: check first the plots and logbooks,",
							"\n                      next use f.spade.bootstrap.\n"), 
						close = FALSE, wh = ii_dev)
					f.catSink(txt = .MESSAGE_FOLDERS, wh = ii_dev)
				}
			
			# This is probably not needed since 2-part model backtrans.nr = 1
			# is calculated and then finished by f.spade.backtrans.nr = 2 (20201102)
			if (spade.model$formula.if != "no.if")			
				output <- list(HI = output, frequency = output.freq, amount = output.amount)
			
			# Assign output to output.name_table and save this object as binary
			assign(paste0(output.name, "_table"), output, pos = 1)
			save(list=paste0(output.name, "_table"),	file= paste0(spade.output.path, 
					"/", SPADE.FOLDERS[4], "/",	output.name,"_table.bin"))
			rm(list=paste0(output.name,"_table"), pos = 1)
			
			## 20201010 f.write.csv(output, spd.outpth = spade.output.path,
			## 20201010    output.name, type = "HI")
			
			f.write.xlsx(data.frame(output), spade.output.path, output.name)
			
			rm.exist(c(
					"spade.dt.data",	
					"spade.dt.ia",
					"spade.dt.if",
					"spade.dt.pred"))
			if (fun.name == "spade")
				rm.exist(c(
						"spade.dt.pop",
						"spade.EAR.1",
						"spade.EAR.2",
						"spade.AI",
						"spade.UL.1",
						"spade.UL.2",
						".MESSAGE.FOLDERS"))
			
			rm.exist(spade.model.name)
			return(invisible())
		} 
	} else {
		return(output)
	}
	rm.exist(".spade.plot.nr")
	return(invisible())
}