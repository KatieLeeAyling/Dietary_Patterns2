#' SPADE 2-part model with known never-consumers
#' 
#' @param frml.ia      a formula for amounts (1-, 2-part model
#' @param frml.if      a formula for frequencies (2-part model) 
#' @param neveruser.name string with variable name, indicating the never-consumers
#' @param neveruser.index a numerical indicating the never-consumers in
#' '                neveruser.name
#' @param correct.neverusers a number to indicate what to do with neverusers 
#'                         with pos. intake
#'                  0 = default, check  and stop if neverusers with pos. int.
#'                  1 = correct.neverusers, i.e. change neverusers in users 
#'                      if positive intakes and give all neverusers a zero HI
#'                  2 = do nothing and give all neverusers a zero HI 
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spade.neverconsumers <- function (frml.ia, frml.if, neveruser.name, 
	neveruser.index, correct.neverusers = 0, data, min.age, max.age, sex.label, 
	seed = NULL, lambda = NULL, weights.name = NULL, dt.pop = NULL,	n.ppa = 100, 
	spade.output.path = NULL, output.name = NULL,	age.classes = NULL, 	
	prb = c(5, 10, 25, 50, 75, 90, 95)/100,		
	EAR.names = NULL, AI.names = NULL,	UL.names = NULL, dgts = 3, dgts.distr = 0, 
	dgts.dri = 1, verbose = TRUE, plot.dev = 4, colours.ok = TRUE, 
	automatic.ok = TRUE, fun.name = "spade.neverconsumers", subgroups.ok = FALSE, 
	backtrans.nr = 2,  bootstrap.ok = FALSE, save.last.spade.ok = FALSE,
	STOP_bpVAR = 1E-4,  csv.output.path = NULL, ia.method = NULL)
{
#---------------------------------------------------------------------------
# f.spade.neverconsumers
#---------------------------
# Special function for modeling intakes with explicit never-users
# backtrans.nr = 1 is not possible / allowed
# backtrans.nr = 2 is default and returns the end.table(s):
#                  HI, HI.cons HI.cons.freq HI.cons.amount
# backtrans.nr = 3 gives complete pseudo sample
# backtrans.nr = 4 gives .Last_spade psample
#
# neveruser.name (between quotes) is the column name with the neveruser.index
# all persons with data[,neveruser.name] equal to neveruser.index are never-users
#---------------------------------------------------------------------------
	R.ok = FALSE # argument of earlier versions, never used
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)[["wh2pr"]]
	
	lambda.orig <- lambda
	
	weights.name.original <- weights.name
	
	if (is.character(data)) {
		dt.name <- data
		data <- get(data) }
	else {
		dt.name <- as.character(substitute(eval(data)))[2]
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(data), ")") 
	
	if (f.is.tibble(data))
		data <- as.data.frame(data)
	
# If not called by f.spade4, f.spade.subgroups or a bootstrap version
# this means you called f.spade.neverconsumers directly
# do alle the settings and the checks
#
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else
		dt.pop.name <- NULL
	
	if (fun.name == "spade.neverconsumers" & !subgroups.ok & !bootstrap.ok){
		if (is.null(data))
			stop("f.spade : data.frame data is missing")
		if (backtrans.nr == 1)
			stop("f.spade.neverconsumers: backtrans.nr should be at least 2")
		if (n.ppa > 1000) {
			n.ppa <- 100
		}
		
		f.set.seed(seed = seed, verbose = FALSE)
		
		weights.name <- f.set.weights(weights.name, data)
		data <- get("spade__data__with__weights", pos = 1)
		rm("spade__data__with__weights", pos = 1)
		
		spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
			csv = csv.output.path, ia.method = ia.method)
		
		frml_list <- f_check_arguments("spade.neverconsumers", 
			frml.ia = frml.ia, frml.if = frml.if, neveruser.name = neveruser.name,
			neveruser.index = neveruser.index, correct.neverusers = correct.neverusers)
		
		info_list <- f_check_data(f.spade.neverconsumers, frml_list = frml_list, 
			data = data, name.data.orig = dt.name, min.age = min.age, max.age = max.age, 
			sex.label = sex.label,	weights.name = weights.name, fun.name = fun.name,	
			verbose = FALSE, data.comment = data.comment)
		# todo_list is needed for special treatment
		# last ... are for all one valued arguments to be set automatically to
		# data.frame
		
		spade_INFO <<- spade_INFO <- f_make_spade_INFO("spade.neverconsumers", 
			main.fun.name = "f.spade.neverconsumers", 
			frml_list = frml_list,
			info_list = info_list, 
			todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
				weights.name = weights.name.original,	dt.pop.name = dt.pop.name, 
				EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names),
			# extra arguments for ...
			bootstrap.ok = bootstrap.ok, n.boot = NULL, n.ppa = n.ppa, seed = seed, 
			percentiles = prb)
		
		output.name <- f.set.output.name(fun.name = "spade.neverconsumers",
			dt.name = dt.name, y.var.name = y.var.name, min.age = min.age, 
			max.age = max.age, sex.label = sex.label, output.name = output.name,
			bootstrap.ok = FALSE)
		
		if (correct.neverusers == 1)
			output.name <- paste0(output.name, "_corr")
		else if (correct.neverusers == 2)
			output.name <- paste0(output.name, "_NOTcorr")
		
		# Names _logbook and _details txt files
		# ATTENTION This should be revised fo working with f.spade4
		pth <- paste0(spade.output.path, "/", SPADE.FOLDERS[2], "/")
		logbook.name <- paste0(pth,	output.name, "_logbook.txt")
		assign("LOGBOOK.flnm", logbook.name, pos = 1)
		DETAILS.flnm	<- paste0(pth,	output.name, "_details.txt")
		assign("DETAILS.flnm", DETAILS.flnm, pos = 1)
		# Attention, here wh = 2:3 is o.k. since restart writing in logbook/details
		
		SPADE.version <- packageVersion("SPADE.RIVM")
		SPADE.date <-  packageDate("SPADE.RIVM")
		f.catSink(paste0(
				"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
				"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
			append = FALSE, where2print = wh2pr)
		
		f.catSink("Start f.spade.neverconsumers\n\n", wh = 2:3)
		
		if (!automatic.ok)
			plot.dev <- 1
		if (plot.dev== 4) {  
			graphics.off()
			on.exit(graphics.off())
		}
		
		rm.exist(".Last_spade")
	} 
	
	clrs <- f.spade.clrs(colours.ok)
	
#--------------------------------------------------------
# Extracting data.frame name, formula and variable names
# attention >> info_list is a real list
#           >> spade_INFO is a data.frame of 1 row
#--------------------------------------------------------
	
	y.var.name <- as.character(frml.ia)[2]
	
	if (correct.neverusers == 1)
		f.catSink("\n===>>> neverusers are corrected <<<===\n", wh = wh2pr)
	else if (correct.neverusers == 2)
		f.catSink("\n===>>> neverusers are NOT corrected <<<===\n", wh = wh2pr)
	
	if (n.ppa > 1000) {
		f.catSink(paste(
				"\n*******************************************************",
				"\n   n.ppa set to 100 for pseudo back-transformation",
				"\n*******************************************************\n"), wh = wh2pr)
	}
	
	spade_INFO <<- cbind(get("spade_INFO"), data.frame(output_name = output.name))
	
	all.vars <- unique(unlist(c("id", "age", "sex", y.var.name,
				info_list$covar.names, weights.name, neveruser.name)))
	table.name <- paste0(output.name, "_table")
	data <- data [, all.vars]
#
# Testing that all variables are numeric
#
	for (ii in 1:ncol(data))
		if (!is.numeric(data[,ii])){
			data[,ii] <- as.numeric(as.character(data[,ii]))
			f.catSink(paste("f.spade.neverconsumers\n",
					"			ATTENTION:", names(data)[ii], "is set to numeric\n"), wh = wh2pr)
		}
	
	data <- f.select(data, min.age = min.age, max.age = max.age, sex = sex.label)
	
#
# Split data in never-user part (dt.never) and the user-part (dt.user)
# create for the never-user part the prediction file
# for the user-part f.spade handles everything
#
	dt.never <- data[data[, neveruser.name] == neveruser.index, ]
	if (sum(dt.never[, y.var.name] > 0) > 0 & correct.neverusers == 0)
		stop("There are never users in ", dt.name, " with a positive ", y.var.name,
			" intake or ...\n  your neveruser.index should be changed.\n",
			" In the first case: you can set argument correct.neverusers as follows\n",
			" correct.neverusers = 1: continue AFTER correction\n",
			" correct.neverusers = 2: continue WITHOUT ANY correction")
	if (sum(dt.never[, y.var.name] > 0) > 0 & correct.neverusers == 1){
		user.index <- unique(data[, neveruser.name]) []
		user.index <- user.index [user.index != neveruser.index]
		ids2correct <- unique(dt.never[dt.never[, y.var.name] > 0, "id"])
		for (idid in ids2correct)
			data[data[, "id"] == idid, neveruser.name] <- user.index		
	}
	else
		ids2correct <- NULL
	
	if (!bootstrap.ok){
#
#  Part 1 of printinh
#
		##	on.exit(while(sink.number() > 0) sink())
		f.catSink(paste("\nf.spade.neverconsumers:",
				"\n   Date           =", date(), 
				"\n   Version        =", packageVersion("SPADE.RIVM"),			
				ifelse (R.ok, paste("\n   Engine         = only R"),
					paste("\n   Engine         = R and Fortran")),
				"\n   Dataset        =", dt.name,
				"\n   Compound       =", y.var.name,
				"\n   User/Neveruser =", neveruser.name,
				paste0("\n   Selection      = ", spade_INFO$sex.txt," age ", 
					min.age, "-",	max.age, "\n"),
				"\nf.spade.neverconsumers: modelling", y.var.name, 
				"\n   variable indicating never-users / users: ", neveruser.name, "\n"), 
			wh = 3)	 # Only details
		if (correct.neverusers == 1){
			f.catSink(paste("\nf.spade.neverconsumers: extension \"_corr\" of the",
					"output.name means that\nself-declared never-users with a",
					" positive intake are changed into user.\n"), wh = wh2pr)
		} else if (correct.neverusers == 2){
			f.catSink(paste("\nf.spade.neverconsumers: extension \"_NOTcorr\"of the",
					"output.name means that\na self-declared never-user with a positive",
					", intake is left",	"never-user.\n"), wh = wh2pr)
		}
		
		nr.obs.per.person <- table(table(data$id))
		f.catSink("\nNumber of observations per person\n",
			data.frame(nr_obs = names(nr.obs.per.person), 
				nr_persons = as.numeric(nr.obs.per.person)), wh = wh2pr)
		
		if ( sum(data[, y.var.name] == 0) > 0){
			nr.zero <- table(tapply(data[, y.var.name], data$id,
					function(x) sum(x == 0)))
			f.catSink("\nNumber of individuals with their number of ZERO intakes\n",
				object2print = data.frame(nr_ZERO_intakes = names(nr.zero),
					nr_persons=as.numeric(nr.zero)), where2print = wh2pr)
		} else {
			f.catSink("\nThere are no zeros in the sample\n", where2print = wh2pr)
			nr.zero <- 0
		}
		f.catSink("\n", wh = wh2pr)
		
		sample.stats.WNC <- f.spade.sample.stats(dt.spade = data, 
			dt.spade.name = dt.name,	frml.if = frml.if, y.var.name = y.var.name, 
			sex.label = sex.label, weights.name.original = weights.name.original, 
			weights.name = weights.name,	dt.pop = dt.pop)
	} # End of !bootstrap.ok
	
	dt.never <- data[data[, neveruser.name] == neveruser.index, ]
	spade.dt.pred.never <- f.data.one.obs.pp(dt.never)
	
	dt.user <- data[data[, neveruser.name] != neveruser.index, ]
	assign("dt.user", dt.user, pos = 1)
	spade.dt.pred.user <- f.data.one.obs.pp(dt.user)
	
#
# Part 2 of printing (summaries only in details file: wh = 3_
#
	if (!bootstrap.ok){
		f.catSink("\nSummary of the observed intakes:\n", wh = 3)
		if (correct.neverusers < 2)
			f.catSink("   summary of the never-users, should be only zeroes:\n", 
				summary(dt.never[, y.var.name]), wh = 3)
		else 
			f.catSink("   summary of the never-users (with positive intakes):\n", 
				summary(dt.never[, y.var.name]), 	wh = 3)
		f.catSink("   summary of the users\n", summary(dt.user[, y.var.name]),
			wh = 3)
		f.catSink("   summary of intakes of all users\n", 
			summary(data[, y.var.name]),	wh = 3)
		f.catSink("\n")
	}
	
	f.spade(frml.ia = frml.ia, frml.if = frml.if, data = dt.user, 
		min.age = min.age,	max.age = max.age, sex.label = sex.label, 
		weights.name = weights.name,	dt.pop = dt.pop, backtrans.nr = 4, 
		n.ppa = n.ppa, seed = seed, lambda = lambda.orig, age.classes = age.classes, 
		prb = prb, EAR.names = EAR.names, AI.names =	AI.names, UL.names = UL.names, 
		dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri,  
		verbose = verbose,	plot.dev = plot.dev, colours.ok = colours.ok, 
		spade.output.path = spade.output.path, output.name =	output.name,
		fun.name = "spade4", subgroups.ok = subgroups.ok, bootstrap.ok = bootstrap.ok,
		outlier.ok = outlier.ok, automatic.ok = automatic.ok, 
		save.last.spade.ok = save.last.spade.ok, STOP_bpVAR = STOP_bpVAR)
	
	spade.model <- get(".Last_spade",pos=1)
	spade.model$dt.name <- dt.name
	spade.model$id.function <- "f.spade.neverconsumers"
	
#
# Three cases: 
# 	 daily intakes                       spade.times, food.fit
#   episodical intakes - gamlss("cs")   spade.times, food.alpha, -.beta, -.fit
#   episodical intakes -logistic-Normal spade.times, food.nu, -.sigma, -.fit
#
	if (frml.if == "no.if")
		spade.dt.pred.user <- merge(spade.dt.pred.user,
			spade.model$pseudo.sample[,c("id","spade.times","food.fit")],
			by=c("id","id"))
	else if (info_list$model.type[2] == "BBcs") {
		spade.dt.pred.user <- merge(spade.dt.pred.user,
			spade.model$pseudo.sample[,c("id","food.alpha","food.beta",
					"spade.times","food.fit")],	by=c("id","id"))
		spade.dt.pred.never$food.alpha <- 0
		spade.dt.pred.never$food.beta <- 0
	} else {
		spade.dt.pred.user <- merge(spade.dt.pred.user,
			spade.model$pseudo.sample[,c("id","food.nu","food.sigma",
					"spade.times","food.fit")],	by=c("id","id"))
		spade.dt.pred.never$food.nu <- 0
		spade.dt.pred.never$food.sigma <- 0
	}
	###	print(head(spade.dt.pred.user))
#---------------------------------------------------------------------------
# Change 20150907: calculate spade.times over all data (see lines 225-227) 
#---------------------------------------------------------------------------
	spade.dt.pred.never$spade.times <- rep(0, nrow(spade.dt.pred.never))
	### print(head(spade.dt.pred.user))
	spade.dt.pred.never$food.fit <- NA
	###	print(head(spade.dt.pred.never))
# Put together in new spade.dt.pred pred e pred.never
# test backtransformation NOT on food.fit > 0 because near to zero
# food.fit may be also negative!!
# instead check on food.beta e.g.
	spade.dt.pred <- rbind(spade.dt.pred.never,spade.dt.pred.user)
	spade.dt.pred <- spade.dt.pred[order(spade.dt.pred$id),]
	dimnames(spade.dt.pred)[[1]] <- 1:nrow(spade.dt.pred)
#---------------------------------------------------------------------------
# Change 20150907: calculate spade.times over all data spade.dt.pred
#                  where spade.dt.pred.never,spade.dt.pred.user are combined
#---------------------------------------------------------------------------
	spade.dt.pred$spade.times <- f.spade.times(spade.dt.pred, n.ppa,
		weights.name = weights.name,	dt.pop = dt.pop, min.age = min.age,
		max.age = max.age, sex.label = sex.label)
#-------------------------------------------------------------
# START pseudo sampling supplements from food and supplements
#-------------------------------------------------------------
	n.ps <- sum(spade.dt.pred$spade.times)
	if (backtrans.nr == 4){
		if (frml.if == "no.if") {
			spade.dt.pred <- spade.dt.pred[,
				c("id","age", "spade.times","food.fit")]
			nmsx <- names(spade.dt.pred)
		} else if (info_list$model.type[2] == "BBcs") {		
			spade.dt.pred <- spade.dt.pred[,
				c("id", "age", "food.alpha","food.beta","spade.times","food.fit")]
			nmsx <- names(spade.dt.pred)
			names(spade.dt.pred)[nmsx=="food.alpha"] <- paste0(y.var.name, ".food.alpha")
			names(spade.dt.pred)[nmsx=="food.beta"] <- paste0(y.var.name, ".food.beta")
		} else {
			spade.dt.pred <- spade.dt.pred[,
				c("id","age","food.nu","food.sigma","spade.times","food.fit")]
			nmsx <- names(spade.dt.pred)
			names(spade.dt.pred)[nmsx=="food.nu"] <- paste0(y.var.name,	".food.nu")
			names(spade.dt.pred)[nmsx=="food.sigma"] <- paste0(y.var.name,	".food.sigma")
		}
		names(spade.dt.pred)[nmsx=="food.fit"] <-paste0(y.var.name,".food.fit")
		### print(head(spade.dt.pred))
		.Last_spade$pseudo.sample <- spade.dt.pred
		assign(".Last_spade", .Last_spade, pos = 1)		
		return(spade.dt.pred)
	}
#====================================================
# Prepare the pseudo sample on the transformed scale
#====================================================
#---------------------------------------------------------------------------
# Next line is to multiply eacht row ii of spade.dt.pred spade.weights[ii] times
#---------------------------------------------------------------------------
	tmpS <- spade.dt.pred[rep(1:nrow(spade.dt.pred), spade.dt.pred$spade.times),]
#--------------------------------------------------------------------------
# Generating the habitual food.intakes by back-transformation
#--------------------------------------------------------------------------
	lst <- !is.na(tmpS[,"food.fit"])
	n.lst <- sum(lst)
# lst : users backtransformation for food.fit
	tmpS[lst, "food.fit"] <- rnorm(n.lst, tmpS[lst, "food.fit"],
		sqrt(spade.model$var.between.ia))
	tmpS[lst, "food.fit"] <- f.gauss.quad(tmpS[lst, "food.fit"], sqrt(
			spade.model$var.inner.ia), spade.model$lambda, R.ok=R.ok)
	if (frml.if == "no.if") { # 1- part model
		tmpS[lst, "food.fit"] <- rnorm(n.lst, tmpS[lst, "food.fit"],
			sqrt(spade.model$var.between.ia))
		tmpS[lst, "food.fit"] <- f.gauss.quad(tmpS[lst, "food.fit"], sqrt(
				spade.model$var.inner.ia), spade.model$lambda, R.ok=R.ok)
		# Two pseudo files : HI.pseudo.users.only and HI.pseudo (all)
		HI.pseudo.users.only <- 
			data.frame(age = tmpS[lst,"age"], HI = tmpS[lst,"food.fit"])
		names (HI.pseudo) <- c("age","HI")
		tmpS[!lst,"food.fit"] <- 0
		HI.pseudo <- data.frame(age = tmpS[,"age"], HI = tmpS[,"food.fit"])
		names (HI.pseudo) <- c("age","HI")
	} else if (info_list$model.type[2] == "BBcs") {		
		tmpS <- tmpS[,c("id", "age", "sex", y.var.name, neveruser.name,
				"food.alpha", "food.beta", "spade.times", "food.fit")]
		tmpS[lst, "food.fit"] <- rnorm(n.lst, tmpS[lst, "food.fit"],
			sqrt(spade.model$var.between.ia))
		tmpS[!lst,"food.fit"] <- 0
		tmpS$freq <- tmpS[, "food.fit"]
		tmpS$HI   <- tmpS[, "food.fit"]
		tmpS[lst,"freq"] <- rbeta(n.lst,	tmpS[lst, "food.alpha"], tmpS[lst, "food.beta"])
		tmpS[lst,"HI"] <- tmpS[lst,"HI"] * tmpS[lst, "freq"]
		HI.pseudo <- data.frame(age = tmpS[, "age"], HI = tmpS[, "HI"], 
			amount = tmpS[, "food.fit"], freq = tmpS[, "freq"])
		HI.pseudo.users.only <- 		HI.pseudo [lst, ]
	} else {
		stop("f.spade.neverconsumers line 332 this case is not yet checked")
		tmpS <- tmpS[,c("id", "age", "sex", y.var.name, neveruser.name,
				"food.nu", "food.sigma", "spade.times", "food.fit")]
		tmpS[lst,"food.fit"] <- rnorm(n.lst,tmpS[lst,"food.fit"],
			sqrt(spade.model$var.between.ia))
		tmpS[lst,"food.fit"] <- tmpS[lst,"food.fit"] * f.logistic.inverse(
			tmpS[lst,"food.nu"]+rnorm (length(lst),0,tmpS[,"food.sigma"]))
	}
	tmpS[!lst,"food.fit"] <- 0
# cat("\nNumber of zero's in tmpS",sum(tmpS$food.fit==0),"\n")

	if (backtrans.nr == 3)
		return(HI.pseudo)
	
	n.pred<-length(prb)+1
	output <- list()
	output[["HI"]] <- f.spade.pseudo.calc(HI.pseudo,dt.name,y.var.name, prb=prb, 
		EAR.names = EAR.names, 
		AI.names = AI.names, UL.names = UL.names,	age.classes = age.classes)
	output[["HI_users_only"]] <- f.spade.pseudo.calc(HI.pseudo.users.only, dt.name,
		y.var.name, prb=prb, EAR.names = EAR.names, AI.names = AI.names,
		UL.names = UL.names,	age.classes = age.classes)
	if (frml.if != "no.if") {
		output[["frequency_users_only"]] <- 
			f.spade.pseudo.calc(HI.pseudo.users.only[, c("age", "freq")], dt.name,
				y.var.name, prb=prb, EAR.names = EAR.names, AI.names = AI.names, 
				UL.names = UL.names,	age.classes = age.classes)
		
		output[["amount_users_only"]] <- 
			f.spade.pseudo.calc(HI.pseudo.users.only[, c("age", "amount")], dt.name,
				y.var.name, prb=prb, EAR.names = EAR.names, AI.names = AI.names, 
				UL.names = UL.names,		age.classes = age.classes)
	}
	
	rm.exist(c("spade.dt.ia", "spade.dt.if", "wghts.2pos"))
# Next condition for a real bootstrap returns output table
# else the summary is printed for bootstrap.ok = TRUE
# This is the case when the range of the age of the users is smaller  
# than [in.age,max.age] 
	if (bootstrap.ok)
		return(output)
	
	assign(paste0(output.name, "_table"), output, pos = 1)
	save(list=paste0(output.name, "_table"), file = paste0(spade.output.path,
			SPADE.FOLDERS[4], "/", output.name, "_table.bin"))
	rm(list=paste0(output.name,"_table"), pos = 1)
	## 20201010 f.write.csv(output, spade.output.path, output.name, type = "HI")
	f.write.xlsx(output, spade.output.path, output.name)
	
#--------------------------------------------
# Start summary of the final results
#--------------------------------------------
	if (plot.dev[1] == 4) graphics.off()
#
# Part 3 of printing
#
	sam <- sample.stats.WNC$sample.AM # sam = sample AM (weighted) sample mean
	HI.mean <- round(output[["HI"]][1, "AM"], digits = dgts)
	lambda <- spade.model$lambda
	
	## needed for ??	sample.mean <- mean(data[, y.var.name])
	#
	# Part 4 / Final part
	#
	if (spade.model$formula.if[1] == "no.if") {
		NULL # Do nothing 
	} else {
		if (is.null(spade.model$BB.best.formula))
			f.catSink(paste("\n = = = = = Model for intake frequency = = = = = \n",
					paste(as.character(spade.model$formula.if)[c(2,1,3)], collapse=" "),"\n"),
				wh = wh2pr)
		else
			f.catSink(paste0("\n = = = = = Model for intake frequency = = = = = \n", 
					spade.model$BB.best.formula[1],	
					"   sigma.formula = ", spade.model$BB.best.formula[2], "\n"), 
				obj = summary(spade.model$model.fit.BB, type = "qr"),	wh = wh2pr)
	}
	f.catSink(paste("\n Diagnostics for the model fit of the intake frequency\n",
			"(see also the first plot in pfd output)\n\n"), 
		obj = spade.model$res.gamlss.diagnostics, wh = 1:2)
	f.catSink(paste("\n\n = = = = = Model for intake amount  = = = = =\n",
			paste(as.character(spade.model$formula.ia)[c(2, 1, 3)], collapse = " "),
			"\n"), wh = wh2pr)
# The next table depends on correction of self declared never users
# with at least one positive intake
# Table with numbers of users and never-users sample and HI.pseuod
	nr.users <- length(unique(dt.user$id))
	nr.never <- length(unique(dt.never$id))
	nr.total <- length(unique(dt.user$id)) + length(unique(dt.never$id))
	nr.pseudo.users <- sum(spade.dt.pred.user$spade.times)
	nr.pseudo.never <- sum(ceiling(n.ppa * spade.dt.pred.never$spade.weights))
	nrs <- data.frame (tp = c("users", "never-users", "Total"),
		obs.sample = c(nr.users, nr.never, nr.total), 
		perc.sample = 
			round(100 * c(nr.users, nr.never, nr.total) / nr.total, 2),
		nr.pseudo = c(nr.pseudo.users, nr.pseudo.never ,nrow(HI.pseudo)),
		perc.pseudo = 
			round(100 * c(nr.pseudo.users, nr.pseudo.never, nrow(HI.pseudo)) / 
					nrow(HI.pseudo), digits = 2))
	names(nrs)[1] <- y.var.name
	if (correct.neverusers == 1)
		f.catSink(paste("\n\nTable with numbers of users/neverusers AFTER",
				" CORRECTION,\nin sample and in pseudo sample: \n"), obj = nrs, wh = wh2pr)
	if (correct.neverusers == 2)
		f.catSink(paste("\n\nTable with numbers of users/neverusers WITHOUT",
				"CORRECTION,\nin sample and in pseudo sample: \n"), obj = nrs, wh = wh2pr)
	
	# For users: detect the number of persons with at least 2 positive intakes
	tmp2 <- table(table(dt.user[dt.user[, y.var.name] > 0, "id"]))
	if (match("1", names(tmp2), nomatch = 0) > 0)
		tmp2 <- tmp2[names(tmp2) != "1"]
	# nr.persons4var.estim = number of persons with 2 or more positive intakes
	# They are used in the estimation of between- within-individual variances
	nr.persons4var.estim <- sum(tmp2)
	f.catSink(paste("\nNumber of persons available for estimation of\n",
			"the between and within person variances seems to be", 
			if (nr.persons4var.estim >= 50) "O.K." else "too low", ":",
			nr.persons4var.estim, "\n\n"), wh = wh2pr)
	
	f.catSink(paste0("\n*** Box Cox transformation with lambda = ",
			round(lambda,dgts), " (",as.numeric(spade.model$res.BC[3]),"-",
			as.numeric(spade.model$res.BC[4]),")\n\n"), wh = wh2pr)
	
	f.catSink("Model fit of fractional polynomial\n", spade.model$model.mfp.ia)
	
	f.catSink("\nFit mixed effects model\n", 
		obj = spade.model$model.res.ia$fit.variances, where = wh2pr)
	
	f.catSink(paste("\n\nwithin-individual variance  =",
			signif (spade.model$var.inner.ia, dgts)), wh = wh2pr)
	f.catSink(paste("\nbetween-individual variance =",
			signif (spade.model$var.between.ia,dgts)), wh = wh2pr)
	f.catSink(paste("\nratio var.inner/var.between for intake amounts =", 
			signif (spade.model$var.inner.ia/spade.model$var.between.ia, dgts)), 
		wh = wh2pr)
	
	f.catSink(paste("\n\n* * *  Statistics of observed and habitual intakes",
			"* * *\n                         (weighted) sample mean intake  =",
			round(sam, dgts)), wh = wh2pr)
# Note that HI.mean is always okay for unweighted and for weighted
	f.catSink(paste("\n                     overall mean of habitual intakes   =", 
			round(HI.mean, dgts)), wh = wh2pr)
	f.catSink(paste("\n difference of mean HI mean from (weighted) sample mean =",
			round(100 * (HI.mean - sam) / sam, dgts), "%"), wh = wh2pr)
	
	tbl <- f.round.table(output[["HI"]], n.pred, dgts.distr = dgts.distr, 
		dgts.dri = dgts.dri, print.ok = FALSE)
	f.catSink(paste(
			"\n\nNew spade objects:\nhabitual intake statistics in : ",	
			paste0(output.name, "_table"),"\n",
			{if (correct.neverusers == 1)
					paste0("\nspade HI output table for  ", y.var.name, " with corrected ", 
						neveruser.name,	"\n")
				else if (correct.neverusers == 2)
					paste0("\nspade HI output table for  ", y.var.name, " with NOT corrected ", 
						neveruser.name, 	"\n")
			}		), obj = tbl, wh = wh2pr)
	
	# Print in details.txt also the three tabels of 2-part model for users-only
	f.catSink("\nHI of users only\n", obj = 
			f.round.table(output[["HI_users_only"]], n.pred, dgts.distr = dgts.distr, 
				dgts.dri = dgts.dri), wh = 3)
	f.catSink("\nIntake probabilities of users only\n", obj = 
			f.round.table(output[["frequency_users_only"]], n.pred, 
				dgts.distr = max(2, dgts.distr),	dgts.dri = dgts.dri), wh = 3)
	f.catSink("\nHabitual amounts of users only\n", obj = 
			f.round.table(output[["amount_users_only"]], n.pred, 
				dgts.distr = dgts.distr,	dgts.dri = dgts.dri), wh = 3)
	
	f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
	
	# Save table with numbers users/neverusers
	spade.model$nrs <- nrs
	spade.model$nr.persons4var.estim <- nr.persons4var.estim 
	spade.model$spade.HI.AM <- 
	spade.model$spade.HI.AM.page <- 
	save(spade.model, file = paste0(SPADE.OUTPUT.PATH, "/", SPADE.FOLDERS[4], "/",
			output.name, "_model.bin"))
	
	if (save.last.spade.ok)
			assign(".Last_spade", spade.model, pos = 1)

	rm.exist(c("dt.user", "DETAILS.flnm", "LOGBOOK.flnm", "spade_INFO",
			"SPADE.FOLDERS", "spade.dt.pred", "spade.dt.pop",
			list=paste0(output.name,"_model")))
	
	return(invisible())
}

