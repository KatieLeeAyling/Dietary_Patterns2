#' What the function does (one line)
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spade.supplement <-
	function (frml.ia.supp, frml.if.supp, supp.user.name = "user", 
		only.supp.users.ok = FALSE, data,	min.age = NULL, max.age = NULL,	
		sex.label = NULL,	seed = NULL, weights.name = NULL, 
		dt.pop=NULL, n.ppa = 100, spade.output.path = SPADE.OUTPUT.PATH, 
		output.name = NULL,	age.classes = NULL,
		prb = c(5, 10, 25, 50, 75, 90, 95)/100,	EAR.names = NULL, AI.names = NULL, 
		UL.names = NULL,  dgts = 3, dgts.distr = 0, dgts.dri = 1,	verbose = TRUE, 
		plot.dev = 4, colours.ok = TRUE, automatic.ok = TRUE, 
		fun.name = "spade.supplement", subgroups.ok = FALSE, backtrans.nr = 2, 
		bootstrap.ok = FALSE, boot3.ok = FALSE,	boot.dt.name = NULL,
		save.last.spade.ok = FALSE, csv.output.path =	NULL, ia.method = NULL)
{
#--------------------------------------------------------------------------
# f.spade.supplement:
#  >>-----------------------------------------------------------<<
#  >>     Statistical Program to Assess Dietary Exposure        <<
#  >>              modeling supplement intakes                  <<
#  >>-----------------------------------------------------------<<
#  >>  f.spade.supplement uses f.spade for modeling the         <<
#  >>  usual frequencies (backtrans.nr == 5)                    <<
#  >>  The usual amounts are modelled by a regression tree      <<
#  >>  with some FFQ's as covariables.Zero values are predited  <<
#  >>  by the fitted regression tree model                      <<
#  >>  backtrans.nr == 2 is complete analysis for supplements   <<
#  >>  backtrans.nr == 4 output (used in f.spade4)              <<
#  >>  is psample with columns age, supp.alpha, supp.beta,      <<
#  >>                          spade.times, supp.fit            <<
#  >>  only.supp.users.ok = TRUE all users use a supplement       <<
#  >>                   = FALSE nonUsers supplements present    <<
#  >>-----------------------------------------------------------<<
#
#
# R.ok     = FALSE (default) where possible Fortran programs are used (fast)
#            TRUE f.spade will use only R (time consuming)
#
# plot.dev = 0 no plots will be made
#            1 screen
#            2 JPG (one plot per file)
#            3 WMF (one plot per file)
#            4 one pdf file (default)
#
#--------------------------------------------------------------------------
#=============================================================
# Note: it is possible that not all ages are covered with
#       supplement users. In this case min.age and max.age
#       are adapted for data.users
#=============================================================
	R.ok <- FALSE
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)[["wh2pr"]]
	
	if (is.character(data)) {
		dt.name <- data
		dt.data <- get(data, pos = 1)
	} else  {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt.data <- data
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt.data), ")")
	
	if (f.is.tibble(dt.data))
		dt.data <- as.dt.data.frame(dt.data)
	
	supp.var.name <- as.character(frml.if.supp)[2]
	
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else 
		dt.pop.name <- NULL
	
	if (!subgroups.ok & !bootstrap.ok & fun.name == "spade.supplement")	{
		
		weights.name.original <- weights.name
		weights.name <- f.set.weights(weights.name, dt.data)
		dt.data <- get("spade__data__with__weights", pos = 1)
		rm("spade__data__with__weights", pos = 1)
		
		if (fun.name == "spade.supplement"){
			
			f.set.seed(seed = seed, verbose = FALSE)
			
			if (is.null(dt.data))
				stop("f.spade : data.frame data is missing")
			if (sum(sort(unique (dt.data[, supp.user.name])) == c(0,1)) < 2){
				message(paste("\nThe values in ", supp.user.name, " are:"))
				print(sort(unique (dt.data[, supp.user.name])))
				stop("Error in ", supp.user.name, ", since values should be\n",
					"    0 = non supplement users\n    1 = supplement users\n",
					"Please recode in ", dt.name, " variable >>> ", supp.user.name, 
					" <<<\n\n")
			}
			
			spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
				csv = csv.output.path, ia.method = ia.method)
			
			frml_list <- f_check_arguments("spade.supplement", 
				frml.ia.supp = frml.ia.supp, frml.if.supp = frml.if.supp, 
				supp.user.name = supp.user.name)
			
			info_list <- f_check_data(f.spade.supplement, frml_list = frml_list, 
				data = dt.data, name.data.orig = dt.name, min.age = min.age, max.age = max.age, 
				sex.label = sex.label,	weights.name = weights.name, fun.name = fun.name,	
				verbose = FALSE, data.comment = data.comment)
			
			spade_INFO <<- spade_INFO <- f_make_spade_INFO("spade.supplement", 
				main.fun.name = "f.spade.supplement", 
				frml_list = frml_list,
				info_list = info_list, 
				todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
					weights.name.original = weights.name.original,	dt.pop.name = dt.pop.name, 
					EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names),
				# extra arguments for ...
				bootstrap.ok = bootstrap.ok, n.boot = NULL, n.ppa = n.ppa, seed = seed, 
				percentiles = prb)
			
			output.name <- f.set.output.name (fun.name = fun.name, dt.name = dt.name, 
				y.var.name = spade_INFO$yvar.names, min.age = min.age, max.age = max.age, 
				sex.label = sex.label, output.name = output.name)
			supp.model.name <- paste0(output.name,"_model")
			supp.table.name <- paste0(output.name,"_table")
			
			##		on.exit(while(sink.number() > 0) sink(), add = TRUE)
			
			# Define DETAILS.flnm and LOGBOOK.flnm first as filenames
			DETAILS.flnm <<- DETAILS.flnm <- paste0(spade.output.path, SPADE.FOLDERS[2], 
				"/",	output.name,	"_details.txt")
			LOGBOOK.flnm <<- LOGBOOK.flnm <- paste0(spade.output.path, SPADE.FOLDERS[2], 
				"/",	output.name, "_logbook.txt")
			
			SPADE.version <- packageVersion("SPADE.RIVM")
			SPADE.date <-  packageDate("SPADE.RIVM")
			f.catSink(paste0(
					"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
					"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
				append = FALSE, where2print = wh2pr)
			
			f.catSink("\n", wh = 2:3)
			
			##print(list.files(path = fldr));readline("Give enter to continue")
			if (!automatic.ok)
				plot.dev <- 1
			if (plot.dev== 4) {
				graphics.off()
				on.exit(graphics.off())
			}
			if (exists(".Last_spade", where = 1, inher = FALSE))
				remove(".Last_spade", pos = 1)
		}
	}
	
	if (!bootstrap.ok & !subgroups.ok){
		supp.model.name <- paste0(output.name, "_model")
		supp.table.name <- paste0(output.name, "_table")
	}
	
	y.var.names <- strsplit(spade_INFO$yvar.names, " / ")[[1]]
	supp.var.name <- y.var.names[length(y.var.names)]
	covar.names <- strsplit(spade_INFO$covar.names, " / ")[[1]]
	sex.label.txt <-  spade_INFO$sex.txt
	weights.name.original <- spade_INFO$survey.weights
	clrs <- f.spade.clrs(colours.ok)
	
	dt.data <- f.select(dt.data, min.age = min.age, max.age = max.age, 
		sex.label = sex.label)
	
	if (!bootstrap.ok)
		sample.stats.all <- f.spade.sample.stats (dt.spade = dt.data, 
			dt.spade.name = dt.name, frml.if = frml.if.supp, y.var.name=supp.var.name,
			sex.label = sex.label, weights.name.original =	weights.name.original, 
			weights.name = weights.name, dt.pop = dt.pop)
	else 
		sample.stats.all <- NULL
	
	lst <- is.na(dt.data[, supp.var.name])
	if (sum(lst) > 0) {
		ids <- unique(dt.data[lst,"id"])
		f.catSink(paste("\nf.spade.supplement:", length(ids),
				"individuals with missing value(s) are eliminated"), wh = wh2pr)
		for (idid in ids)
			dt.data <- dt.data[dt.data$id != idid,]
	}
	
	obs.per.age <- data.frame(age = as.numeric(names(table(dt.data$age))),
		nobs = as.numeric(table(dt.data$age)))
	n.yrs <- nrow(obs.per.age) 
	
	.Last_spade <- list(id.function = "f.spade.supplement", 
		date=date(),	
		version_f.spade= gsub("\\.", "_", packageVersion("SPADE.RIVM")), 
		dt.name = dt.name, formula.ia.supp = frml.ia.supp, 
		formula.if.supp = frml.if.supp, supp.var.name = supp.var.name, 
		min.age = min.age, max.age = max.age, 	yrs2predict = obs.per.age$age,
		sex.label =	sex.label, sex.label.txt = sex.label.txt,  seed = seed,
		output.name = output.name, model.type = spade_INFO$model.type, 
		weights.name.original = weights.name.original, weights.name = weights.name, 
		age.classes = age.classes, dt.pop.name = dt.pop.name,
		backtrans.nr = backtrans.nr,	n.ppa = n.ppa,	obs.per.age=obs.per.age, 
		prb = prb, data.population = dt.pop,
		spade.output.path = spade.output.path)
	.Last_spade <- c(.Last_spade,	sample.stats.all)
	assign(".Last_spade", .Last_spade, pos = 1)
	
	if (!only.supp.users.ok){
		dt.nonsu.name <- paste0(dt.name,".nonsu")
		data.nonsu <- dt.data[dt.data[, supp.user.name] == 0, ]
		dt.su.name <- paste0(dt.name, ".su")
		dt.total.name <- paste0(dt.name, ".total")
		
		data.users <- dt.data[dt.data[, supp.user.name] == 1, ]
		data.users <- f.spade.data.prep(data = data.users, min.age = min.age, 
			max.age = max.age,	sex.label =sex.label, y.var.name = supp.var.name, 
			covarNames = covar.names, weights.name = weights.name, 
			model.type = "treeBBcs",	dt.name = dt.name, backtrans.nr = 2, 
			verbose = verbose,	data.pop = dt.pop, norms.ok = TRUE, EARnames = EAR.names, 	
			AInames = AI.names, ULnames = UL.names, fun.name = "spade.supplement",
			bootstrap.ok = bootstrap.ok, boot.dt.name = boot.dt.name)
		
		data.users.ia <- get("spade.dt.ia", pos = 1)
		data.users.if <- get("spade.dt.if", pos = 1)
		data.users.pred <- get("spade.dt.pred", pos = 1)
		rm.exist (c("spade.dt.ia", "spade.dt.if", "spade.dt.pred"))
		
		n.nonsu <- length(unique(data.nonsu$id)) 
		n.users <- length(unique(data.users$id))
		perc.nonsu <- round(100 * n.nonsu / (n.nonsu + n.users), 0)
		table.nonsusu <- data.frame (type=c("nonUsers","users","total"),
			number=c(n.nonsu,n.users,n.nonsu+n.users),
			percentage=c(perc.nonsu,100-perc.nonsu,100))
		
		f.catSink(txt = paste(
				"\n\n==================================================================",
				"\nf.spade.supplement analysis for", supp.var.name ,"from",
				dt.name, sex.label.txt, paste0(min.age, "-", max.age),
				"\nGeneral information on supplement users and nonUsers",
				"\n==================================================================\n"),
			obj = table.nonsusu, where2print = wh2pr)
		assign(dt.su.name, data.users, pos = 1)
	} else {
		data.users <- f.spade.data.prep(data = dt.data, min.age = min.age, 
			max.age = max.age,	sex.label =sex.label, y.var.name = supp.var.name, 
			covarNames = covar.names, weights.name = weights.name, 
			model.type = "treeBBcs",	dt.name = dt.name, backtrans.nr = 2, 
			verbose = verbose,	data.pop = dt.pop, norms.ok = TRUE, EARnames = EAR.names, 	
			AInames = AI.names, ULnames = UL.names, fun.name = "spade.supplement",
			bootstrap.ok = bootstrap.ok, boot.dt.name = boot.dt.name)	
		
		data.users.ia <- get("spade.dt.ia", pos = 1)
		data.users.pred <- get("spade.dt.pred", pos = 1)
		rm.exist (c("spade.dt.ia", "spade.dt.if", "spade.dt.pred"))
		
		usersnousers.name <- NULL
		n.nonsu <- 0 
		n.users <- length(unique(data.users$id))
		
		table.nonsusu <- data.frame (type=c("nonUsers","users","total"),
			number=c(n.nonsu,n.users,n.nonsu+n.users),
			percentage=c(0, 100, 100))
		
		f.catSink(txt = paste(
				"\n\n==================================================================",
				"\nf.spade.supplement starts analysis for",supp.var.name,"from",
				dt.name, sex.label.txt, paste0(min.age, "-", max.age),
				"\nGeneral information only supplement users in data", n.users, "persons",
				"\n==================================================================\n"), 
			wh = wh2pr)
	}
	
	.Last_spade <- list(id.function = "f.spade.supplement", 
		date=date(),	
		version_f.spade= gsub("\\.", "_", packageVersion("SPADE.RIVM")), 
		dt.name = dt.name, formula.ia.supp = frml.ia.supp, 
		formula.if.supp = frml.if.supp, supp.var.name = supp.var.name, 
		min.age = min.age, max.age = max.age, 	yrs2predict = obs.per.age$age,
		sex.label =	sex.label, sex.label.txt = sex.label.txt,  seed = seed,
		output.name = output.name, model.type = spade_INFO$model.type, 
		weights.name.original = weights.name.original, weights.name = weights.name, 
		age.classes = age.classes, dt.pop.name = dt.pop.name, 
		backtrans.nr = backtrans.nr,	n.ppa = n.ppa,	obs.per.age=obs.per.age, 
		table.nonsusu = table.nonsusu, prb = prb, data.population = dt.pop,
		spade.output.path = spade.output.path)
	.Last_spade <- c(.Last_spade,	sample.stats.all)
	assign(".Last_spade", .Last_spade, pos = 1)
	
#============================================================================
# Part 1: modelling the intake frequency of supplements by supplement users
#============================================================================
	if (substring(as.character(frml.if.supp)[3],1,2) == "cs")
		if.model.type <- "cs"
	else
		if.model.type	<- "logit-Normal"
	
	f.catSink( txt = paste(
			"\n=============================================================",
			"\nf.spade.supplement : PART 1 - frequency of supplement intakes",
			"\n=============================================================\n"),
		wh = wh2pr)
	
	# in both calls backtrans.nr = 5 : only intake freq is calculated
	if (only.supp.users.ok) {
		message("There is a bug in this part with only supplement users 20210610")
		HI.part1 <- f.spade(frml.ia.supp, frml.if.supp, data = dt.name,
			min.age=min.age,max.age=max.age,sex.label=sex.label, weights.name =
				weights.name.original,  lambda = NULL,	prb = prb, n.ppa=n.ppa,
			backtrans.nr = 5, outlier.ok = outlier.ok, EAR.names = EAR.names,
			AI.names = AI.names,
			UL.names=UL.names, age.classes=age.classes, automatic.ok=automatic.ok,
			plot.dev = plot.dev, output.name = output.name,  colours.ok=colours.ok,
			dgts=dgts, dgts.distr=dgts.distr, dgts.dri=dgts.dri, verbose = verbose,
			spade.output.path=spade.output.path, boot3.ok=boot3.ok, seed = seed,
			fun.name = fun.name,	bootstrap.ok = bootstrap.ok, 
			boot.dt.name = boot.dt.name,	dt.pop = dt.pop, 
			save.last.spade.ok = save.last.spade.ok)
	} else  {	
		HI.part1 <- f.spade(frml.ia = frml.ia.supp, frml.if = frml.if.supp, 
			data = get(dt.su.name, pos = 1), min.age = min.age, max.age = max.age,
			sex.label = sex.label, weights.name =	weights.name, seed = seed,  
			lambda = NULL,	prb = prb, n.ppa=n.ppa, dt.pop = dt.pop,	backtrans.nr = 5, 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, verbose = verbose,	
			EAR.names = EAR.names, AI.names = AI.names,	UL.names = UL.names, 
			age.classes = age.classes, automatic.ok = automatic.ok, plot.dev = plot.dev, 
			outlier.ok = outlier.ok, colours.ok = colours.ok,
			output.name = output.name, 	spade.output.path=spade.output.path, 	
			fun.name = fun.name,	bootstrap.ok = bootstrap.ok, boot3.ok = boot3.ok,
			boot.dt.name = boot.dt.name, save.last.spade.ok = save.last.spade.ok)
	}
#============================================================================
# sample stats for all for data (all subjects)
#============================================================================
	if (!only.supp.users.ok) {
		##------------------------------------------------------------------------	
		## Add the weights also to the data.nonsu and data.users if nonUsers present
		##------------------------------------------------------------------------
#		data.nonsu <- data[data[,supp.user.name] == 0,]
#		data.users <- data[data[,supp.user.name] == 1,]
#		assign(dt.su.name, data.users, pos = 1)
		if (!bootstrap.ok)
			sample.stats.users <- f.spade.sample.stats (dt.spade = data.users,
				dt.spade.name = dt.su.name, frml.if = frml.if.supp, sex.label = sex.label,
				y.var.name = supp.var.name, weights.name.original =	weights.name.original, 
				weights.name = weights.name, dt.pop = dt.pop)
	}  
	if (frml.if.supp == "no.if")
		HI.part1 <- NULL
	else if (if.model.type == "cs"){
		HI.part1 <- HI.part1[,c("id","age","spade.times","supp.alpha","supp.beta")]
		tmp <- data.frame(age=HI.part1$age,mu = HI.part1[,"supp.alpha"]/
				(HI.part1[,"supp.alpha"]+HI.part1[,"supp.beta"]))
		fitted.mu.if <- tapply(tmp$mu,tmp$age,mean,na.rm = TRUE)
		rm(tmp)
	} else {
		HI.part1 <- HI.part1[,c("id","age","supp.nu","supp.sigma",weights.name)]
		HI.part1$spade.times <- f.spade.times(HI.part1,n.ppa=n.ppa,weights.name=
				weights.name,min.age=min.age,max.age=max.age,sex.label=sex.label,
			dt.pop=dt.pop)
		HI.part1 <- HI.part1[,c("id","age","spade.times","supp.nu","supp.sigma")]
		tmp <- data.frame(age=HI.part1$age,mu = f.logit.inverse(rnorm(nrow(HI.part1),
					HI.part1$supp.nu,		HI.part1$supp.sigma)))
		fitted.mu.if <- tapply(tmp$mu,tmp$age,mean,na.rm = TRUE)
		rm(tmp)
	}
	ps.colnames <- names(HI.part1)
	
#============================================================================
# Part 2: modelling the intake amounts of supplements by supplement user
#============================================================================
#
# Given positive intakes, people often take the same dosis. Based on this
# observation we define the "habitual intakes" of supplements as follows
# in yyy.pos:
# for two positive intakes : the mean of the two
# for one positive intake : this positive intake, assuming that the zero
#                           means forgotten to take
# this results in one habitual supplement intake per indiv. in supp.HIa
# in yyy.zero
# for no positive intake (yyy.zero) we draw randomly five times from the
# habitual supplement intakes (yyy.suppl
#----------------------------------------------------------------------------
	f.catSink(paste0(
			"\n===============================================================",
			"\nf.spade.supplement : PART 2 - amounts of supplement intakes",
			"\n    modelled with a regression tree based on covariables",
			"\n    e.g. age, intake frequencies of vitamins (in summer/winter)",
			"\n         intake frequencies of multiminerals (in summer/winter)",
			"\n===============================================================\n"),
		wh = wh2pr)
	f.catSink(paste("\nNext two tables describe some characteristics of the", 
			table.nonsusu[2,2],	" supplement users\nand their number of positive",
			"intakes:\n"), wh = wh2pr)
	# Table 1
	nobs.supUsers <- table(table(data.users[, "id"]))
	nobs.supUsers <- data.frame (nr_obs = names(nobs.supUsers), 
		nr_persons = as.numeric(unlist(nobs.supUsers)))
	f.catSink("Number of observations per supplement user\n", 
		obj = nobs.supUsers,	wh = wh2pr)
	# Table 2
	nr.pos.intakes <- data.users [, c("id", supp.var.name)]
	nr.pos.intakes[nr.pos.intakes [, supp.var.name] > 0, supp.var.name] <- 1
	nr.pos.intakes <- table(tapply(nr.pos.intakes [, supp.var.name], 
			nr.pos.intakes[, "id"], sum))
	nr.pos.intakes <- data.frame(nr_pos_supp = names(nr.pos.intakes),
		nr_persons = as.numeric(unlist(nr.pos.intakes)))
	f.catSink("Number of positive supplement intakes per person\n", 
		obj = nr.pos.intakes, wh = wh2pr)
	
#	if (only.supp.users.ok)
#		yyy.tree <- f.spade.tree (frml.ia.supp = frml.ia.supp, data = data.users, 
#			min.age = min.age, max.age = max.age,	sex.label = sex.label, 
#			weights.name = weights.name, verbose = verbose, supp.only.ok = TRUE,
#			output.name = output.name, plot.dev = plot.dev, 
#			bootstrap.ok = bootstrap.ok, fun.name = "spade.supplement")
#	else
	
	yyy.tree <- f.spade.tree (frml.ia.supp = frml.ia.supp, data = data.users, 
		supp.only.ok = TRUE, min.age = min.age, max.age = max.age, 
		sex.label = sex.label, weights.name = weights.name, 
		output.name = output.name, verbose = verbose,  plot.dev = plot.dev,	
		bootstrap.ok = bootstrap.ok, fun.name = "spade.supplement")
	
	if (!bootstrap.ok){
		.Last_spade <- get(".Last_spade", pos = 1)
		.Last_spade$nobs.supUsers <- nobs.supUsers 
		.Last_spade$nr.pos.intakes <- nr.pos.intakes
		if (fun.name == "spade.supplement")
			.Last_spade <- c(.Last_spade, get("tree_model", pos = 1))
		assign(".Last_spade", .Last_spade, pos = 1)
		assign(supp.model.name, .Last_spade, pos = 1)
		rm("tree_model" , pos = 1)
	}
#===============================================================================
# Start with construction of psamples for nonUsers and users: ps.non and ps.yes
# if backtrans.nr == 4 : export this else continue and expand psample to
# HI.pseudo with as columns age and hi
#===============================================================================
	f.catSink(paste0(
			"\n===============================================================",
			"\nf.spade.supplement : start pseudo sampling, please wait ...",
			"\n===============================================================\n"))
	
#---------------------------------------------
# Make ps.yes (psample for supplement users)
#---------------------------------------------
	ps.yes <- merge(HI.part1, yyy.tree, by = c("id", "id"), suffix = c("",".yyy"))   
	ps.colnames <- c(ps.colnames, "supp.fit")
	ps.yes <- ps.yes[,ps.colnames]
	if (!only.supp.users.ok){
#-----------------------------------------------------------
# Make ps.non (psample for non-consumers of supplement)
# with function with f.data.one.obs.pp
#-----------------------------------------------------------
		ps.non <- f.data.one.obs.pp(data.nonsu)[, c("id","age",weights.name)]
		ps.non$spade.times <- f.spade.times(ps.non, n.ppa, 
			weights.name = weights.name, dt.pop = dt.pop, min.age = min.age, 
			max.age = max.age, sex.label = sex.label)
		ps.non <- cbind(ps.non[,ps.colnames[1:3]], 
			matrix(NA, ncol = 3, nrow = nrow(ps.non)))
		names(ps.non) <- ps.colnames
		psample <- rbind(ps.yes,ps.non)
	} else
		psample <- ps.yes
	psample <- psample[order(psample$id),]
#----------------------------------------------
# Export psample if asked (backtrans.nr == 4)
#----------------------------------------------
	if (backtrans.nr == 4){
		if (plot.dev == 4) graphics.off()
		return(psample)
	}
	
#-----------------------------
# Make HI.pseudo
#-----------------------------
	HI.pseudo <- psample[rep(1:nrow(psample), psample$spade.times), ]
	if ( frml.if.supp == "no.if") {
		HI.pseudo$HI <- HI.pseudo[,"supp.fit"]
	} else if (if.model.type =="cs") {
		lst.users <- !is.na(HI.pseudo$supp.fit)
		HI.pseudo$freq <- 0
		HI.pseudo$freq[lst.users] <- rbeta(sum(lst.users), 
			HI.pseudo[lst.users,"supp.alpha"],HI.pseudo[lst.users,"supp.beta"])
		HI.pseudo$HI <- HI.pseudo$supp.fit * HI.pseudo$freq
	}	else {
		lst.users <- !is.na(HI.pseudo$supp.fit)
		HI.pseudo$freq <- 0
		HI.pseudo$freq[lst.users] <- f.logit.inverse(rnorm(sum(lst.users),
				HI.pseudo[,"supp.nu"], HI.pseudo[,"supp.sigma"]))
		HI.pseudo$HI <- HI.pseudo$supp.fit * HI.pseudo$freq
	}
	names(HI.pseudo)[names(HI.pseudo)=="supp.fit"] <- "amount"
	HI.pseudo[!lst.users, "HI"] <- 0
	
#--------------------------------------------------
# Start of estimation of distribution percentiles
# and percentages above/below a threshold
#--------------------------------------------------
	f.catSink(paste0(
			"\n===============================================================",
			"\nf.spade.supplement : calculation of percentiles and percentages",
			"\n                     please wait ...",
			"\n===============================================================\n"),
		wh = wh2pr)
	
	output.table <- f.spade.pseudo.calc (HI.pseudo[, c("age", "HI")], 
		dt.name, y.var.name = supp.var.name,	prb = prb, age.classes = age.classes, 
		EAR.names = EAR.names,	AI.name = AI.names, UL.names = UL.names, 
		output.name = output.name, write.AI2.ok = FALSE)
	
	if (bootstrap.ok )
		return(output.table)	
	
#========================================================
#== Now yields !bootstrap.ok                           ==
#========================================================
#	
# Make also the HI / amount / freq tables for only the supplement users
#
	output.tables_users_only <- list()
	nms.list <- c("HI",  "freq", "amount")
	for (ii in 1:length(nms.list)){
		output.tables_users_only [[ii]] <- f.spade.pseudo.calc (
			HI.pseudo[lst.users, c("age", nms.list[ii])], 
			dt.name, y.var.name = supp.var.name,	prb = prb, age.classes = age.classes, 
			EAR.names = NULL,	AI.name = NULL, UL.names = NULL, output.name = output.name,
			write.AI2.ok = FALSE)
	}
#===========================================================
# All 4 tables are saved
#===========================================================
	output.table <- c(list(HI = output.table), output.tables_users_only)
	names(output.table) <- 
		c("HI", "HI_users_only", "frequency_users_only", "amount_users_only")
	
	## 20201010 f.write.csv(output.table, spade.output.path, output.name,type="HI") 
	## 20201010 sex.age.line <- paste0("\n ", sex.label.txt, " age ", min.age, "-", max.age)
	
	f.write.xlsx(output.table, spade.output.path, output.name)
	
	n.prb <- length(prb)
	n.pred <- n.prb + 1	
	
#--------------------------------------------------------
# Preparing some plots containing also original data
#-------------------------------------------------------- 
	
#---------------------------------------------------------------------
# preparations for making plots
#---------------------------------------------------------------------
	sex.age.line <- paste0("\n ",	sex.label.txt, " ; age ",
		min.age, "-",max.age, "  ")
	pseudo.line <- paste("\nper person", n.ppa, "simulated pseudo persons")
#=====================================================================
# If not only users present: give plots for the supplement users part
#=====================================================================
	if (!only.supp.users.ok) {
		ttl.hi <- paste("Habitual intake distribution for ",supp.var.name,
			" in ",dt.su.name)
		ttl.am <- paste("Habitual amount distribution for ",supp.var.name,
			" in ",dt.su.name)
		if (if.model.type == "cs")
			ttl.freq <-paste("BB model: intake frequency distribution for ",
				supp.var.name," in ", dt.su.name, sex.age.line,pseudo.line)
		else
			ttl.freq <- paste("Logit-normal model: intake frequency distribution ",
				"for", supp.var.name," in ",dt.su.name, sex.age.line,pseudo.line)
		sam.all <- sample.stats.users$sample.AM.page
		if (frml.if.supp != "no.if"){
			sam.pos <- sample.stats.users$sample.AM.pos.page
			sam.freq <- sample.stats.users$sample.AM.freq.page
		}
#----------------------------------------------------------------------------
# PLOT 1 : the habitual amount distribution per age for the conditional HI's
#----------------------------------------------------------------------------
		prob <- c(min(prb), 0.50, max(prb))
		if (plot.dev[1] > 0) {
			if (frml.if.supp == "no.if") {
				hi.tbl <- f.HI2table(HI.pseudo[lst.users, c("age", "amount")], prob = prob)
				f.age.distr.plot(NULL, hi.tbl$distr, yrs= hi.tbl$yrs,
					sample.age.mean = sam.all,NULL, prob = prob, plot.dev = plot.dev, 
					clr = clrs,	spade.output.path = spade.output.path, 
					output.name = output.name,	main=paste(ttl.hi, sex.age.line,pseudo.line), 
					cex.main=0.75, smooth.ok = TRUE, plot.type = "habitual")
			} else {
				amount.tbl <- f.HI2table(HI.pseudo[lst.users, c("age", "amount")],
					prob = prob)
				f.age.distr.plot(NULL,amount.tbl$distr, yrs = amount.tbl$yrs,
					sample.age.mean = sam.pos, NULL, prob = prob, plot.dev = plot.dev,
					clrs = clrs, spade.output.path = spade.output.path, output.name =
						output.name,	main = paste(ttl.am, sex.age.line, pseudo.line), 
					cex.main=0.75,	smooth.ok = TRUE, plot.type = "amount")	
#------------------------------------------------------------------------------
# Plot 2: plot for Beta-Binomial model with fitted mean intake prob per age
#         for all supplement users in case there are also non supplement users
#------------------------------------------------------------------------------
				freq.tbl <- f.HI2table(HI.pseudo[lst.users, c("age", "freq")],	
					prob = prob[prob != 0.50])
				f.age.distr.plot(NULL, freq.tbl$distr, yrs = freq.tbl$yrs,
					sample.age.mean = sample.stats.users$sample.AM.freq.page, 
					fitted.nu =	fitted.mu.if,	prob = prob[prob != 0.50],	plot.dev = plot.dev, 
					plot.type = "f", clrs = clrs, spade.output.path = spade.output.path,
					output.name = output.name,	main = ttl.freq, cex.main = 0.75, 
					smooth.ok = FALSE)			
			}
#-------------------------------------------------------------------
# Plot 3: HI for all users (without the non supplement user)
#-------------------------------------------------------------------
			hi.tbl <- f.HI2table(HI.pseudo[lst.users,c("age","HI")], prob = prob)
			f.age.distr.plot(NULL,hi.tbl$distr,yrs = hi.tbl$yrs,
				sample.age.mean=sample.stats.users$sample.AM.page, fitted.nu =
					NULL,	prob=prob,	plot.dev = plot.dev, plot.type = "h", 
				clrs = clrs, spade.output.path = spade.output.path, output.name =
					output.name,	main = ttl.hi, cex.main  =0.75, smooth.ok = FALSE)			
		}
	}
	if (plot.dev[1] > 0) {
		ttl.hi <- paste("Habitual intake distribution for ",supp.var.name,	" in ",
			dt.name)
		hi.tbl <- f.HI2table(HI.pseudo[,c("age","HI")], prob = prob)
		f.age.distr.plot(NULL,hi.tbl$distr, yrs = hi.tbl$yrs,
			sample.age.mean = sample.stats.all$sample.AM.page, fitted.nu = NULL,	
			prob = prob,	plot.dev = plot.dev, plot.typ = "h", clrs = clrs, 
			spade.output.path = spade.output.path, output.name = output.name,	
			main = ttl.hi, cex.main = 0.75, smooth.ok = FALSE)
	}
	graphics.off()  # closes all open graphical devices
#
#============================================================================
# PRINT Summary of results by f.catSink -- only in case !bootstrap.ok --
#============================================================================
#
	
	output.model <- get(supp.model.name, pos = 1)
	
	obs.mean <- sample.stats.all$sample.AM
	HI.mean <- round(mean(HI.pseudo$HI), digits = dgts)
	
	f.catSink(paste0("\n",
			"\n========================================",
			"\n=====   Information about SPADE    =====",
			"\n========================================",
			"\nf.spade.supplement:",
			"\n   Date        = ",date(),
			"\n   Version     = ",output.model$version,
			{if (R.ok)
					"\n   Engine      = only R"
				else
					"\n   Engine      = R and Fortran"},
			"\n   Dataset     = ",dt.name,
			"\n   Supplement  = ",supp.var.name,
			"\n   Selection   = ",substring(sex.age.line,3),
			{if (!is.null(weights.name.original))
					paste("\n   Weights     = ",weights.name.original)
				else 				
					"\n   Weights     = no weights used"},
			{if (!is.null(dt.pop.name))
					paste("\n   Populaton dataset = ", dt.pop.name)	
				else
					"\n   Populaton datatset = no population data used"},
			paste0("\n   Backtransformation = for supplements there is\n",
				"                        no (back)transformation needed\n")), 	
		close = FALSE, wh = 2)
	
	tmp <- dt.data[, c("id", supp.var.name)]
	tmp[tmp[, 2] > 0, 2] <- 1
	nr.zeros <- table(tapply(tmp[,supp.var.name], tmp$id, sum))
	nr.zeros <- data.frame(nr_positive_intakes=names(nr.zeros),
		nr_persons=as.numeric(nr.zeros))
	
	f.catSink(paste0(
			"\n========================================",
			"\n=====  Information about the data  =====",
			"\n========================================\n\n",
			"The nubmer of supplement users and nonUsers\n"), obj = table.nonsusu,
		close = FALSE, wh = 2)
	
	f.catSink(paste0("\n",
			"\n========================================",
			"\n=====        Model results         =====",
			"\n=====  for supplement users only   =====",
			"\n========================================",
			{if (output.model$formula.if[1] == "no.if")
					"\n                     Model for frequency : \"no.if\""
				else if (is.null(output.model$BB.best.formula))
					paste0("\n * * * Beta-Binomial Model for intake frequency :\n",
						paste(as.character(output.model$formula.if)[c(2,1,3)], "\n\n",
							collapse=" "))
				else
					paste0("\nBeta-Binomial Model for intake frequency :\n",
						output.model$BB.best.formula[1],
						", sigma.formula =", output.model$BB.best.formula[2],"\n")
			}), close = FALSE, wh = 2)
	
	if (!is.null(output.model$gamlss.weights))
		f.catSink("\nSummary of weights used in gamlss\n", obj = 
				summary(output.model$gamlss.weights), close = FALSE, wh = 2)
	else 
		f.catSink("\nNo weights used in gamlss\n\n", close = FALSE, wh = 2)
	
	f.catSink(obj = summary(output.model$model.fit.BB, type = "qr", robust = TRUE), 
		close = FALSE, wh = 2)
	
	f.catSink(paste0("\nDiagnostics for gamlss:\n",
			"values in 'rResiduals' should agree with the values in 'theory'\n"),
		output.model$res.gamlss.diagnostics, close = FALSE, wh = 2, digits = dgts)
	if (!is.null(output.model$gamlss.weights))
		f.catSink(paste(
				"\n=======================================================\n",
				" Attention, weights are used in this gamlss model.\n",
				" Therefore, only the Estimates values are valid and used.\n",
				" Confidence intervals for the percentiles of the\n",
				" habitual intake distributions and population proportions\n",
				" can be obtained by a bootstrap\n"), close = FALSE, wh = 2)
#
# Start printing regression tree results simple + summary
#
	f.catSink(paste(
			"\n===============================================================",
			"\nf.spade.supplement : PART 2 - amounts of supplement intakes",
			"\nmodelled with a regression tree based on covariables",
			"\ne.g. age, intake frequencies of vitamins (in summer/winter)",
			"\nintake frequ)encies of multiminerals (in summer/winter)",
			"\n==============================================================="),
		close = FALSE, wh = 2)
	
	f.catSink(paste("\n",
			"Supplement amounts are modelled with all supplement users\n",
			"with at least one positive intake\n\n",
			"Supplement users with no positive intakes,\n   obtain their",
			"habitual amount by following regression tree prediction\n",
			"\nSupplement users with at least one positive intake  =  ",
			output.model$nrow.yyy.pos,
			"\nSupplement users with no positive supplement intake =  ",
			output.model$nrow.yyy.zero, "\n"), close = FALSE, wh = 2)
	
	f.catSink("\nNumber of observations per supplement user\n", 
		obj = nobs.supUsers,	wh = 2)
	f.catSink("\nNumber of positive supplement intakes per person\n", 
		obj = nr.pos.intakes, wh = 2)
	
	f.catSink(paste(
			"\n\n * * * Regression tree model for amounts :\n\n",
			paste(as.character(output.model$formula.ia)[c(2,1,3)], collapse = ""),
			"\n\nNo Box Cox transformation for amounts\n",
			"\nRegression tree used for predicting habitual supplement amount",
			"\nfor supplement users with only zero supplement intakes\n",
			"\nFitted regression tree model\n\n"), obj = output.model$res.rpart.tree,
		wh = 2)
	
	f.catSink(paste("\n",
			"\n========================================",
			"\n=====        Final results         =====",
			"\n=====   for nonUsers and users    =====",
			"\n========================================",
			"\n\n* * *  Statistics of observed and habitual intakes  * * *",
			"\n                             (weighted) sample mean intake =", 
			round(obs.mean, dgts),
			"\n                          overall mean of habitual intakes =" ,
			round(HI.mean, dgts),
			"\n    difference of mean HI mean from (weighted) sample mean =", 
			round(100 * (HI.mean - obs.mean)/obs.mean, dgts),"%\n"), wh = wh2pr)
	
	f.catSink(paste("\n\nNew spade objects:\nhabitual intake",
			"statistics in - ",	paste0(output.name,"_table"),"\n") , wh = wh2pr)
	
	f.catSink(txt = paste("\nspade output table HI for ", supp.var.name, "\n"),
		obj = f.round.table(output.table[["HI"]], n.pred = n.pred, 
			dgts.distr = dgts.distr, dgts.dri = dgts.dri), width = 150, wh = wh2pr)
	
	### Extra in detadil.txt file the three output tables for users_only
	f.catSink(paste("\nHI of users only for", supp.var.name,"\n"),
		obj =	f.round.table(output.table[["HI_users_only"]], n.pred, 
			dgts.distr = dgts.distr,		dgts.dri = dgts.dri), width = 150, wh = 3)
	f.catSink(paste("\nIntake probabilities of users only for", supp.var.name, 
			"\n"), obj = f.round.table(output.table[["frequency_users_only"]], n.pred, 
			dgts.distr = max(2, dgts.distr),	dgts.dri = dgts.dri), width = 150, wh = 3)
	f.catSink(paste("\nHabitual amounts of users only for", supp.var.name, "\n"), 
		obj = f.round.table(output.table[["amount_users_only"]], n.pred, 
			dgts.distr = dgts.distr,	dgts.dri = dgts.dri), width = 150, wh = 3)
	
	f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
	
# External save in SPADE.OUTPUT.PATH/4_r_binaries
	if (file.exists(paste0(spade.output.path, SPADE.FOLDERS[4], "/",output.name,
			"_table.bin")))
		file.remove(paste0(spade.output.path, SPADE.FOLDERS[4], "/",output.name,
				"_table.bin"))
	if (file.exists(paste0(spade.output.path, SPADE.FOLDERS[4], "/",output.name,
			"_model.bin")))
		file.remove(paste0(spade.output.path, SPADE.FOLDERS[4], "/",output.name,
				"_model.bin"))
	
	assign(supp.table.name, output.table, pos = 1)
	save(list = supp.table.name, file = paste0(spade.output.path, 
			SPADE.FOLDERS[4], "/",	supp.table.name, ".bin"))
	assign(supp.model.name, .Last_spade, pos = 1)
	save(list = supp.model.name, file =
			paste0(spade.output.path, SPADE.FOLDERS[4], "/", supp.model.name, ".bin"))
	if (fun.name == "spade.supplement")
		rm(list = c(supp.table.name, supp.model.name), pos = 1)
	
	if (!save.last.spade.ok)
		rm.exist(".Last_spade")
	rm.exist(c(dt.su.name, "spade.dt.ia", "spade.dt.if", ".spade.plot.nr",
			"spade.dt.pred", "spade.dt.pop", "spade.AI", "spade.EAR.1", "spade.EAR.2", 
			"spade.UL.1", "spade.UL.2", "LOGBOOK.flnm", "DETAILS.flnm", 
			"spade_INFO", "SPADE.FOLDERS", ".MESSAGE_FOLDERS"))
	
	return(invisible())
}
