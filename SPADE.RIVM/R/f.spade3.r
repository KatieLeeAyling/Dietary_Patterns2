#' @title SPADE function (3-part: food and dietary supplements) 
#'        for assessing habitual intake distributions 
#' 
#' @param frml.ia.nonsu means formula (frml) intake amounts (ia) for 
#'                      never-supplement-users (nonsu), e.g.
#'                      \code{frml.ia.nonsu = response ~ fp(age)}
#' @param frml.if.nonsu means formula (frml) intake frequencies (if) for 
#'                      never-supplement-users (nonsu), e.g.
#'                      \code{frml.if.nonsu = "no.if"} 
#' @param frml.ia.su means formula (frml) intake amounts (ia) for 
#'                   supplement-users (su), e.g.
#'                    \code{frml.ia.su = response ~ fp(age)}
#' @param frml.if.su means formula (frml) intake frequencies (if) for 
#'                      supplement-users (su), e.g.
#'                      \code{frml.if.nonsu = response ~ cs(age)}
#' @param frml.ia.supp means formula (frml) intake amount (ia) of a 
#'                    supplement (supp). E.g. 
#'       \code{frml.ia.supp = response.supp ~ age + freq_vitD.win}
#' @param frml.if.supp means formula (frml) intake frequencies (if) of a 
#'   supplement (supp). E.g.
#'   \code{frml.ia.supp = response.supp ~ cs(age) + freq_vitD.win}
#' @param supp.user.name string with the variable name in the data which 
#'    indicates if a person is a supplement user (indicated by a one = 1) or 
#'    a never-user (indicated by a zero = 0)
#' @param only.users.ok As default \code{only.users.ok = FALSE}, so 
#'    \code{f.spade3} assumes that the sample contains both supplement users 
#'    and never-supplement users.
#'    However, it is possible that all persons in the analysis are (potential) 
#'    users of supplements. To handle this situation correctly, one should set 
#'    \code{only.users.ok = TRUE}.
#' @param save.last.spade.ok boolean, default FALSE, indicating of .Last_spade
#'          should be removed or save in .Last_spade.
#'          This option is added on 20240829 to allow the DISC (scenarios)
#'          developpers to show the QQ-plot of the mfp residuals and 
#'          a plot of the residuals against age as a check for the fit of 
#'          scenarios (see details). These objects are saved in 
#'          .Last_spade_spade3 for the parts 1, 2, 3a and 3b
#' @details 
#' Note that the formulas for users and never users may differ
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' f.spade3(
#'   frml.ia.nonsu = vitd ~ fp(age), # formula intake amounts never-users
#'   frml.if.nonsu = "no.if", # formula intake frequencies never-users
#'   frml.ia.su = vitd ~ fp(age), # formula intake amounts suppl-users
#'   frml.if.su = "no.if", # formula intake frequencies suppl-users
#'   frml.ia.supp = s_vitd ~ age + ffq_mult_win + ffq_mult_rest +
#'      fq_multmin_win + ffq_multmin_rest + ffq_vitd_win + ffq_vitd_rest +
#'      ffq_ca_d_win + ffq_ca_d_rest,
#'   frml.if.supp = s_vitd ~ cs(age),
#'   supp.user.name = "use_s_vitd",
#'   only.users.ok = FALSE, 
#'   data = DNFCSmanual,
#'   min.age = 1,
#'   max.age = 79,
#'   sex.label = "female",
#'   seed = 10,
#'   age.classes = c(0, 12, 19, 49, 79),
#'   dgts.distr = 1,
#'   weights.name = "w_demog_season_wk_wknd",
#'   spade.output.path = "0_SPADE_OUTPUT")
#' @export
f.spade3 <- 
	function (frml.ia.nonsu, frml.if.nonsu = "no.if", frml.ia.su, 
		frml.if.su = "no.if", frml.ia.supp, frml.if.supp, supp.user.name = "user", 
		only.users.ok = FALSE, data,	min.age = NULL, 	max.age = NULL,	
		sex.label = NULL, seed = NULL,  lambda = NULL, weights.name = NULL, 
		dt.pop = NULL, n.ppa = 100, spade.output.path = SPADE.OUTPUT.PATH, 
		output.name = NULL,	age.classes = NULL, prb=c(5, 10, 25, 50, 75, 90, 95)/100,	
		EAR.names = NULL, AI.names = NULL, UL.names = NULL, dgts = 3, dgts.distr = 0, 
		dgts.dri = 1, verbose = TRUE, plot.dev = 4, colours.ok = TRUE, 
		backtrans.nr = 2, fun.name = "spade3", subgroups.ok = FALSE, 
		bootstrap.ok = FALSE, boot3.ok = FALSE,	boot.dt.name = NULL,	
		save.last.spade.ok = FALSE, ia.method = NULL, csv.output.path = NULL )
{
#--------------------------------------------------------------------------
# f.spade3:
#  >>---------------------------------------------------------<<
#  >>     Statistical Program to Assess Dietary Exposure      <<
#  >>      3 part model for supplement intakes modelling      <<
#  >>---------------------------------------------------------<<
#  >>  f.spade3 uses f.spade in the follwing three ways       <<
#  >>  part 1: food intakes of non-supplement users           <<
#  >>          with option backtrans.nr = 3                   <<
#              output: spade3.part1.model and HI.pseudo.nonsu <<
#  >>  part 2: food intakes of supplement users               <<
#  >>          with option backtrans.nr = 4                   <<
#  >>          output: spade3.part2.model with $pseudo.sample <<
#  >>                  with age spade.weights food.fit        <<
#  >>  part 3: episodical intakes of supplements for s-users  <<
#  >>          with option backtrans.nr = 5                   <<
#  >>          output: spade3.part.model and HI.part3.supp  <<
#  >>          with columns age, alpha, beta, spade.weights   <<
#  >>  food and supplement intakes may be daily/episodically  <<
#  >>---------------------------------------------------------<<
#
# for the	age dependency is used:
#		a) for the amounts
#      - Box-Cox transformation
#      - fractional polynomials fp (R-package mfp) + lmer (R-p. lme4)
#      - Gaussian Quadrature for back-transformation
#   b) for the frequencies
#      - modelling intake frequencies by Beta-Binomial logit model (gamlss)
#        with cubic splines: ~cs(age) (R-package gamlss) or constant ~cs1
#      or
#      - fp or constant (lmer) with logistic normal model ~fp(age)or constant ~1
#
# backtrans.nr = 0: no back-transformation, output is only the model to be used
#                   in f.spade.backtrans
#                1: back-transformation by estimated model ((default))
#                   and all estimations of percentiles and percentages are
#                   estimated exactly (no covariables or only age as a co-var.)
#                2: back-transformation by pseudo sample alla la NCI
#                   and all estimations of percentiles and percentages
#                3: back-transformation by pseudo sample and output
#                   is the pseudo itself sample (used in f.spade3 or in
#                   f.spade.pseudo.calc)
#                4: output is spade3.part2.model with psample
#										         with age, weights, alpha and beta
#                   one case per individual (used in f.spade3)
#                5: output is psample with age, weights, food.fit
#                   one case per individual (used in f.spade3)
# pseudo sample is the final pseudo sample with age and hi and can
# be used by f.spade.pseudo.calc for estimating the percentiles and
# percentages of the habitual intake distributions per age
#
# R.ok     = FALSE (default) where possible Fortran programs are used (fast)
#            TRUE f.spade will use only R (time consuming)
#
# plot.dev = 1 screen
#            2 JPG (one plot per file)
#            3 WMF (one plot per file)
#            4 one pdf file (default)
#
# EXTRA OPTION 09-08-2011
#--------------------------------------------------------------------------
#=============================================================
# Note: it is possible that not all ages are covered with
#       supplement users. In this case min.age and max.age
#       are adapted for dt.users
#=============================================================
	R.ok <- FALSE
	lambda.orig <- lambda
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	if (backtrans.nr == 1)
		stop("f.spade3: backtrans.nr should be at least 2 for pseudo sampling")
	if (is.character(data)) {
		dt.name <- data
		dt.spade<- get(dt.name, pos = 1)
	} else {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt.spade <- data
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt.spade), ")") 
	
	if (f.is.tibble(dt.spade))
		dt.spade <- as.data.frame(dt.spade)
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)
	wh4compar <- wh2pr[["wh4compar"]] ; wh2pr <- wh2pr[["wh2pr"]] 
	
	#
	# Check of formulas and data
	# 
	weights.name.original <- weights.name
	if (!subgroups.ok & !bootstrap.ok) {
		
		f.set.seed(seed = seed, verbose = FALSE)
		
		if (fun.name == "spade3") { # EXTRA check
			
			weights.name.original <- weights.name
			weights.name <- f.set.weights(weights.name, dt.spade)
			dt.spade <- get("spade__data__with__weights", pos = 1)
			rm("spade__data__with__weights", pos = 1)
			
			if (!is.null(dt.pop))
				dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
			else
				dt.pop.name <- NULL
			
			frml_list <- f_check_arguments("spade3", 
				frml.ia.nonsu = frml.ia.nonsu, frml.if.nonsu = frml.if.nonsu, 
				frml.ia.su    = frml.ia.su,    	frml.if.su   = frml.if.su,
				frml.ia.supp  = frml.ia.supp, 	frml.if.supp  = frml.if.supp, 			
				supp.user.name = supp.user.name, only.users.ok = only.users.ok)
			info_list <- f_check_data(f.spade3, frml_list = frml_list, data = dt.spade, 
				name.data.orig = dt.name, min.age = min.age, max.age = max.age, 
				sex.label = sex.label, weights.name = weights.name, 
				fun.name = fun.name,	verbose = FALSE, data.comment = data.comment)
			spade_INFO <<- f_make_spade_INFO("spade3", main.fun.name = "f.spade3",
				frml_list = frml_list,
				info_list = info_list, 
				todo_list = list(age.classes = age.classes, 
					percentiles = prb, seed = seed, weights.name = weights.name.original, 
					dt.pop.name = as.character(substitute(eval(dt.pop)))[2],
					EAR.names = EAR.names, AI.names = AI.names, 	UL.names = UL.names),
				backtrans.nr = backtrans.nr, bootstrap.ok = bootstrap.ok, n.boot = NULL,
				n.ppa = n.ppa, seed = seed, percentiles = prb)
		}
	}
	clrs  <- f.spade.clrs(colours.ok)
	y.var.name      <- spade_INFO$y.var.name
	supp.var.name   <- spade_INFO$supp.var.name
	# 210907 sex.label is already o.k. if call is from f.spade.subgroups
	if (!subgroups.ok){
		sex.label    <- spade_INFO$sex.label
		sex.label.txt   <- spade_INFO$sex.txt
	} else
		sex.label.txt <- sex.label
	frml.if.non.txt <- spade_INFO$formula.if.nonsu
	frml.if.su.txt  <- spade_INFO$formula.if.su
	dt.nonsu.name   <- paste0(dt.name, ".nonsu")
	dt.su.name      <- paste0(dt.name, ".su")
	
	rm.exist(c(dt.nonsu.name, dt.su.name))
	
	dt.spade <- f.select(dt.spade, min.age = min.age, max.age = max.age,	
		sex.label = sex.label)
	
	lst <- is.na(dt.spade[, y.var.name])
	if (sum(lst) > 0) {
		ids <- unique(dt.spade[lst,"id"])
		f.catSink(paste("\nf.spade3:", length(ids),
				"individuals with missing value(s), NA's,  are eliminated"), wh = wh2pr)
		for (idid in ids)
			dt.spade <- dt.spade[dt.spade$id != idid,]
	}
	
	### NEXT LINES GAVE AN ERROR
	## Note 210913: in f.spade.subgroups the data sets don't have zeroes
	## Therefore f.spade3 doesn take the next statement but auments first the zeroes
	##	dt.spade$total <- dt.spade[, y.var.name] + dt.spade[, supp.var.name]
#	if (sum(dt.spade[, y.var.name] == 0) > 0 ){
#		lst <- dt.spade[, y.var.name] == 0
#		dt.spade[lst, y.var.name] <- 0.5 * min(dt.spade[!lst, y.var.name])
#	}
	
	if (!only.users.ok) {
		# Check if supp.user.name consists in 0 and 1
		if (!setequal(0:1, dt.spade[, supp.user.name])) {
			f.catSink(paste(
					"\n\n>>>>> f.spade3: problem with", supp.user.name, "which should only",
					"contain 0 (zeroes) and 1 (ones)",
					"\n>>>>>           however", supp.user.name, "contains the values\n>>>>>"), 
				obj = sort(unique(dt.spade[, supp.user.name])) , wh = c(1,3))	
			stop("f.spade3: ", supp.user.name, " must contain only 0 and 1")
		}
		dt.nonsu <- dt.spade[dt.spade[, supp.user.name] == 0,]
		#
		# Check if all supp.var.name values are zero
		#
		dt.nonsu[, supp.var.name] <- round(dt.nonsu[, supp.var.name], 1)
		if (sum(dt.nonsu[, supp.var.name] > 0) > 0){
			lst <- dt.nonsu[, supp.var.name] > 0
			ids2change <- unique(dt.nonsu[lst, "id"])
			stop("There are ", length(ids2change)," non-supplement users with ",
				sum(dt.nonsu[, supp.var.name] > 0), 	"positive supplement intakes.")
		}
		assign(dt.nonsu.name, dt.nonsu, pos = 1)
	}
	dt.users <- dt.spade[dt.spade[, supp.user.name] == 1,]
	assign(dt.su.name, dt.users, pos = 1)
	
# output name based on original data set
	
	output.name <- f.set.output.name("spade3", dt.name = dt.name, 
		min.age = min.age, max.age = max.age, sex.label = sex.label, 
		y.var.name = y.var.name, output.name = output.name, 
		bootstrap.ok = bootstrap.ok)
	output.model.name <-paste0(output.name, "_model")
	
	spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
		csv = csv.output.path, ia.method = ia.method)
	
	assign(output.model.name, 
		list(spade.version = spade_INFO[["SPADE.RIVM"]], dt.name = dt.name,
			formula.ia = frml.ia.su, formula.if = frml.if.su, y.var.name = y.var.name,
			supp.var.name = supp.var.name, supp.user.name = supp.user.name,
			sex.label = sex.label, sex.label.txt = sex.label.txt,	min.age = min.age,
			max.age = max.age, weights.name = weights.name, prb=prb, 
			.Random.seed.start = .Random.seed), pos = 1)
	
	if (!bootstrap.ok & is.null(boot.dt.name) ) {
		if (!subgroups.ok){
			assign("LOGBOOK.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
					output.name, "_logbook.txt"), pos = 1)
			assign("DETAILS.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
					output.name, "_details.txt"), pos = 1)
			f.catSink(paste0(
					"\nSPADE.RIVM version : ", packageVersion("SPADE.RIVM"),
					" (packaged on ", packageDate("SPADE.RIVM"), ")", 
					"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
				append = FALSE, where2print = wh2pr)
		} 
		
		if (!only.users.ok)	 # cnts = counts
			cnts <- data.frame( 
				user_type = c("never-users", "users"),
				number = c(length(unique(dt.nonsu$id)), length(unique(dt.users$id))),
				percentage = round(100 * c(length(unique(dt.nonsu$id)), 
						length(unique(dt.users$id)))/length(unique(dt.spade$id)),1))
		else
			cnts <- data.frame(
				names = c("number of never-users", "number of users"),
				counts = c(0, length(unique(dt.users$id))),
				percentage = round(100 * c(0, length(unique(dt.users$id)))/
						length(unique(dt.spade$id))))
		
		f.catSink(paste(
				"\n\n==================================================",
				"\nf.spade3 starts analysis for", dt.name,
				"\n==================================================\n"),  obj = cnts,
			wh = wh2pr)
	}
	
#============================================================================
# Part 1: modelling the daily intakes of non supplement users
#============================================================================
	if (!only.users.ok){
		f.catSink(paste(
				"\n============================================================",
				"\nf.spade3 : PART 1 intakes from food for non-supplement users",
				"\n============================================================\n"),
			wh = wh2pr)
		if (max(dt.users$age) < max.age)
			max.age.nonusers <- max(dt.users$age)
		else
			max.age.nonusers <- max.age
		if (min(dt.users$age) > min.age)
			min.age.nonusers <- min(dt.users$age)
		else
			min.age.nonusers <- min.age
		
		part1.output.name <- paste0(output.name,"_part1")
		HI.pseudo.nonsu <- f.spade(frml.ia.nonsu, frml.if.nonsu, data = dt.nonsu.name,
			min.age = min.age.nonusers, max.age = max.age.nonusers, 
			sex.label = sex.label, weights.name = weights.name, lambda = lambda.orig,	
			prb = prb, n.ppa = n.ppa, backtrans.nr = 3, norms.ok = FALSE, 
			EAR.names = EAR.names,	AI.names = AI.names, 	
			UL.names = UL.names, seed = seed, age.classes = age.classes, 
			dt.pop = dt.pop, plot.dev = plot.dev, output.name = part1.output.name, 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, verbose = verbose, 
			spade.output.path = spade.output.path,	colours.ok = colours.ok,
			bootstrap.ok = bootstrap.ok, boot3.ok = boot3.ok, 
			subgroups.ok = subgroups.ok, fun.name = "spade3",
			save.last.spade.ok = save.last.spade.ok)
#----------------------------------------------------------------------
# if only habitual intake distributions of supplements are needed
# all hi's in HI.pseudo.nonsu are set to zero.
# Note that in this way all zero's of nonU are distributed
# in the right way over the ages, according to the weights. (9-8-2011)
#----------------------------------------------------------------------
		qqq <- get(output.model.name, pos = 1)
		qqq$part1 <- get(paste0(part1.output.name, "_model"), pos = 1)
		# remove some big elements
		nms2remove <- c("pseudo.sample", "summary.model.ia")
		for (nm in nms2remove)
			qqq$part1 <- qqq$part1[names(qqq$part1) != nm]
		qqq$part1$lambda <- .Last_spade$lambda
		qqq$part1$var.inner.ia <- .Last_spade$var.inner.ia
		qqq$part1$var.between.ia <- .Last_spade$var.between.ia
		if (frml.if.nonsu != "no.if")
			qqq$part1$model.fit.BB <- .Last_spade$model.fit.BB
		qqq$part1$spade.HI.AM <- mean(HI.pseudo.nonsu[, "HI"])
		qqq$part1$spade.HI.AM.page <- 
			tapply(HI.pseudo.nonsu[, "HI"], HI.pseudo.nonsu[, "age"], mean)
		f.catSink(obj = qqq$part1$summary.model.ia, wh = 3)
		assign(output.model.name, qqq, pos = 1)
		rm.exist(paste0(part1.output.name, "_model"), pos = 1)
	} else {
		f.catSink(paste(
				"\n============================================================",
				"\nf.spade3 : PART 1 for non-supplement users is not used here ",
				"\n           since your option: only.users.ok = TRUE",
				"\n============================================================\n"),
			wh = wh2pr)
	}
	if (file.exists(paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",
			output.name,"_part1_model.bin")))
		file.remove(paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",
				output.name,"_part1_model.bin"))
#============================================================================
# Part 2: modelling the daily intakes from food of supplement users
#============================================================================
	f.catSink(paste(
			"\n============================================================",
			"\nf.spade3 : PART 2 amounts from food for supplement users",
			"\n============================================================\n"),
		wh = wh2pr)
	
	if (max(dt.users$age) < max.age)
		max.age.users <- max(dt.users$age)
	else
		max.age.users <- max.age
	if (min(dt.users$age) > min.age)
		min.age.users <- min(dt.users$age)
	else
		min.age.users <- min.age
	part2.output.name <- paste0(output.name,"_part2")
	f.spade(frml.ia.su, frml.if.su, data = dt.su.name, min.age = min.age.users,
		max.age = max.age.users,	sex.label = sex.label, weights.name = weights.name,
		lambda = lambda.orig,	prb = prb, n.ppa = n.ppa, backtrans.nr = 4, seed = seed,
		outlier.ok = FALSE, norms.ok = TRUE, EAR.names = EAR.names,	
		AI.names = AI.names,	UL.names = UL.names, age.classes = age.classes,
		dt.pop = dt.pop, automatic.ok = TRUE,	plot.dev = plot.dev, 
		output.name = part2.output.name, dgts = dgts,	dgts.distr =	dgts.distr,	
		dgts.dri = dgts.dri, verbose = verbose,	subgroups.ok = subgroups.ok, 
		fun.name = "spade3", colours.ok = colours.ok, 
		spade.output.path =	spade.output.path, boot3.ok =	boot3.ok, 
		bootstrap.ok = bootstrap.ok, save.last.spade.ok = save.last.spade.ok)
	
	if (!is.null(EAR.names)){
		if (length(EAR.names) == 1)
			EAR.names <- "spade.EAR.1"
		else
			EAR.names <- c("spade.EAR.1","spade.EAR.2")
	}
	if (!is.null(AI.names))
		AI.names <- "spade.AI"
	if (!is.null(UL.names)){
		if (length(UL.names) == 1)
			UL.names <- "spade.UL.1"
		else
			UL.names <- c("spade.UL.1","spade.UL.2")
	}
#---------------------------------------------------------------
# Take only first day for each personal prediction in order to
# combine the results of this part with the results of part3
#---------------------------------------------------------------
# Use pseudosampling for making the age-distribution-plots
# save the .Random.seed and use this by making pseudo.sample for users
# Attention: for this part no backtransformation is yet done!
#            so, no spade.HI.AM and spade.HI.AM.page are yet available
	qqq <- get(output.model.name, pos = 1)
	qqq$part2 <- get(paste0(part2.output.name, "_model"), pos = 1)
	nms2remove <- c("summary.model.ia")
	for (nm in nms2remove)
		qqq$part2 <- qqq$part2[names(qqq$part2) != nm]
	qqq$part2$lambda <- .Last_spade$lambda
	qqq$part2$var.inner.ia <- .Last_spade$var.inner.ia
	qqq$part2$var.between.ia <- .Last_spade$var.between.ia
	if (frml.if.nonsu != "no.if")
		qqq$part2$model.fit.BB <- .Last_spade$model.fit.BB
	
	##	print(head(qqq$part2$pseudo.sample))
	##	print(dim(qqq$part2$pseudo.sample))
	f.catSink(obj = qqq$part2$model.res.ia, wh = 3)
	if (!bootstrap.ok) {
		save(list=paste0(part2.output.name,"_model"),
			file=paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",output.name,
				"_part2_model.bin"))
		rseed.line209 <- .Random.seed  ### 20240824 Werkt dit wel???, vraag van Arnold
		f.spade.pseudo.sampling (paste0(part2.output.name, "_model"),
			n.ppa = n.ppa, prb = prb, plot.dev = plot.dev, dgts = dgts, R.ok = R.ok,
			automatic.ok = TRUE,	spade.output.path = spade.output.path,
			verbose = verbose, multiple.output.name = part2.output.name,
			colours.ok = colours.ok, bootstrap.ok = bootstrap.ok)
		qqq$part2[["spade.HI.AM"]] <- get(paste0(part2.output.name, "_model"))$spade.HI.AM
		qqq$part2[["spade.HI.AM.page"]] <- 
			get(paste0(part2.output.name, "_model"))$spade.HI.AM.page
		file.remove(paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",
				output.name,"_part2_model.bin"))
		if (plot.dev == 4) graphics.off()
	}
	assign(output.model.name, qqq, pos = 1)
	rm(list=paste0(part2.output.name, "_model"), pos = 1)	
#	cat("f.spade3; output part 2\n")
#	print(head(output.model$part2$pseudo.sample))
#	print(dim(output.model$part2$pseudo.sample))
#	f.ask.return(automatic.ok)
#============================================================================
# Part 3a: modelling the intake frequency of supplements by supplement users
#============================================================================
	f.catSink(paste(
			"\n============================================================",
			"\nf.spade3 : PART 3a - frequency of supplement intakes",
			"\n============================================================\n"), 
		wh = wh2pr)
	
	dt.users <- dt.spade[dt.spade[, supp.user.name] == 1,] 
	# New 20191223, to avoid errors
	assign(dt.su.name, dt.users, pos = 1) # in the frequency part
	
	part3a.model.name <- paste0(output.name, "_part3a")
	
	HI.part3a.supp <- f.spade(frml.ia.supp, frml.if.supp, data = dt.su.name,
		min.age = min.age, max.age = max.age, sex.label = sex.label, 
		weights.name = weights.name, lambda = lambda.orig,	prb = prb, n.ppa = n.ppa,
		backtrans.nr = 5, seed = seed, outlier.ok = FALSE,
		norms.ok = FALSE, age.classes = age.classes, dt.pop = dt.pop,
		automatic.ok = TRUE, plot.dev = plot.dev, 
		output.name = part3a.model.name, dgts = dgts,dgts.distr = dgts.distr, 
		dgts.dri = dgts.dri, verbose = verbose,	spade.output.path = spade.output.path, 
		boot3.ok = boot3.ok, colours.ok=colours.ok,	bootstrap.ok = bootstrap.ok, 
		subgroups.ok = subgroups.ok, fun.name = "spade3",
		save.last.spade.ok = save.last.spade.ok)
	
	qqq <- get(output.model.name, pos = 1)
	qqq$part3a <- get(paste0(part3a.model.name, "_model"), pos = 1)
	nms2remove <- c("res.BB")
	for (nm in nms2remove)
		qqq$part3a <- qqq$part3a[names(qqq$part3a) != nm]
	
	# f.summary.gamlss is used/printed in call above of f.spade
	
	if (sum(names(qqq$part3a$pseudo.sample) == "supp.alpha") > 0)
		BB.model.ok = TRUE
	else
		BB.model.ok = FALSE
	assign(output.model.name, qqq, pos = 1)
	rm.exist(paste0(part3a.model.name, "_model"), pos = 1)
	
# message("line 415 f.spade3")
#	cat("f.spade3; output part 3a\n")
#	print(head(HI.part3a.supp))
#	print(dim(HI.part3a.supp))
#f.ask.return(automatic.ok)
#============================================================================
# Part 3b: modelling the intake amounts of supplements by supplement user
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
	f.catSink(paste(
			"\n============================================================",
			"\nf.spade3 : PART 3b - amounts of supplement intakes",
			"\n============================================================\n"),
		wh = wh2pr)
	
	plot.title <- paste0("Regression tree of ", supp.var.name, " of ", dt.su.name,
		"\n", sex.label.txt," ; age ", min.age, "-", max.age)
	part3b.name <- paste0(output.name, "_part3b")
	
	yyy.tree <- f.spade.tree (frml.ia.supp, data = dt.users, weights.name =
			weights.name, verbose = verbose,supp.only.ok = FALSE, plot.dev = plot.dev,
		main = plot.title, dgts = dgts, spade.output.path = spade.output.path,
		output.name = part3b.name, fun.name = "spade3", bootstrap.ok = bootstrap.ok)
	
	if (backtrans.nr == 4) {
# Construct the complete sample set with all suppl.intakes equal to zero
# for non supplement users    we take only one row per individual
		yyy.non <- data.frame(id=sort(unique(dt.nonsu$id)))
		yyy.non <- cbind(yyy.non,matrix(0,ncol=1,nrow=nrow(yyy.non)))
		names(yyy.non)[-1] <- paste("supp.fit")
		yyy.tot <- rbind(yyy.tree,yyy.non)
		return(yyy.tot[order(yyy.tot$id),])
	}
	qqq <- get(output.model.name, pos = 1)
	qqq$part3b <- get(paste0(part3b.name, "_model"), pos = 1)
	
	if (verbose)
		f.catSink(object2print = qqq$part3b$res.rpart.tree, wh = wh2pr)
	assign(output.model.name,qqq, pos = 1)
	
	if (save.last.spade.ok)
		assign(".Last_spade_spade3", qqq, pos = 1)
	rm(list=paste0(part3b.name, "_model"), pos = 1)
	output.model <- get(output.model.name, pos = 1)
#======================================================================
# Merge HI.psample.supp (spade3.part3a) with the supplement HI's
#======================================================================
	f.catSink(paste(
			"\n============================================================",
			"\nf.spade3 : calculation of percentiles and percentages",
			"\n============================================================\n"),
		wh = wh2pr)
	
	ps.yes <- merge(HI.part3a.supp,yyy.tree,by=c("id","id"),suffi=c("",".yyy"))
	if (BB.model.ok)
		ps.colnames <- c("id","age","spade.times","supp.alpha","supp.beta",
			"supp.fit")
	else
		ps.colnames <- c("id","age","spade.times","supp.nu","supp.sigma",
			"supp.fit")
	ps.yes <- ps.yes[,ps.colnames]
#======================================================================
# Put also the HI's from food for supplement users in HI.psample.su
# from spade3.part2 with name food.fit
#======================================================================
#-------------------------------------------------------------
# START pseudo sampling supplements from food and supplements
#-------------------------------------------------------------
	n.ps <- nrow(ps.yes)
	n.ps.su <- sum(ps.yes$spade.times)
	f.catSink(paste(
			"f.spade3 pseudo sampling part 2+3:\n   pseudo sample has",
			n.ps.su,"rows\n"), wh = 3)
#====================================================================
# Prepare the complete pseudo sample (2 + 3a&3b) on the linear scale
# with expanding everyone by its own spade.times
#====================================================================
	ps.su <- merge(output.model$part2$pseudo,ps.yes,by=c("id","id"),
		suffixes=c(".z",""))
	ps.su <- ps.su[rep(1:n.ps,ps.su$spade.times),]
#--------------------------------------------------------------------------
# Generating the habitual food.intakes by back-transformation
#--------------------------------------------------------------------------
	.Random.seed <- .Random.seed
	ps.su[,"food.fit"] <- ps.su[,"food.fit"] + rnorm(n.ps.su, 0,
		sqrt(output.model$part2$var.between.ia))
	ps.su[,"food.fit"] <- f.gauss.quad(ps.su[,"food.fit"],
		sqrt(output.model$part2$var.inner.ia),output.model$part2$lambda, R.ok=R.ok)
	if (frml.if.su != "no.if")
		if (BB.model.ok)
			ps.su[,"food.fit"] <- ps.su[,"food.fit"] *
				rbeta(n.ps.su,ps.su[,"food.alpha"],ps.su[,"food.beta"])
		else
			ps.su[,"food.fit"] <- ps.su[,"food.fit"] * f.logit.inverse(
				rnorm(n.ps.su,ps.su[,"food.nu"],ps.su[,"food.sigma"]))
#--------------------------------------------------------------------------
# Predict the habitual supplement intakes (always not daily intakes)
#--------------------------------------------------------------------------
	if (BB.model.ok)
		ps.su[,"supp.fit"] <- ps.su[,"supp.fit"] *
			rbeta(n.ps.su,ps.su[,"supp.alpha"],	ps.su[,"supp.beta"])
	else
		ps.su[,"supp.fit"] <- ps.su[,"supp.fit"] * f.logit.inverse(
			rnorm(n.ps.su,ps.su[,"supp.nu"],ps.su[,"supp.sigma"]))
#--------------------------------------------------------------------------
# Generating the final habitual intakes for supplement users
#--------------------------------------------------------------------------
	HI.pseudo.su <- matrix(0,n.ps.su,2)
	HI.pseudo.su[,1] <- ps.su[,"age"]
	HI.pseudo.su[,2] <- ps.su[,"food.fit"] + ps.su[,"supp.fit"]
	HI.pseudo.su <- data.frame(HI.pseudo.su)
	names(HI.pseudo.su) <- c("age","HI")
#------------------------------------------------------------------
# Preparing some plots containing also original data
# for which we have to estimate the (weighted) mean intake per age
#------------------------------------------------------------------
	dt.work <- f.select(get(output.model$part2$dt.name, pos = 1),
		output.model$part2, rm.outliers.ok = TRUE)
	dt.work$consump <- dt.work[,supp.var.name]
	dt.work$consump [dt.work$consump > 0] <- 1
	dt.work$tot.intake <- dt.work[,y.var.name] + dt.work[,supp.var.name]
	dt.pos <- dt.work[dt.work[, supp.var.name] > 0,]
	sex.age.line <- paste0("\n",	sex.label.txt, "  ;  age ", min.age, "-", max.age)
	if (BB.model.ok) {
		intake.prob.supp <- rbeta(n.ps.su,ps.su[,"supp.alpha"],
			ps.su[,"supp.beta"])
		main.ttl <- paste("BB model: intake frequency for",supp.var.name,"in",
			output.model$part2$dt.name, sex.age.line,"\n",n.ppa,
			"pseudo indiv. per individual are simulated")
	} else {
		intake.prob.supp <- f.logit.inverse(rnorm(n.ps.su,ps.su[,"supp.nu"],
				ps.su[,"supp.sigma"]))
		main.ttl <- paste("logistic normal model: intake frequency for",
			supp.var.name,"in",	output.model$part2$dt.name, sex.age.line,"\n",
			n.ppa,	"pseudo indiv. per individual are simulated")
	}
#---------------------------------------------------------------------------
# Start of estimation of distribution percentiles
# and percentages above/below a threshold
# Note: if there are users and non users we have
# HI.Pseudo.nonsu = pseudo sample y.var.name for non-supplement users
# ps.su           = pseudo sample with y.var.name users (food.fit) 
#                   + supplement fit (supp.fit
# HI.Pseudo.su    = pseudo sample y.var.name (food.fit+supp.fit) for users
# HI.pseudo.total = pseudo sample for all particiapans (rbind(2 HI.pseudos))
# This allows us to make 5 output tables, 
# 1) for total                    [output.table]
# 2) one for non-supplement users [output.part1] 
# 3) y.var.name for users         [output.part2]
# 4) supplement HI for users      [output.part3]
# 5) y.var.name (total) for users [outout.part23]
#
# NEW 202205 Next tables:
# 1) HItotALL       total intake for all participants
# 2) HItotUser      total intake for supplement users
	
# 3) HIfdALL    intake from food only for all participants
# 4) HIfdNonU   intake from food only for non supplement users
# 5) HIfdUser   intake from food only for supplement users
#
# 6) HIsupALL         intake from supplement for all participants
# 7) HIsupUser   intake from supplement for supplement users
#---------------------------------------------------------------------------
	if (!only.users.ok){
		output.part1 <- f.spade.pseudo.calc (HI.pseudo.nonsu, dt.name, y.var.name,
			prb=prb, EAR.names = EAR.names,	
			AI.names = AI.names , UL.names = UL.names, age.classes = age.classes,
			output.name = output.name, write.AI2.ok = FALSE)
	} else {
		HI.pseudo.nonsu <- NULL
		output.part1 <- NULL
	}
	
	# New 20220524 to add the tables HIfdALL and HIsupALL
	HI.pseudo <- ps.su[, c("age", "age", "food.fit", "supp.fit")]
	names(HI.pseudo)[2] <- "HI"
	HI.pseudo [, "HI"] <- 
		HI.pseudo[, "food.fit"] + HI.pseudo[, "supp.fit"]
	HI.pseudo["users"] <- 1
	
	if (!only.users.ok){
		# 20221124 HI.pseudo.nonsu gets the same format as HI.pseudo for rbind
		# Attention, 2 options: 1-part model has 2 cols, 2-part model has 4 cols
		if (ncol(HI.pseudo.nonsu) == 2) 
			HI.pseudo.nonsu <- cbind(HI.pseudo.nonsu, HI.pseudo.nonsu)
		names(HI.pseudo.nonsu)[3:4] <-c("food.fit", "supp.fit") 
		HI.pseudo.nonsu[, 3] <- HI.pseudo.nonsu[, 2]
		HI.pseudo.nonsu[, 4] <- 0
		HI.pseudo.nonsu["users"] <- 0
		HI.pseudo <- rbind(HI.pseudo.nonsu, HI.pseudo)
	}
	
	#-------------------------------------
	# Next lines where missing 202411203
#-------------------------------------
	if (backtrans.nr == 3)
		return(HI.pseudo)
	
	output.tables <- list(
		HItotALL = 
			f.spade.pseudo.calc (HI.pseudo[, c("age", "HI")], dt.name, y.var.name,
				prb = prb, EAR.names = EAR.names,	AI.names = AI.names, UL.names = UL.names, 
				age.classes = age.classes, output.name = output.name, write.AI2.ok = TRUE),
		
		HItotUser = 
			f.spade.pseudo.calc (HI.pseudo[HI.pseudo[, "users"] == 1, c("age", "HI")], 
				dt.name,	y.var.name, prb = prb, EAR.names = EAR.names,	AI.names = AI.names , 
				UL.names = UL.names, age.classes = age.classes, output.name = output.name, 
				write.AI2.ok = FALSE),
		
		HIfdALL = 
			f.spade.pseudo.calc (HI.pseudo[, c("age", "food.fit")], dt.name, 
				y.var.name, prb = prb, EAR.names = EAR.names,	AI.names = AI.names , 
				UL.names = UL.names, age.classes = age.classes, output.name = output.name, 
				write.AI2.ok = FALSE),
		
		HIfdNonU =
			f.spade.pseudo.calc (
				HI.pseudo[HI.pseudo[, "users"] == 0, c("age", "food.fit")],
				dt.name, y.var.name, prb = prb, EAR.names = EAR.names,	AI.names = AI.names, 
				UL.names = UL.names, age.classes = age.classes, output.name = output.name, 
				write.AI2.ok = FALSE),
		
		HIfdUser =
			f.spade.pseudo.calc (
				HI.pseudo[HI.pseudo[, "users"] == 1, c("age", "food.fit")],
				dt.name, y.var.name, prb = prb, EAR.names = EAR.names,	AI.names = AI.names, 
				UL.names = UL.names, age.classes = age.classes, output.name = output.name, 
				write.AI2.ok = FALSE),
		
		HIsupALL = 
			f.spade.pseudo.calc (HI.pseudo[, c("age", "supp.fit")], dt.name, y.var.name,
				prb = prb, EAR.names = EAR.names,	AI.names = AI.names, UL.names = UL.names, 
				age.classes = age.classes, output.name = output.name, write.AI2.ok = TRUE),
		
		HIsupUser = 
			f.spade.pseudo.calc (
				HI.pseudo[HI.pseudo[, "users"] == 1, c("age", "supp.fit")],
				dt.name, y.var.name, prb = prb, EAR.names = EAR.names,	AI.names = AI.names, 
				UL.names = UL.names, age.classes = age.classes, output.name = output.name, 
				write.AI2.ok = FALSE)
	)
	
	if (subgroups.ok){		
		dt.spade$total <- dt.spade[, y.var.name] + dt.spade[, supp.var.name]
		sample.stats <- list(sample.AM = mean(dt.spade$total), w.sample.AM = NULL)
		if (!is.null(weights.name.original)) 
			sample.stats$w.sample.AM <- weighted.mean(dt.spade$total,	
				dt.spade[,weights.name.original]/mean(dt.spade[,weights.name.original]))
		
		if (!bootstrap.ok){
			# new 20230331 results variances part 1 and part2 (10 lines)
			qqq <- get(output.model.name, pos = 1)
			res.vars <- data.frame(
				part1_never.users = c(qqq$part1$var.inner.ia, qqq$part1$var.between.ia, 
					qqq$part1$var.inner.ia/qqq$part1$var.between.ia),
				part2_users = c(qqq$part2$var.inner.ia, qqq$part2$var.between.ia, 
					qqq$part2$var.inner.ia / qqq$part2$var.between.ia),
				row.names = c("var.inner", "var.between", "ratio inner/between"))
			res.vars<- signif (res.vars, digits = dgts)
			f.catSink("\nf.spade3: results variance estimations FOOD intake amounts\n", 
				obj = res.vars, wh = wh4compar)
			
			f.catSink("\nf.spade3: comparison of final/total habitual intakes\n", 
				wh = wh4compar)
			f.comparison.means(sample.stats,	HIdata = HI.pseudo, y.var.name = y.var.name, 
				weights.name = weights.name.original,	dt.pop = dt.pop, 
				digits = dgts, wh = wh4compar)
		}
		# Note: columns are: age , HI , food.fit , supp.fit , users
		return(HI.pseudo)
	}
	
	if (bootstrap.ok || !is.null(boot.dt.name))
		return(output.tables)
	
	f.write.xlsx(x = output.tables, path.name = spade.output.path, 
		file.name = output.name)
# The same names are used in f.spade.bootstrap
	
	assign(paste0(output.name,"_table") ,output.tables, pos = 1)
	save(list=paste0(output.name,"_table"),
		file=paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",
			output.name,"_table.bin"))
	
	if (!only.users.ok) {
		dt.work.nonsu <- f.select(get(dt.nonsu.name, pos = 1), min.age = min.age,
			max.age=max.age,sex.label=sex.label)
		HI.pseudo.total <- rbind(HI.pseudo.nonsu[, c("age", "HI")], HI.pseudo.su)
	} else
		HI.pseudo.total <- HI.pseudo.su
	## Calculation of the intermediate result for supplement users
#	output.part23 <- 	f.spade.pseudo.calc (HI.pseudo.su, dt.name, y.var.name,
#		prb = prb, EAR.names = EAR.names,	 
#		AI.names = AI.names, UL.names = UL.names,	age.classes = age.classes,
#		output.name=output.name, write.AI2.ok = FALSE)
	if (boot3.ok) {
		output.years <- f.spade.pseudo.calc(HI.pseudo, dt.name, y.var.name, 
			prb=prb, EAR.names=EAR.names, 
			AI.names=AI.names, UL.names=UL.names, age.classes = NULL, 
			output.name=output.name,write.AI2.ok = TRUE)
		assign("spade3.boot.output.years",output.years,pos=1)
	} 
	output.total <- f.spade.pseudo.calc(HI.pseudo, dt.name, y.var.name, 
		prb=prb, EAR.names = EAR.names, 
		AI.names=AI.names, UL.names=UL.names, age.classes = age.classes, 
		output.name=output.name,write.AI2.ok = TRUE)
#----------------------------------------------------------------
# Plots for HI for total
#----------------------------------------------------------------
	
	output.name.final <- paste0(output.name, "_final")
	if (plot.dev == 4)
		f.dev.on (plot.dev, spade.output.path, output.name.final)
	
	n.pred <- 1 + length(prb)
	if (n.pred >= 4){
		if (sum(prb ==  0.5) == 1){
			prb2plot <- c(1, 2, 1 + match(0.50, prb), n.pred)
		} else{
			prb2plot <- c(1, 2, ceiling((n.pred - 1)/2) + 1, n.pred)
		}
	} else
		prb2plot <- 1 : n.pred
# prb2plot are the columns in out.calc to use (incl. AM)
# prb are the prb's to use
	prb <- prb [prb2plot[-1] - 1]
	
	if (!only.users.ok) {
# Final plots of the 7 result tables
		
		USERS <- HI.pseudo[, "users"] == 1
		
		# HItotALL
		f.spade3.plot(HI.pseudo, output.tables[["HItotALL"]][, prb2plot], dt.name, 
			dt.work = rbind(dt.work.nonsu,	dt.users),	y.var.name = y.var.name, 
			supp.var.name = supp.var.name, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": total ", y.var.name, " for users and never-users", 
				sex.age.line), colours.ok = colours.ok)
		
		# HItotUser
		f.spade3.plot(HI.pseudo[USERS, ], 
			output.tables[["HItotUser"]][, prb2plot], dt.name, 
			dt.work = dt.users,	y.var.name = y.var.name, 
			supp.var.name = supp.var.name, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": total ", y.var.name, " for supplement users ", 
				sex.age.line), colours.ok = colours.ok)
		
		# HIfdALL
		f.spade3.plot(HI.pseudo[, c("age", "food.fit")],  
			output.tables[["HIfdALL"]][, prb2plot], 
			dt.name, dt.work = dt.work.nonsu,	y.var.name = y.var.name, 
			supp.var.name = NULL, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": ", y.var.name, " from food for users and ",
				"nonU", sex.age.line), colours.ok = colours.ok)
		
		# HIfdNonU
		f.spade3.plot(HI.pseudo[!USERS, c("age", "food.fit")],  
			output.tables[["HIfdNonU"]][, prb2plot], 
			dt.name, dt.work = dt.work.nonsu,	y.var.name = y.var.name, 
			supp.var.name = NULL, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": food ", y.var.name, " from food for nonU", 
				sex.age.line), colours.ok = colours.ok)
		
		## HIfdUser
		f.spade3.plot(HI.pseudo[USERS, c("age", "food.fit")], 
			output.tables[["HIfdUser"]][, prb2plot], 
			dt.name, dt.work = dt.users,	y.var.name = y.var.name, 
			supp.var.name = NULL, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": ", y.var.name, " from food for supplement users", 
				sex.age.line), colours.ok = colours.ok)
		
		# HIsupALL
		f.spade3.plot(HI.pseudo[, c("age", "supp.fit")],  
			output.tables[["HIsupALL"]][, prb2plot], 
			dt.name, dt.work = dt.work.nonsu,	y.var.name = y.var.name, 
			supp.var.name = NULL, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": ", y.var.name, " from supplements for users and ",
				"nonU", sex.age.line), colours.ok = colours.ok)
		
		# HIsupUser
		f.spade3.plot(HI.pseudo[USERS, c("age", "supp.fit")],  
			output.tables[["HIsupUser"]][, prb2plot], 
			dt.name, dt.work = dt.work.nonsu,	y.var.name = y.var.name, 
			supp.var.name = NULL, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": ", y.var.name, " from supplements for supplement ", 
				"users", sex.age.line), colours.ok = colours.ok)
	} else {
		# There are only supplement users and therefor only three output tables
		# HItotUser
		f.spade3.plot(HI.pseudo[USERS, c("age", "HI")], 
			output.tables[["HItotUser"]][, prb2plot], dt.name, 
			dt.work = dt.users,	y.var.name = y.var.name, 
			supp.var.name = supp.var.name, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": total ", y.var.name, " for sample with only ",
				"supplement users ", sex.age.line), colours.ok = colours.ok)
		
		f.spade3.plot(HI.pseudo[USERS, c("age", "food.fit")], 
			output.tables[["HIfdUser"]][, prb2plot], dt.name, 
			dt.work = dt.users,	y.var.name = y.var.name, 
			supp.var.name = supp.var.name, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": food ", y.var.name, " for sample with only ",
				"supplement users ", sex.age.line), colours.ok = colours.ok)
		
		f.spade3.plot(HI.pseudo[USERS, c("age", "supp.fit")], 
			output.tables[["HIsupUser"]][, prb2plot], dt.name, 
			dt.work = dt.users,	y.var.name = y.var.name, 
			supp.var.name = supp.var.name, prb = prb, age.classes = age.classes, 
			plot.dev = plot.dev, output.name = output.name.final,	automatic.ok = TRUE, 
			main = paste0(dt.name,": food ", y.var.name, " for sample with only ",
				"supplement users ", sex.age.line), colours.ok = colours.ok)
	}
	if (plot.dev == 4) graphics.off()
	
#============================================================================
# PRINT Summary of results (7 or 3 tables)
#============================================================================
	
	if (!only.users.ok)
		qqq.1 <- f.round.table(output.tables[["HIfdNonU"]], n.pred, 
			dgts.distr, dgts.dri)
	qqq.23 <- f.round.table(output.tables[["HItotUser"]], n.pred, 
		dgts.distr, dgts.dri)
	qqq.total <- f.round.table(output.tables[["HItotALL"]], n.pred, 
		dgts.distr, dgts.dri)
	
	f.catSink(paste0(
			"\n\n===========================================================",
			"\n                  f.spade3: summary results",
			"\n===========================================================",
			"\n   Date        = ", date(),
			"\n   Version     = ", .Last_spade$version,
			"\n   Dataset     = ", dt.name,
			"\n   Compound    = ", y.var.name,
			"\n   Supplement  = ", supp.var.name,
			"\n   Selection   = ", 
			sex.label, " in age of [", min.age, ",",	max.age, "]"), wh = 3)
	
	if (!only.users.ok) {
		f.catSink(paste(
				"\n\n--------------------------------------------------",
				"\n Part1: intakes from food by non-supplement users",
				"\n--------------------------------------------------",
				"\n\n   Model for intake amount   :",
				paste(as.character(output.model$part1$formula.ia)[c(2,1,3)],
					collapse = ""),
				{
					if (frml.if.nonsu =="no.if")
						"\n   Model for intake frequency: \"no.if\""
					else
						paste0("\n   Model for intake frequency: ",
							paste(as.character(output.model$part1$formula.if)[c(2,1,3)],
								collapse=""))},
				"\n\n   *** Box Cox transformation with lambda =",
				round(output.model$part1$res.BC$lambda, dgts),  paste0("(",
					round(output.model$part1$res.BC$LB, dgts), ",",
					round(output.model$part1$res.BC$UB, dgts), ")")), wh = 3)
		if (output.model$part1$lambda < 0) {
			f.catSink(paste(
					"\n===>>> lambda < -0.25 means very skewed data",
					"\n===>>> probably very high outliers present",
					"\n===>>> try in call to f.spade the option: lambda = 0"), wh = 3)
		}
		f.catSink("\n\n   Mixed effects model\n", 
			obj = output.model$part1$summary.model.ia$fit.variances , wh = 3) 
		f.catSink(paste(
				"\n\n   within-individual variance  =",
				signif (output.model$part1$var.inner.ia,dgts),
				"\n   between-individual variance =",
				signif (output.model$part1$var.between.ia,dgts),
				"\n   ratio var.inner/var.between for intake amounts =",signif (
					output.model$part1$var.inner.ia/output.model$part1$var.between.ia,
					dgts), "\n"), wh = 3)
		if (!is.null(weights.name.original))
			obs.mean.p1 <-	weighted.mean(dt.nonsu[, y.var.name], 
				w = dt.nonsu[, weights.name.original])
		else	
			obs.mean.p1 <- mean(dt.nonsu[, y.var.name] + dt.nonsu[, supp.var.name])
		f.comparison.means(obs.mean.p1, mean(HI.pseudo.nonsu[, "HI"]),	wh = 3,
			digits = dgts)
		f.catSink(
			"\n\nf.spade3: habitual intakes from only food (non supp. users)\n",
			obj = qqq.1, width = 200, wh = 3)
	} else
		obs.mean.p1 <- NULL
	
	f.catSink(paste(
			"\n\n\n--------------------------------------------------",
			"\n Part2: intakes from food by supplement users",
			"\n--------------------------------------------------",
			"\n\n   Model for intake amount   :",
			paste(as.character(output.model$part2$formula.ia)[c(2,1,3)],
				collapse=""),
			{
				if (frml.if.su =="no.if")
					"\n   Model for intake frequency: \"no.if\""
				else
					paste("\n   Model for intake frequency:",
						paste(as.character(output.model$part2$formula.if)[c(2,1,3)],
							collapse=""))
			},
			"\n\n   *** Box Cox transformation with lambda =",
			round(output.model$part2$res.BC$lambda,dgts), paste0("(",
				round(output.model$part2$res.BC$LB,dgts), ",",
				round(output.model$part2$res.BC$UB,dgts), ")")), wh = 3)
	if (output.model$part2$lambda < 0) {
		f.catSink(paste(
				"\n===>>> lambda < -0.25 means very skewed data",
				"\n===>>> probably very high outliers present",
				"\n===>>> you might try in call to f.spade: lambda = 0"), wh = 3)
	}
	f.catSink("\n\n   Mixed effects model\n", 
		obj = output.model$part2$model.res.ia$fit.variances, wh = 3)
	f.catSink(paste(
			"\n\n   within-individual variance  =",
			signif (output.model$part2$var.inner.ia,dgts),
			"\n   between-individual variance =",
			signif (output.model$part2$var.between.ia,dgts),
			"\n   ratio var.inner/var.between for intake amounts =", signif (
				output.model$part2$var.inner.ia/output.model$part2$var.between.ia,
				dgts), "\n"), wh = 3)
	if (!is.null(weights.name.original))
		obs.mean.p2 <-	weighted.mean(dt.users[, y.var.name],	
			w = dt.users[, weights.name.original])
	else	
		obs.mean.p2 <- mean(dt.users[, y.var.name])
	f.comparison.means(obs.mean.p2, mean(ps.su[, "food.fit"]), digits = dgts,
		wh = 3)
	f.catSink("\n\nf.spade3: habitual intakes from food (suppl. users)\n",
		obj = f.round.table(output.tables[["HIfdUser"]], dgts, dgts.distr, 
			dgts.dri),  width = 200, wh = 3)
	
	f.catSink(paste(
			"\n\n-------------------------------------------------------------",
			"\n Part3a: supplement intake frequencies from supplement users",
			"\n-------------------------------------------------------------",
			"\n   Model for intake frequency:\n   mu.formula=",
			output.model$part3a$BB.best.formula[1], "\n\n   ",
			"sigma.formula =", output.model$part3a$BB.best.formula[2], "\n\n"), 
		wh = 3,	width = 80)
	f.catSink(
		obj = summary(output.model$part3a$model.fit.BB, type = "qr", robust = TRUE), 
		wh = 3,	width = 80)
	f.catSink("\n", obj = output.model$part3a$res.gamlss.diagnostics, wh = 3)
	
	f.catSink(paste(
			"\n\n-------------------------------------------------------------",
			"\n Part3b: supplement intake amounts from supplement users",
			"\n-------------------------------------------------------------\n\n"), 
		wh = 3)
	if (as.character(output.model$part3b$frml.ia.supp)[3] == "1")
		f.catSink("\n\n   Model for intake amount   : predictions are randomly",
			"taken from observed habitual supplement intakes\n", wh = 3)
	else {
		f.catSink(paste("\n\n   Model for intake amount : predictions",
				"based on fitted regression tree:\n"), 
			obj = output.model$part3b$res.rpart.tree, wh = 3)
	}
	f.catSink(paste(
			"\n   Individuals with positive (habitual) intake  =",
			output.model$part3b$nrow.yyy.pos,
			"\n   Individuals with zero supplement intakes     =",
			output.model$part3b$nrow.yyy.zero,"\n\n"), wh = 3)
	
	if (!is.null(weights.name.original))
		obs.mean.p3 <- weighted.mean(dt.users[, supp.var.name], 
			w = dt.users[, weights.name.original])
	else
		obs.mean.p3 <- mean(dt.users[, supp.var.name])
	f.comparison.means(obs.mean.p3, mean(ps.su[, "supp.fit"]), digits = dgts, 
		wh = 3)
	f.catSink(paste(
			"\n\nf.spade3: habitual intakes from only supplements", "(supp. users)\n"), 
		obj = f.round.table(output.tables[["HIsupUser"]], dgts, dgts.distr, 
			dgts.dri), width=150, wh = 3)
# Total intake supplement users
	if (!is.null(weights.name.original))
		obs.mean.p23 <- weighted.mean(dt.users[, y.var.name] + 
				dt.users[, supp.var.name], w = dt.users[, weights.name.original])
	else
		obs.mean.p23 <- mean(dt.users[, y.var.name] + dt.users[, supp.var.name])
	f.catSink(paste("\n\nf.spade3: habitual intakes from food + supplements",
			"(supp. users)\n\n"), wh = 3)
	f.comparison.means(obs.mean.p23, 
		mean(ps.su[, "food.fit"] + ps.su[, "supp.fit"]), digits = dgts, wh = 3)
	
	f.catSink(paste(
			"\n\nf.spade3: habitual intakes from food+supplements",
			"(supp. users)\n"), obj = qqq.23, width = 200, wh = 3)
#
#
#------------------------------------------------
# Comparison of intake means of sample and model
#------------------------------------------------
#
#----------------------
# Non supplement users
#----------------------
	f.catSink(paste(
			"\n\n===================================================================",
			"\n f.spade3: comparison of sample versus modelled (weighted) mean",
			"\n===================================================================\n",
			"\nIn console: first all model fits, then all usual intake tables",
			"\nIn logbook: model fit and habitual intakes together for each part",
			"\n===================================================================\n"), 
		wh = wh2pr)
	if (!only.users.ok){
		f.catSink(paste(
				"\n  ========================================",
				"\n  non supplement users",y.var.name,
				"\n  ========================================",
				"\n   total intake from food and no supplement use",
				"\n    number of individuals =", length(unique(dt.nonsu$id)), "\n"),	
			wh = wh2pr)
		f.comparison.means(obs.mean.p1, mean(HI.pseudo.nonsu$HI), wh = wh2pr, 
			digits = dgts) 
		f.catSink(obj = f.round.table(qqq.1, n.pred = n.pred, dgts.distr = dgts.distr, 
				dgts.dri = dgts.dri), width = 200, wh = wh2pr)
	}
#----------------------------------------
# Supplement users intake only from food
#----------------------------------------
	f.catSink(paste(
			"\n  ====================================",
			"\n  supplement users", y.var.name,
			"\n  ====================================",
			"\n    number of individuals =", length(unique(dt.users$id)),"\n"), 
		wh = wh2pr)
	f.catSink(paste("\n\n   intake from only food (supp. users)\n"), wh = wh2pr)
	f.comparison.means(obs.mean.p2, mean(ps.su$food.fit), digits = dgts, 
		wh = wh2pr) 
	f.catSink(obj = f.round.table(output.tables[["HIfdUser"]], 
			n.pred, dgts.distr, dgts.dri), width = 200, wh = wh2pr)
#-----------------------------------------------
# Supplement users intake only from supplements
#-----------------------------------------------
	f.catSink(paste("\n\n   intake from only supplements (supp. users)\n"), 
		wh = wh2pr)
	f.comparison.means(obs.mean.p3, mean(ps.su$supp.fit), digits = dgts,
		wh = wh2pr)
	f.catSink(obj = f.round.table(output.tables[["HIsupUser"]], n.pred, 
			dgts.distr, dgts.dri), width = 200,wh = wh2pr)
#----------------------------------------------------
# Supplement users total intake from food+supplements
#-----------------------------------------------------
	f.catSink("\n\n   total intake from food+supplements (supp. users)\n", 
		wh = wh2pr)
	f.comparison.means(obs.mean.p23,	mean(ps.su[, "food.fit"] + 
				ps.su[, "supp.fit"]), digits = dgts, wh = wh2pr)
	f.catSink(obj = qqq.23, wh = wh2pr)
#----------------------------------------------
# All users total intake from food+supplements
#----------------------------------------------
	dt.spade$total <- dt.spade[, y.var.name] + dt.spade[, supp.var.name]
	if (!is.null(weights.name.original)) 
		obs.mean.t <- weighted.mean(dt.spade$total,	dt.spade[, weights.name.original])
	else
		obs.mean.t <- mean(dt.spade$total)
	f.catSink(paste(
			"\n  ====================================",
			"\n  all users with total intake of",y.var.name,
			"\n  ====================================\n"), wh = wh2pr)
	f.comparison.means(obs.mean.t, mean(HI.pseudo[, "HI"]), digits = dgts, 
		wh = wh2pr)
#----------------------------------------------------
	f.catSink(paste(
			"\nspade output table for  ", y.var.name, "\n",
			"\n\nf.spade3: habitual intakes from food+supplements",
			"(all users)\n"), obj = qqq.total, width = 200, wh = wh2pr)
	
#				if (file.exists(paste0(csv.output.path,output.name,"_AI2.csv")))
#				  file.append(paste0(csv.output.path,output.name,"_AI2.csv"),
#						past0e(csv.output.path,output.name,"_AI2.csv"))
	
	if (!bootstrap.ok){
		save(list = output.model.name,
			file = paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/",
				output.name, "_model.bin"))
	}
	## 20201010 f.write.csv(output = output.table, spd.outpth = spade.output.path, 
	## 20201010 filename = output.name, type = "HI")
	if (!bootstrap.ok & is.null(boot.dt.name)){
		f.catSink(paste(
				"\n\nAll the output tables are reported also in ",
				"\nthe _logbook.txt file and the Excel output file",
				"\n\nConfidence intervals: check first the plots and logbooks,",
				"\n                      next use f.spade.bootstrap.\n\n"), wh = wh2pr)
		f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
	}
# Next statement allows to not remove the model object. This is needed 
# for the development of the function f.spade3 and f.spade.bootstrap
	if (TRUE)  {
		rm.exist(paste0(output.name,"_model"), pos = 1)
		rm.exist(output.model.name, pos = 1)
	}
	if (fun.name == "spade3"){
		rm.exist(c(".MESSAGE_FOLDERS","SPADE.FOLDERS", "DETAILS.flnm", "LOGBOOK.flnm",
				ls(pat = "_table", pos = 1), "spade_INFO", "spade.EAR.1", "spade.EAR.2", 
				"spade.AI", "spade.UL.1", "spade.UL.2",	"spade.dt.ia", "spade.dt.if", 
				"spade.dt.pop",	"spade.dt.pred", paste0(output.name, "_model"), 
				ls(pat = "nonsu", pos = 1), ".spade.plot.nr",
				"SP.AI.men", "SP.AI.women", "SP.EAR.men", "SP.EAR.women", "SP.UL.men", 
				"SP.UL.women"))  
	}
	# 20241210 This removes res.su, but not res.subgroups!
	tmpRm <- ls(pat = "\\.su", pos = 1)
	tmpRm <- tmpRm[substring(tmpRm, nchar(tmpRm)-2) == ".su"]
	rm.exist(tmpRm)
	
	rm.exist(".Last_spade")
	return(invisible())
}
