#' Bootstrap for f.spade with survey weigts
#' 
#' @param ... dot dot dot, for the function pecific arguments of \code{f.spade}, 
#'        \code{f.spade3}, \code{f.spade4} and \code{f.spade.maxfort}
#' @param data a SPADE data frame, with three mandatory columns 
#'        \code{id}, \code{sex} and \code{age} (manual, section 3.1).\cr 
#'        \emph{The name of this data frame may not contain dots, but
#'         underscores are allowed to provide consistent SAS file names.}
#' @param min.age an integer, indicating the minimum age in the analysis,
#'        see chapter 4.1 for more detailed information of the arguments of
#'        \code{f.spade}.
#' @param max.age an integer, indicating the maximum age in the analysis
#' @param sex.label a string indicating which part of the data to use.\cr
#'        Allowed are the strings "men"/"male" or "women"/"female" or "both",
#'        section 3.1.1 describes how variable sex should be defined in data.
#' @param stratum.name default "age"
#' @param n.boot integer, number of bootstrap replicates
#' @param boot.alpha real, confidence level for the confidence intervals
#' @param n.sgbs.fac an integer which is a multiplying factor for n.boot.
#'        Default n.sgbs.fac = 3. 
#'        The total number of bootstrap weights that are made in data.bs is
#'        n.sgbs.fac * n.boot, in order to have enough bootstrap samples
#'        to obtain n.boot results.
#' @param lambda numeric indicating the Box-Cox transformation parameter.
#'        The default is NULL which means that lambda will be estimated 
#'        automatically. 
#' @param weights.name a string with the name of the data column which 
#'        contains the normalized survey weights; default NULL, 
#'        no weighting in the analysis (section 4.3.2 of the manual).
#'        \strong{The actual version of \code{f.spade.subgroups} assumes that 
#'        there are survey weights and that they include age. See chapter 3
#'        of the manual of \code{f.spade}}.
#' @param dt.pop a data frame with columns age pop.male pop.female
#'        which contains population numbers at the middle of the survey time
#' @param n.ppa an integer, indicating the number of pseudo persons to be 
#'        generated per individual in the data to construct a sample
#'        representative for the population. Default \code{n.ppa = 100}.
#' @param backtrans.nr integer indicating the way of backtransformantion
#'        default: backtrans.nr = 2
#' @param spade.output.path string indicating the path to the spade output
#' @param output.name string indicating the first part of the ouput name
#'        default = NULL, which generates automatically the output names
#'        (see the manual of \code{f.spade.subgroups})
#' @param age.classes numerical vector (vedi manual) e.g. c(7,18,38,69)
#' @param prb the probabilities for which the percentiles of the usual intake 
#'        distribution should be reported 
#'        default \code{prb = c(1, 2, 2.5, 3,...97, 97.5, 98,99)/100}.
#' @param EAR.names string
#' @param AI.names string
#' @param UL.names string
#' @param dgts integer indicating the number of digits in the model outcomes
#'        default dgts = 3 (see also section 4.3.5 of the manual)
#' @param dgts.distr integer, (default = 0) digits in percentiles
#'        (see also section 4.3.5 of the manual)
#' @param dgts.dri integer, (default = 1) digits in percentages
#'        (see also section 4.3.5 of the manual)
#' @param verbose logical, default verbose = TRUE and the model fitting of the
#'        original data and the bootstrap sequence with final results is
#'        printed in the Console. With verbose = FALSE, nothing is printed in
#'        theconsole
#' @param plot.dev integer, default \code{plot.dev = 4}, save all plots in pdf
#'        (see also section 4.3.6 of the manual)
#' @param colours.ok boolean to set colours (T, default) or gray scale (F)
#' 
#' @return list of three (or sets of three) tables: HI, LB, UB
#' 
#' @seealso 
#'  \code{f.spade}, \code{f.spade3}, \code{f.spade4}, \code{f.spade.maxfort}
#'  for the function specific arguments, e.g. \code{frml.ia} and \code{frml.if}.
#' 
#' @examples 
#' f.spade(
#'   frml.ia = ca ~ fp(age),
#'   frml.if = "no.if",
#'   data = DNFCSmanual,
#'   min.age = 1,
#'   max.age = 79,
#'   sex.label = "female",
#'   age.classes = c(0,8,13,17,30,50,79),
#'   weights.name = "w_demog_season_wk_wknd",
#'   prb = c(0.05, 0.95),
#'   EAR.names = c("HC2018_EAR.women", "HC2018_UL.women"),
#'   AI.names = "HC2018_AI.women",
#'   UL.names = c("HC2018_UL.women", "HC2018_EAR.women"),
#'   output.name = "DNFCSmanual_ca_f_1_79_DRI",
#'   seed = 29062020)
#' @export
f.spade.bootstrap <- function(FUN,  ..., data, min.age = NULL, max.age = NULL, 
	sex.label = NULL, seed = NULL, stratum.name = "age", boot.alpha = 0.05, 
	n.boot = 200, n.sgbs.fac = 3, lambda = NULL, weights.name = NULL, 
	dt.pop = NULL, backtrans.nr = 2, n.ppa = 100, 
	spade.output.path = SPADE.OUTPUT.PATH, 	output.name = NULL, 	
	age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, EAR.names = NULL, 
	AI.names = NULL, UL.names = NULL, dgts = 2, dgts.distr = 0, dgts.dri = 1, 
	verbose = TRUE, plot.dev = 4, colours.ok = TRUE,	fun.name = NULL, 
	boot3.ok = FALSE, save.last.spade.ok = FALSE,
	csv.output.path = NULL, ia.method = NULL) {

	#############################################################################
 ### Definition of internal function f.maxfort.make.multi.formulas
	### this function mimics f.spade.maxfort to get as a list
	### frml.ia.multi and frml.if.multi (to be used in call to f.spade.multiple)
	### and adds these two parameters to the param_list
	###
	### Producing these two lists of formulas only works in this way. It makes 
	### that the formulas frml.ia and frml.ia.energy are put together 
	### in a *list* of formulas.
	#############################################################################
	f.maxfort.make.multi.formulas <- function(...) {
		plist <- list(...)
		frml.ia <- c(plist$frml.ia)
		frml.ia.multi <- c(plist$frml.ia, plist$frml.ia.energy)
		frml.if <- c(plist$frml.if)
		frml.if.multi <- c(plist$frml.if, "no.if")
		
		return (list(
				frml.ia        = frml.ia, 
				frml.if        = frml.if,
				frml.ia.energy = plist$frml.ia.energy,
				factor.E       = plist$factor.E,
				MaxFortLevel   = plist$MaxFortLevel,
				UL.name        = plist$UL.name,
				compound.name  = plist$compound.name,
				frml.ia.multi  = frml.ia.multi,
				frml.if.multi  = frml.if.multi)
		)
	}
	#############################################################################
	### END of function definition of f.maxfort.make.multi.formulas
	#############################################################################
	
	R.ok <- FALSE # R.ok == TRUE is possible, but very slow
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
#-----------------------------------------------------------------------------
# To simplify the calculations, no HI-data is saved as in 
# f.spade.subgroups.bootstrap, but only arrays with output tables
# but, final plot over ages is still made by f.spade.boot.plots
# so 1) make first the table for all present ages
#    2) make the first table with all data 
#       >>> at the moment 2 times complete run, this should be improved <<<
#    3) produce n.boot bootstrap tables with n.boot*n.sgbs.fac samples 
#       where n.sgbs.fac is a factor (DEFAULT 3) to run if needed more
#       bootstraps if there is often no convergence of the SPADE calculations
#-----------------------------------------------------------------------------
#
#  Next 3 lines detect the SPADE function used in the call
#  This name may be different from fun.name!
#
	fun.name <- as.character(substitute(eval(FUN)))[2]
	if (substring(fun.name, 1, 2) == "f.")
		fun.name <- substring(fun.name, 3)
	
	# Based on verbose: set the output of f.catSink
	if (verbose)
		wh2pr <- 1:3
	else
		wh2pr <- 3
	
	param_list <- list(...)
	
	# f.spade.maxfort needs also frml.ia.multi and frml.if.multi for the
 # call to f.spade.maxfort. These to formula lists are made and added
 # to param_list
	if (fun.name == "spade.maxfort"){
		param_list <-	f.maxfort.make.multi.formulas(
			frml.ia = param_list$frml.ia, 
			frml.if = param_list$frml.if, 
			frml.ia.energy = param_list$frml.ia.energy,
			factor.E = param_list$factor.E, 
			MaxFortLevel = param_list$MaxFortLevel, 
			UL.name = param_list$UL.name,
			compound.name = param_list$compound.name)
	}
	
	# KAN WEG WORDT NIET GEBRUIKT
#	if (is.null(param_list$frml.ia.multi))
#		multi.part.ok <- FALSE
#	else
#		multi.part.ok <- TRUE
#	if (is.null(param_list$frml.ia.never))
#		never.consumer.part.ok <- FALSE
#	else
#		never.consumer.part.ok <- TRUE
#	if (is.null(param_list$frml.ia.supp))
#		supp.part.ok <- FALSE
#	else
#		supp.part.ok <- TRUE
	
	f.set.seed(seed = seed, verbose = FALSE)
	
	lambda.orig <- lambda
	if (is.character(data)) {
		dt.name <- data
		data <- get(data, pos = 1)
	}	else {
		dt.name <- as.character(substitute(eval(data)))[2]
	}
	dt.name.original <- dt.name
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(data), ")") 
	
	if (f.is.tibble(data))
		data <- as.data.frame(data)
	
	dt_boot_basic <- f.select(data=data, min.age = min.age, max.age = max.age, 
		sex.label = sex.label)
	assign("dt_boot_basic", data, pos = 1)
	
	#
	# If needed, make a weights vector and work with spade.weights
	#
	weights.name.in.call <- weights.name.original <- weights.name
	weights.name <- f.set.weights(weights.name, dt_boot_basic)
	dt_boot_basic <<- dt_boot_basic <- get("spade__data__with__weights", pos = 1)
	dt.name.original <- dt.name
	dt.name <- "dt_boot_basic"
	rm("spade__data__with__weights", pos = 1)
	
	# New 20201216 is.null (age.classes) make the age classes here
	# new 20220517 adapt age.classes if needed
	if (is.null(age.classes)){
		yrs <- sort(unique(dt_boot_basic[, "age"]))
		if (length(unique(yrs)) > 0)
			age.classes <- c(min(yrs)-min(diff(yrs)),yrs)
		else
			age.classes <- c(yrs-1,yrs)
	} else { 
		if (max.age < max(age.classes))
			# Check if highest age classes are <= max.age
			age.classes <- c(age.classes[age.classes < max.age], max.age)
		# Check if lowest age classes are >=  min.age
		if (min(age.classes) < min.age)
			age.classes <- c(min.age-1, age.classes[age.classes > min.age-1])
	}
	
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else
		dt.pop.name <- NULL
	
# modeling is on dt_boot_basic

	spade.output.path <- f.set.paths(spade.output.path = spade.output.path, 
		csv = csv.output.path, ia.method = ia.method)
	assign(".spade.plot.nr",dev.cur(),pos=1)
	clrs <- f.spade.clrs(colours.ok)
	
	#
	# Check all conditions for FUN, here in the bootstrap and next
	# run the bootstraps without checks in FUN anymore
	#	Besides f.spade4 is also f.spade.maxfort 'special' in the sense that
 # frml.ia.multi and frml.if.multi should be explicitely added as below!
	if (fun.name == "spade" || fun.name == "spade3")
		frml_list <- f_check_arguments (fun.name = fun.name, unlist(param_list))
	else if (fun.name == "spade4") {
		frml_list <- f_check_arguments("spade4", 
			frml.ia.multi = param_list$frml.ia.multi, 
			frml.if.multi = param_list$frml.if.multi,
			frml.ia.never = param_list$frml.ia.never,	
			frml.if.never = param_list$frml.if.never, 
			neveruser.name = param_list$neveruser.name,
			neveruser.index = param_list$neveruser.index,
			correct.neverusers = param_list$correct.neverusers,
			frml.ia.supp = param_list$frml.ia.supp, 
			frml.if.supp = param_list$frml.if.supp,
			supp.user.name = param_list$supp.user.name, 
			compound.name = param_list$compound.name)
	} else if (fun.name == "spade.maxfort"){
		frml_list <- f_check_arguments (fun.name = fun.name, 
			frml.ia = param_list$frml.ia,
			frml.if = param_list$frml.if,
			frml.ia.energy = param_list$frml.ia.energy,
			MaxFortLevel = param_list$MaxFortLevel,
			factor.E = param_list$factor.E,
			UL.name = param_list$UL.name,
			compound.name = param_list$compound.name,
			frml.ia.multi = param_list$frml.ia.multi,
			frml.if.multi = param_list$frml.if.multi)
	}

	info_list <<- info_list <- f_check_data(fun.name = fun.name, 
		frml_list = frml_list,
		data = "dt_boot_basic",	min.age = min.age, max.age = max.age, 
		sex.label = sex.label, weights.name = weights.name, 
		name.data.orig = dt.name, data.comment = data.comment)
	
	spade_INFO <- f_make_spade_INFO(fun.name, 
		main.fun.name = "f.spade.bootstrap",
		frml_list = frml_list,
		info_list = info_list, 
		todo_list = list(weights.name = weights.name.original, seed = seed, 
			age.classes = age.classes, percentiles = prb, dt.pop.name = dt.pop.name, 
			EAR.names = EAR.names, AI.names = AI.names, 	
			UL.names = UL.names,		neveruser.index = param_list$neveruser.index,
			correct.neverusers = param_list$correct.neverusers),
		# Next arguments are the dots ... 
		backtrans.nr = backtrans.nr, bootstrap.ok = TRUE,boot.alpha = boot.alpha,
		n.boot = n.boot, n.ppa = n.ppa, percentiles = prb, seed = seed)
	
	spade_INFO$data <- paste0(dt.name.original, "     ", data.comment)
	assign("spade_INFO", spade_INFO, pos = 1)

	#VOLGENS MIJ GEBEURT DIT AL IN 245-250, kan dus weg
#	assign(".spade.plot.nr", dev.cur(), pos = 1)
#	clrs <- f.spade.clrs(colours.ok)
	
	output.name <- f.set.output.name(fun.name, dt.name = dt.name, 
		y.var.name = spade_INFO$compound.name, min.age = min.age, max.age = max.age, 
		sex.label = sex.label, output.name = output.name, bootstrap.ok = TRUE)
	
	# Since for bootstrap working object is dt_boot_basic, this part of the
	# name has to be changed into dt.name.original
	output.name <- gsub("dt_boot_basic", dt.name.original, output.name)
	model.name <- paste0(output.name, "_model")
	table.name <- paste0(output.name, "_table")
	
	DETAILS.flnm <<- DETAILS.flnm <- paste0(spade.output.path, "/",
		SPADE.FOLDERS[2], "/", output.name, "_details.txt")
	LOGBOOK.flnm <<- LOGBOOK.flnm <- paste0(spade.output.path, SPADE.FOLDERS[2], 
		"/",	output.name, "_logbook.txt")
	
	# Next print statement is to open de LOGBOOK and DETAILS txt files
 # therefor option append = FALSE is used in first f.catSink
	f.catSink(paste0(
			"\nSPADE.RIVM version : ", packageVersion("SPADE.RIVM")," (packaged on ", 
			packageDate("SPADE.RIVM"), ")","\nData used          : ", dt.name, 
			"  (version ", comment(data), ")\n"), append = FALSE, where2print = wh2pr)
	
	f.catSink(paste("\n\nStart bootstrap with ", fun.name, "\n\n"), 
		where2print = wh2pr)
	
# Close all graphic devices on.exit, this can be at the end of the function
# or when the function crashes
	on.exit(f.dev.off(), add = TRUE, after = FALSE)
	
	if (is.null(weights.name.original))
		name.first.table <- "model_without_weights"
	else
		name.first.table <- weights.name.original

#---------------------------------------------------------
# If back-transformation is desired, and co-variables
# are present, backtrans.nr is set to 2
#---------------------------------------------------------
	if (backtrans.nr <= 1) {
		if (spade_INFO$nocovariables == "FALSE") {
# backtrans.nr = 1 and covariables present only pseudo sampling possible
			if (backtrans.nr == 1)
				backtrans.nr <- 2
			if (n.ppa <= 1000) {
				f.catSink(paste0(
						"\n************************************************************",
						"\nf.spade: covariables present, so",
						"\n         backtrans.nr set to 2 for pseudo sampling",
						"\n************************************************************\n"),
					where2print = wh2pr)
			}	else {
				n.ppa <- 100
				f.catSink(paste0(
						"\n************************************************************",
						"\n   f.spade: covariables present, so",
						"\n            backtrans.nr set to 2 for pseudo sampling",
						"\n   n.ppa set to 100 for pseudo back-transformation",
						"\n   for pseudo sampling n.ppa should be between 100-1000",
						"\n************************************************************\n"),
					where2print = wh2pr)
			}
		}
	} else if (n.ppa >= 1000) {
		n.ppa <- 100
		f.catSink(paste0(
				"\n************************************************************",
				"\n   f.spade:\n   n.ppa set to 100 for pseudo back-transformation",
				"\n   for pseudo sampling n.ppa should be between 100-1000",
				"\n************************************************************\n"), 
			where2print = wh2pr)
	}
	#
	# bt.nr is backtrans.nr = bt.nr for call to f.spade within bootstrap loop
	#
	if (fun.name == "spade") { # also backtrans.nr = 1 is allowed for f.spade!
		bt.nr <- backtrans.nr
	} else if (backtrans.nr <= 2){
		bt.nr <- 2
	} else stop("f.spade.bootstrap: only backtrans.nr = 1 or = 2 possible")
	
#----------------------------------------------------------------------------
# Make dt_boot_basic
#----------------------------------------------------------------------------
	boot.dt.name <- dt.name
	columns2select <- unique(	c("id", "age", "sex", 
			info_list$yvar.names,		info_list$covar.names,	weights.name))
# attention frml.ia ~ 1 is ok but  frml.ia ~ cs1 gives cs1 as covariable
# so cs1 should be removed from columns2select
	if (!is.na(match("cs1", columns2select)))
		columns2select <- columns2select [columns2select != "cs1" ]
	
	dt_boot_basic <- dt_boot_basic[ , columns2select ]
	
	if (stratum.name == "age")
		if (sex.label == "both")
			dt_boot_basic$newStratum <- 
				interaction(factor(dt_boot_basic$sex), factor(dt_boot_basic$age))
		else
			dt_boot_basic$newStratum <- factor(dt_boot_basic$age)
	
# order dt_boot_basic
	dt_boot_basic <- 
		dt_boot_basic [ order(dt_boot_basic$newStratum, dt_boot_basic$id), ]
	assign("dt_boot_basic", dt_boot_basic , pos = 1)
	
	#
	#  First make original 'table' 
	#    f.spade         : 1 table 
	#    f.spade3        : list of 7 tables
 #    f.spade4        : depends on models used
	#    f.spade.maxfort : list of 3 tables
	# The first analysis is done twice, once without plots and once with plots
 #
	# 20240220: f.spade.maxfort has no EAR.names/AI.names/UL.names, therefor
	#           the next if-statement
	#
	FUN <- match.fun(FUN)
	# No plots are made: plot.dev = 0
	if (fun.name != "spade.maxfort"){
		f.catSink("Please wait, SPADE is preparing the data ...\n", wh = wh2pr)
		table.years <- FUN(data = dt_boot_basic, min.age = min.age, max.age = max.age,	
			sex.label = sex.label, weights.name = "spade.weights", lambda = lambda.orig, 
			colours.ok = colours.ok, prb = prb, EAR.names = EAR.names, 
			AI.names = AI.names, UL.names = UL.names, age.classes = NULL, 
			dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = 0,   
			output.name = output.name, backtrans.nr = bt.nr, 
			spade.output.path = SPADE.OUTPUT.PATH, dgts = dgts, dgts.distr = dgts.distr, 
			dgts.dri = dgts.dri, verbose = FALSE, bootstrap.ok = FALSE, 
			boot.dt.name = "dt_boot_basic",
			boot3.ok = FALSE, fun.name = "f.spade.bootstrap", seed = seed, ...)
	} else {
		f.catSink("Please wait, SPADE is preparing the data ...\n", wh = wh2pr)
		table.years <- FUN(data = dt_boot_basic, min.age = min.age, max.age = max.age,	
			sex.label = sex.label, weights.name = "spade.weights", lambda = lambda.orig,
			# no dri names
			colours.ok = colours.ok, prb = prb, age.classes = NULL, 
			dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = 0,   
			output.name = output.name, spade.output.path = SPADE.OUTPUT.PATH, 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, verbose = FALSE, 
			bootstrap.ok = FALSE, boot.dt.name = "dt_boot_basic",	boot3.ok = FALSE, 
			fun.name = "f.spade.bootstrap", seed = seed, ...)
	}
# Plots are made in this call
	f.catSink("SPADE starts the first analysis on the original data ...\n", 
		wh = wh2pr)
	if (fun.name != "spade.maxfort"){
		first.table <- FUN(data = dt_boot_basic, min.age = min.age, max.age = max.age,	
			sex.label = sex.label, weights.name = "spade.weights", lambda = lambda.orig, 
			colours.ok = colours.ok, prb = prb, EAR.names = EAR.names, 
			AI.names = AI.names, UL.names = UL.names, age.classes = age.classes, 
			dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = plot.dev, 
			output.name = output.name, backtrans.nr = bt.nr, 
			spade.output.path = SPADE.OUTPUT.PATH, dgts = dgts, dgts.distr = dgts.distr, 
			dgts.dri = dgts.dri, verbose = verbose, bootstrap.ok = FALSE, 
			boot.dt.name = "dt_boot_basic",
			boot3.ok = FALSE, fun.name = "f.spade.bootstrap", seed = seed, ...)
	} else {
		first.table <- FUN(data = dt_boot_basic, min.age = min.age, max.age = max.age,	
			sex.label = sex.label, weights.name = "spade.weights", lambda = lambda.orig, 
			colours.ok = colours.ok, prb = prb, age.classes = age.classes, 
			dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = plot.dev, 
			output.name = output.name, spade.output.path = SPADE.OUTPUT.PATH, 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, verbose = verbose, 
			bootstrap.ok = FALSE, boot.dt.name = "dt_boot_basic",boot3.ok = FALSE, 
			fun.name = "f.spade.bootstrap", seed = seed, ...)
	} 
	rm.exist(c("dt_boot_basic.nonsu", "dt_boot_basic.su"))
	
#-------------------------------------------------------------
# This random seed will be used for the bootstrap samples
# and is saved after each new bootstrap sample and get back
# before the generation of the next one
#
	## november 2022: this construction works in a script
	## but not in the function f.spade.sampling
	## there another .Random.seed is used because .Random.seed
	## isn't updated by f.spade.sampling
#-------------------------------------------------------------
	assign(".spade.Random.seed", .Random.seed, pos = 1)
#
# Construct bootstrap array (dim(output.table), n.boot + 1)
# and fill first table with above results
#
	
# For f.spade4 there can be a list of data frames or only one data frame
#              if only one model is used
# This will be handled to check the dim of the object.
# For one table dim gives the two dimensions and for a list dim(list) = NULL
	if (is.data.frame(first.table) || is.matrix(first.table)) {
		boot.array.sjabloon <- array(0, dim = c(dim(first.table), n.boot + 1 ))
		first.table.nms <- dimnames(first.table)
		table.list.names <- "HI"
		output.HItable.names <- dimnames(first.table)
		n.tables <- 1
	} else {
		boot.array.sjabloon <- array(0, dim = c(dim(first.table[[1]]), n.boot + 1))
		first.table.nms <- dimnames(first.table[[1]])
		table.list.names <- names(first.table)
		output.HItable.names <- dimnames(first.table[[1]])
		n.tables <- length(first.table)
	} 
	
	dimnames(boot.array.sjabloon) <- list(first.table.nms[[1]], 
		first.table.nms[[2]],	c(name.first.table, paste0("bw_", 1 : n.boot)))
	
	if (fun.name == "spade" ){
		boot.array <- boot.array.sjabloon
		# 1-part model
		boot.array [,,1] <- unlist(first.table)
		###		boot.array <- list(
		###			HI = boot.array.sjabloon,
		###			frequency = boot.array.sjabloon,
		###				amount = boot.array.sjabloon
		###			)
		###		for (jj in 1:3)
		###		boot.array[[jj]][, , 1] <- unlist(first.table[[jj]])
	} else if (fun.name == "spade3"){
		#
		# 3-part model
		#
		boot.array <- list()
		for (ii in 1:n.tables)
			boot.array[[ii]] <- boot.array.sjabloon 
		names(boot.array) <- table.list.names
		# See also lines 316-320
		for (jj in 1:n.tables)
			boot.array[[jj]][, , 1] <- unlist(first.table[[jj]])
	} else if (fun.name == "spade4"){
		#
		# 4-part model
		#
		if (n.tables == 1){
			boot.array <- boot.array.sjabloon
			boot.array[, ,1] <- unlist(first.table)
		} else {
			boot.array <- list()
			for (jj in 1:n.tables){
				boot.array[[names(first.table)[jj]]] <- boot.array.sjabloon
				boot.array[[jj]][, , 1] <- unlist(first.table[[jj]])
			}
			names(boot.array) <- table.list.names
		}
	} else if (fun.name == "spade.maxfort"){
		boot.array <- list()
		for (jj in 1:n.tables){
			boot.array[[names(first.table)[jj]]] <- boot.array.sjabloon
			boot.array[[jj]][, , 1] <- unlist(first.table[[jj]])
		}
		names(boot.array) <- table.list.names
	}
	
#
# Start bootstrap calculations
#
	kk_convergence <- 1
	ii <- 1
	f.catSink(paste0("\n******************************",
			"\n*** Start bootstrap cycles ***",
			"\n******************************\n"), where2print = wh2pr)
	while (kk_convergence <= n.boot & ii <= trunc(n.boot * n.sgbs.fac)){
		f.catSink(txt = paste("\nBootstrap step ", kk_convergence, 
				"with sample nr. ", ii), where2print = wh2pr)
		rm.exist("dt_boot")
		
#		if (ii > 2)  november 2022 this construction is not needed and doesn't work
#			.Random.seed <- get(".spade.Random.seed", pos = 1)
#		message("f.spade.bootstrap line 474")
#		print(head(.Random.seed))
		dt_boot <- f.spade.sampling (dt_boot_basic,	stratum.name = "newStratum", 
			data.ordered = TRUE)
#		assign(".spade.Random.seed", .Random.seed, pos = 1)
#		message("f.spade.bootstrap line 477")
#		print(head(.Random.seed))
		dt_boot$spade.weights <- dt_boot$spade.weights/mean(dt_boot$spade.weights)
		assign("dt_boot", dt_boot, pos = 1)
		# Next 5 lines used to detect a person with influential observations
#		if (ii == 1){
#			message("486 f.spade.bootstrap to be removed")
#			tmp_dt_boot <<- dt_boot
#			stop("zie tmp_dt_boot")
#		}
		#message("Bootstrap step ", ii) ; print(head(dt_boot)) ; print(tail(dt_boot)) 
		if (fun.name != "spade.maxfort"){
			boot.table <- try( FUN(data = dt_boot, min.age = min.age,
					max.age = max.age,	sex.label = sex.label, weights.name = "spade.weights", 
					lambda = lambda.orig, colours.ok = colours.ok, prb = prb, 
					EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names, 
					age.classes = age.classes, dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = 0, 
					output.name = output.name, backtrans.nr = bt.nr, 
					spade.output.path = spade.output.path, dgts = dgts, 
					dgts.distr = dgts.distr,	dgts.dri = dgts.dri, verbose = FALSE,
					boot3.ok = FALSE,	bootstrap.ok = TRUE, boot.dt.name = "dt_boot", 
					fun.name = fun.name, seed = seed, ...) , silent = FALSE)
		} else {
			boot.table <- try( FUN(data = dt_boot, min.age = min.age,
					max.age = max.age,	sex.label = sex.label, weights.name = "spade.weights", 
					lambda = lambda.orig, colours.ok = colours.ok, prb = prb, 
					age.classes = age.classes, dt.pop = dt.pop, n.ppa = n.ppa, plot.dev = 0, 
					output.name = output.name, spade.output.path = spade.output.path, 
					dgts = dgts, dgts.distr = dgts.distr,	dgts.dri = dgts.dri, verbose = FALSE,
					boot3.ok = FALSE,	bootstrap.ok = TRUE, boot.dt.name = "dt_boot", 
					fun.name = fun.name, seed = seed, ...) , silent = FALSE)
		}
		if (!inherits(boot.table, "try-error")){
			if (!is.null(boot.table)){			
				kk_convergence <- kk_convergence + 1
				##			print(output[, , kk_convergence])
				
				if (fun.name == "spade"){
					#
					# f.spade 1- and 2- part only one table: HI
					#
					boot.array[, , kk_convergence] <- unlist(boot.table)
					
				} else if (fun.name == "spade3" || fun.name == "spade.maxfort"){
					#
					# f.spade 3 or spade.maxfort (== more than 1 table, i.e. 7 and 3 resp.)
					#
					for (jj in 1:n.tables) {
						boot.array[[jj]][, , kk_convergence] <- unlist(boot.table[[jj]]) # 3-part
					}  
				} else if (fun.name == "spade4"){
					#
					# f.spade 4 
					#
					if (n.tables == 1)
						boot.array[, , kk_convergence] <- unlist(boot.table) 
					else
						for (jj in 1:n.tables) {
							boot.array[[jj]][, , kk_convergence] <- unlist(boot.table[[jj]]) 
						}
				}
			}
		} else {
			f.catSink(paste("No convergence in run ", ii, "dt_boot saved in  tmp_dt_boot\n"))
			tmp_dt_boot <<- dt_boot
		}
		ii <- ii + 1
	}
	
	if (kk_convergence < 200)
		f.catSink(paste(
				"\n\nf.spade.bootstrap with ", fun.name, ":",
				"\nNumber of convergences of bootstrap = ", kk_convergence - 1, 
				"\n   this is not enough for safe bootstrap intervals", 
				"\n   a minimum number of 200 is needed and sufficient.\n\n"), wh = wh2pr)
	if (fun.name == "spade.maxfort")
		f.catSink(paste0("\n\n************************************",
				"\n*** Free space for fortification ***",
				"\n************************************\n\n"), where2print =wh2pr)
	else
		f.catSink(paste0("\n\n******************************",
				"\n*** Total habitual intake ***",
				"\n******************************\n\n"), where2print =wh2pr)
	if (kk_convergence < n.boot){
		f.catSink (paste("f.spade.bootstrap: only ", kk_convergence, 
				"succesfull bootstrap runs\n"), where2print = wh2pr)
		boot.array <- boot.array[,, 1:(kk_convergence + 1)]
	}
	
	array.name <- paste0(output.name, "_array")
	assign(array.name, boot.array, pos = 1 )
	save(list= array.name, file = paste0(spade.output.path, "/", SPADE.FOLDERS[4], 
			"/", array.name, ".bin"))
	rm.exist(array.name)
	
	output.tables <- logbook.tables <- tables <- list()
	if (fun.name == "spade") {
		#
		# Attention: f.spade.boot.calc should take into account if 
		#            output is a data.frame with only one row! (not a vector!)
		#            f.write.xlsx handles this nice with function spade.writeData
		#
		
		# Output of f.spade.boot.calc is list of data frames (also with 1 row)
		# This is handled nicely in f.write.xlsx
		###		if (spade_INFO$formula.if == "no.if")
		
		tables <- f.spade.boot.calc(boot.array, NULL, 
			boot.array.name = output.name, table.names = output.HItable.names,
			n.class = length(age.classes) - 1)
		output.tables <- tables[c("HI", "LB", "UB")]
		logbook.tables <-	tables[c("boot_mean", "boot_sd", "bias", "rel_bias")]
		
		f.write.xlsx (output.tables, path.name = spade.output.path, 
			file.name = output.name, INFO = get("spade_INFO", pos = 1))
		
		flnm <- paste0(spade.output.path, "/", SPADE.FOLDERS[2], "/", output.name,
			"_logbook.xlsx")
		f.write.xlsx (logbook.tables, path.name = NULL, file.name = flnm,	
			INFO = get("spade_INFO", pos = 1))
	} 
	
	if (fun.name == "spade3"){
		tables <- vector(mode = 'list', length = 7)
		names(tables) <- table.list.names
		output.tables <- logbook.tables <- tables
		for (jj in 1:n.tables) {
			tables[[jj]] <- f.spade.boot.calc(boot.array[[jj]], NULL, 
				boot.array.name = paste0(output.name, "_", jj), 
				table.names = output.HItable.names,	n.class = length(age.classes) - 1, 
				boot.alpha = boot.alpha)
#			message("bootstrap line 517, table" , jj)
#			print(tables[[jj]])
			output.tables[[jj]] <- tables[[jj]][c("HI", "LB", "UB")]
			logbook.tables[[jj]] <- 
				tables[[jj]][c("boot_mean", "boot_sd", "bias", "rel_bias")]
		} 
		f.write.xlsx (output.tables, path.name = spade.output.path, 
			file.name = output.name, list.of.lists = TRUE)
		f.write.xlsx (logbook.tables, path.name = NULL, 
			file.name = paste0(spade.output.path, "/", SPADE.FOLDERS[2], "/", 
				output.name, "_logbook.xlsx"), list.of.lists = TRUE)
	} else if (fun.name == "spade4" || fun.name == "spade.maxfort" ){
		#----------------------------------------------------------------------------
		# spade4, boot.array can be or ONE array (case only or never or supplement)
		#                           or a list of arrays
		#----------------------------------------------------------------------------
		# output.tables is for excel-output     : HI, LB and HB
		# logbook.tables is for logbook output  : boot_mean, boot_sd, bias, rel_bias
		# tables all sheets from f.spade.boot.calc
		#
		if (n.tables == 1){
			tables <- f.spade.boot.calc(boot.array, NULL, 
				boot.array.name = output.name, table.names = output.HItable.names,
				n.class = length(age.classes) - 1)
			output.tables <- tables[c("HI", "LB", "UB")]
			# write results to Excel output file in 3_excel_tables
			f.write.xlsx (output.tables, path.name = spade.output.path, 
				file.name = output.name, list.of.lists = FALSE)
			# write diagnostic results to Excel file in 2_logbooks
			f.write.xlsx (tables[c("boot_mean", "boot_sd", "bias", "rel_bias")], 
				path.name = NULL, file.name = paste0(spade.output.path, "/", 
					SPADE.FOLDERS[2], "/", 	output.name, "_logbook.xlsx"), list.of.lists = FALSE)
		} else {
			for (jj in 1:n.tables){
				if (table.list.names[jj] == "maxSupplement") # maxSupplement can be negative
					only.positive.values.ok <- FALSE
				else 
					only.positive.values.ok <- TRUE
				
				tables[[ table.list.names[jj] ]] <- f.spade.boot.calc(boot.array[[jj]], 
					NULL,boot.array.name = paste0(output.name, "_", jj), 
					table.names = output.HItable.names,	n.class = length(age.classes) - 1, 
					boot.alpha = boot.alpha, only.positive.values.ok = only.positive.values.ok)
				output.tables[[jj]] <- tables[[jj]][c("HI", "LB", "UB")]
				logbook.tables[[jj]] <- 
					tables[[jj]][c("boot_mean", "boot_sd", "bias", "rel_bias")]
			}
			names(output.tables) <- names(logbook.tables) <- table.list.names
			f.write.xlsx (output.tables, path.name = spade.output.path, 
				file.name = output.name, INFO = spade_INFO, list.of.lists = TRUE)
			f.write.xlsx (logbook.tables, path.name = NULL, 
				file.name = paste0(spade.output.path, "/", SPADE.FOLDERS[2], "/", 
					output.name, "_logbook.xlsx"), list.of.lists = TRUE)
		}
	}
	
	boot_model <- get(".Last_spade", pos = 1)
	boot_model$fun.name <- spade_INFO$SPADE.function
	if (spade_INFO$SPADE.function == "f.spade3"){
		boot_model$yvar.names <- 
			strsplit(x = spade_INFO$yvar.names, split = " / ")[[1]]
	} else  if (spade_INFO$SPADE.function == "f.spade4"){
		boot_model$compound.name <- spade_INFO$compound.name
		boot_model$yvar.names <- 
			strsplit(x = spade_INFO$yvar.names, split = " / ")[[1]]
	}		
	boot_model$dt.name.original <- dt.name.original
	boot_model$weights.name.in.call <- weights.name.in.call
	boot_model$table.years <- table.years
	boot_model$n.boot <- n.boot
	boot_model$boot.alpha <- boot.alpha
	boot_model$stratum.name <- "newStratum"
	boot_model$stratum.values <- levels(dt_boot_basic[, "newStratum"])
	
	if ((fun.name != "spade") & plot.dev == 4){
		graphics.off()
		f.dev.on(plot.dev, spade.output.path = spade.output.path, 
			output.name = paste0(output.name,"_final"))
	}
	
#	f.spade.boot.plots(boot.model = boot_model, boot.array = boot.array,
#		boot.table = output.tables, plot.dev = plot.dev)
	
	if (is.data.frame(output.tables[[1]]) || is.matrix(output.tables[[1]])){
		# Select the three output.tables
		f.catSink(object2print = f.round.table(output.tables, 
				n.pred = 1 + length(prb),dgts.distr = dgts.distr, dgts.dri = dgts.dri), 
			where2print = wh2pr, width = 150)
	} else {
		# Select only the first list with HI/LB/UB
		f.catSink(object2print = f.round.table(output.tables[[1]], 
				n.pred = 1 + length(prb), dgts.distr = dgts.distr, dgts.dri = dgts.dri), 
			where2print = wh2pr, width = 150)
	}
	
	assign(model.name, boot_model, pos = 1)
	save(list = model.name, file = paste0(spade.output.path, "/", SPADE.FOLDERS[4], 
			"/", model.name, ".bin"))
	rm.exist(model.name)
	
	assign(table.name, tables, pos = 1)
	save(list = paste0(output.name,"_table"),
		    file = paste0(spade.output.path,"/", SPADE.FOLDERS[4], "/",
			   table.name,".bin"))
	rm(list = table.name, pos = 1)
	
	f.catSink(paste(
			"\n\nThe complete set of output tables can be found in folder/file\n",
			SPADE.FOLDERS[3], " / ", paste0(output.name, ".xlsx"), 
			"\nand the extra bootstrap sheets in folder/logbook \n",
			SPADE.FOLDERS[2], " / ", paste0(output.name, "_logbook.xlsx\n")), 
		wh = wh2pr)
	f.catSink (.MESSAGE_FOLDERS, where2print = wh2pr)

	if (TRUE)
		rm.exist(c(".Last_spade", ls(pat = output.name, pos = 1), "spade_INFO"))
	if (TRUE)
		rm.exist(c(".MESSAGE_FOLDERS", ls(pat = "_HIpseudo", pos = 1),
				ls(pat = "boot_spade", pos = 1),
				"dt_boot_basic", "dt_boot", "dt_boot.nonsu", "dt_boot.su", "dt.user",
				"info_list", "LOGBOOK.flnm",  "DETAILS.flnm", ls(pat = "_table", pos = 1),
				"spade.dt.ia", "spade.dt.if", "spade.dt.pop", "spade.dt.pred", 
				"spade.EAR.1",	"spade.EAR.2",	"spade.AI", "spade.UL.1", "spade.UL.2",
				".spade.Random.seed", ".spade.plot.nr", "SPADE.FOLDERS"), ".spade.plot.nr")
	}