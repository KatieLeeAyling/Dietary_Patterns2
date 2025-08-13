#' @title SPADE function for assessing habitual intake distributions 
#' 
#' @description \code{f.spade} contains the 1-part (daily intakes) and the 
#'              2-part modelling (episodical intakes) of SPADE
#' 
#' @param frml.ia a formula for amounts (1-, 2-part model
#' @param frml.if a formula for frequencies (2-part model) 
#'                default frml.if = "no.if" (1-part model)
#' @param data dataframe with the data to be used in the model or the name of
#'             the dataframe to be used
#' @param min.age numeric, minimum age for the analysis
#' @param max.age numeric, maximum age for the analysis
#' @param sex.label string with defines the gender to be analysed, 3 options
#'        sex.label = "male"/"men", sex.label = "female"/"women", 
#'        sex.label = "both"
#'        In the dataset sex = 1 means men/male and sex = 2 means women/female
#' @param weights.name string, column name for survey weights (default = NULL)
#' @param seed integer to set the .Random.seed
#' 
#' @param bootstrap.ok boolean indicating if the f.spade call is in the
#'                     bootstrap cycle
#' @param boot.dt.name default NULL, is needed in the first call in 
#'                     f.spade.bootstrap: here bootstrap.ok = FALSE, but
#'                     the results of f.spade should be the resulting table 
#' @param save.last.spade.ok boolean, default FALSE, indicating of .Last_spade
#'          should be removed or save in .Last_spade.
#'          This option is added on 20240116 to allow the DISC (scenarios)
#'          developpers to show the QQ-plot of the mfp residuals and 
#'          a plot of the residuals against age as a check for the fit of 
#'          scenarios (see details). These objects are saved in 
#'          .last.spade.list.gender (men/women) and
#'          .last.spade.list (sex*levels of extra factor)
#' @param norms.ok (default TRUE) use the given norm Only in the call to f.spade
#'                 in f.spade3 in the call to f.spade norm.ok = FALSE 
#'                 to avoid the use of the norms at the wrong place 
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' # Make the data frame DNFCSDmanual available from SPADE.RIVM
#' data("DNFCSmanual")
#' 
#' # Run example script 9 of the manual, section 3.3.1 and compare with Output 8
#' f.spade( 
#'  frml.ia = ca ~ fp(age),
#'  frml.if = "no.if", 
#'  data = DNFCSmanual, 
#'  min.age = 1, 
#'  max.age = 79, 
#'  sex.label = "female", 
#'  age.classes = c(8, 13, 17, 30), # report in three age classes
#'  seed = 29062020,
#'  output.name = "DNFCSmanual_ca_f_1_79_agecl", 
#'  spade.output.path = "0_SPADE_OUTPUT")

#' @export
f.spade <- function (frml.ia, frml.if, data, min.age, max.age,	sex.label, 
	seed = NULL, lambda = NULL, weights.name = NULL, dt.pop = NULL, 
	n.ppa = 100, spade.output.path = SPADE.OUTPUT.PATH, output.name = NULL,	
	age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100,	EAR.names = NULL, 
	AI.names = NULL, UL.names = NULL, dgts = 3, dgts.distr = 0, dgts.dri = 1, 
	verbose = TRUE, plot.dev = 4, colours.ok = TRUE,	outlier.ok = FALSE, 
	automatic.ok = TRUE, backtrans.nr = 2, fun.name = "spade", 
	subgroups.ok = FALSE, bootstrap.ok = FALSE, boot3.ok = FALSE, 
	boot.dt.name = NULL, save.last.spade.ok = FALSE, 
	STOP_bpVAR = 1E-4, 	eps.prob = 0.0001,	eps.norm = 0.0001, 
	norms.ok = TRUE, 	csv.output.path = NULL,	ia.method = NULL)
{
#--------------------------------------------------------------------------
# f.spade:
#  -------------------------------------------------------
#  >>  Statistical Program to Assess Dietary Exposure   <<
#  -------------------------------------------------------
# 
# modeling intake frequencies (for only episodically intakes) by
# ---------------------------
# 1) a Beta-Binomial model with cubic splines as function of age
# or
# 2) a logit model with Normal errors which uses for the	age dependency:
#		a) a constant
#  b) a fractional polynomial of age fp (R-package mfp) + lmer (R-p. lme4)
#
# modeling intake amount by
# ----------------------
#	Box-Cox transformation and fractional polynomials (R-p. mfp and lme4)
# taking the convolution of both distributions by Monte Carlo simulation
# plot.dev = 0 no plots are made
#            1 screen
#            2 JPG (one plot per file)
#            3 WMF (one plot per file)
#            4 one pdf file (default)
# R.ok     = FALSE (default) where possible use Fortran progs R.ok = TRUE: only R
# backtrans.nr = 0 == no backtransformation, only model for
#                     use in f.spade.backtrans is given
#                1 == backtransformation by estimated model 
#                     and all estimations of percentiles and percentages
#                2 == back-transformation by pseudo sample ((default))
#                     (Tooze et al. 2006)
#                     and all estimations of percentiles and percentages
#                3 == back-transformation by pseudo sample and output
#                     is the pseudo sample (used in f.spade3)
#                4 == output is psample with age, weights, food.fit, food.alpha
#                     and food.beta one case per individual (used in f.spade3)
#                     or instead of food.alpha-food.beta food.nu-food.sigma!
#                5 == output is psample with age, weights, alpha and beta
#                     one case per individual (used in f.spade3 and f.spade4)
# colours.ok = TRUE (default) gives some colours; 
#             	FALSE gives grey-scale for publications
#===================================================================
#=    NOTE: at this moment backtrans.nr >= 2 may only used with    =
#=    normalized survey weights                                    =
#===================================================================
# pseudo sample is the final pseudo sample with age and hi and can
# be used by f.spade.pseudo.calc for estimating the percentiles and
# percentages of the habitual intake distributions per age
#--------------------------------------------------------------------------
#
	R.ok <- FALSE  # this is an argument of the early days
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)
	wh4compar <- wh2pr[["wh4compar"]] ; wh2pr <- wh2pr[["wh2pr"]]
	
	if (is.character(data)) {
		dt.name <- data
		data <- get(data, pos = 1)
	}	else {
		dt.name <- as.character(substitute(eval(data)))[2]
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(data), ")")
	
	if (f.is.tibble(data))
		data <- as.data.frame(data)
	data <- data[order(data$id), ]
	
	weights.name.original <- weights.name
	
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else
		dt.pop.name <- NULL
	
	# Next block is only carried out if f.spade the main call
	#            and NOT if f.spade is called from f.spade3 or f.spade4 
	#                                         from f.spade.(subgroups).(bootstrap) 
	
	if (fun.name == "spade" & !subgroups.ok & 
		!bootstrap.ok & is.null(boot.dt.name)) {
#------------------------------------------------------------------------
# Setting the output names of spade objects (only in f.spade call)
#------------------------------------------------------------------------
		f.set.seed(seed = seed, verbose = FALSE)
		
		if (is.null(age.classes))
			age.classes <- (min.age-1):max.age
# Check if highest age classes are <= max.age
		if (max.age < max(age.classes))
			age.classes <- c(age.classes[age.classes < max.age], max.age)
# Check if lowest age classes are >=  min.age
		if (min(age.classes) < min.age)
			age.classes <- c(min.age-1, age.classes[age.classes > min.age-1])
		
		weights.name.original <- weights.name
		weights.name <- f.set.weights(weights.name, data)
		data <- get("spade__data__with__weights", pos = 1)
		rm("spade__data__with__weights", pos = 1)
		
		spade.output.path <- f.set.paths(spade.output.path = spade.output.path,	
			csv = csv.output.path, ia.method = ia.method)
		
		frml_list <- f_check_arguments("spade", frml.ia = frml.ia, frml.if = frml.if)
		info_list <<- f_check_data(FUN = f.spade, frml_list = frml_list, data = data, 
			name.data.orig = dt.name,  min.age = min.age, max.age = max.age, 
			sex.label = sex.label,	weights.name = weights.name, fun.name = fun.name, 
			data.comment = data.comment, verbose = FALSE)
# todo_list is needed for special treatment
# last ... are for all one valued arguments to be set automatically to
# data.frame
		spade_INFO <<- f_make_spade_INFO("spade", main.fun.name = "f.spade", 
			frml_list = frml_list,
			info_list = info_list, 
			todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
				weights.name = weights.name.original,	dt.pop.name = dt.pop.name, 
				EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names),
			# now follow extra arguments for ... in the call
			backtrans.nr = backtrans.nr, bootstrap.ok = bootstrap.ok, n.boot = NULL,
			n.ppa = n.ppa, seed = seed)
		
		output.name <- f.set.output.name (fun.name = fun.name, dt.name = dt.name, 
			y.var.name = spade_INFO$yvar.names, min.age = min.age, max.age = max.age, 
			sex.label = sex.label, output.name = output.name,
			bootstrap.ok = bootstrap.ok)
		
	} 
	
	lme4.summary <- get("summary", asNamespace("lme4"))
	dt.method <- "REML"
	clrs <- f.spade.clrs(colours.ok)
	if (!subgroups.ok){
		sex.label     <- spade_INFO$sex.label
		sex.label.txt <- spade_INFO$sex.txt
	} else
		sex.label.txt <- sex.label
	lambda.orig <- lambda
	
	if (is.null(boot.dt.name))
		txt.dt.name <- dt.name
	else
		txt.dt.name <- boot.dt.name
	
	if (!subgroups.ok & !bootstrap.ok) {
		if (!automatic.ok)
			plot.dev <- 1
		if (plot.dev == 4 & fun.name != "spade.supplement") graphics.off()
		if (is.null(data))
			stop("f.spade : data.frame data is missing")
# dt.pop is made in case backtrans.nr == 1 and dt.pop = NULL at line 473
		rm.exist(".Last_spade", pos = 1)
	}
	
#--------------------------------------------------------
# Extracting data.frame name, formula and variable names
#--------------------------------------------------------
	frml.ia.char <- as.character(frml.ia)
	frml.if.char <- as.character(frml.if)
	names.used <- frml.ia.char[3]
	y.var.name <- frml.ia.char[2]
	allVarNames <- unique(c(all.vars(frml.ia), all.vars(frml.if)))
# Check on variable names in data
	if (!is.na(match("cs1", allVarNames)))
		allVarNames <- allVarNames [allVarNames != "cs1"]
	if (!is.na(match("fp1", allVarNames)))
		allVarNames <- allVarNames [allVarNames != "fp1"]
	if (length(setdiff(allVarNames,names(data))) > 0)
		stop(paste("f.spade:", dt.name, "does not contain variable(s): ",
				paste(setdiff(allVarNames,names(data)),sep=" ",collapse=" ")))
#--------------------------------------------------------------
# Check on covariables in frml.ia.char[3] and frml.if.char[3]
# if + covariables present also for
# no + and no age and no 1 in one of the two formula's
#--------------------------------------------------------------
# First check frml.ia and if still nocovariables = TRUE check also frml.if
	nocovariables <- TRUE
	if (length(all.vars(frml.ia)) > 2)
		nocovariables <- FALSE
	else if (length(all.vars(frml.ia)) == 2) {
		if (all.vars(frml.ia)[2] != "age")
			nocovariables <- FALSE
	}
	if (nocovariables) {
		if (length(all.vars(frml.if)) > 2)
			nocovariables <- FALSE
		else if (length(all.vars(frml.if)) == 2){
			if (all.vars(frml.if)[2] != "age" & all.vars(frml.if)[2] != "cs1" & 
				all.vars(frml.if)[2] != "fp1" )
				nocovariables <- FALSE
		}
	}
# Check if the covariables are unique for each person
	if (!nocovariables){
		if (sum(ifelse(table(unique(data[, allVarNames[-1]])$id) == 1, 0, 1)) > 0)
			stop("f.spade: not all covariables are unique for each person")
		# Onbekend waarom dit er in 2020 is ingezet.
		#stop("f.spade handles survey weights only with \"fp(age)\" as covariable.")
	}
	if (is.null(frml.if) | frml.if == "no.if"){
		frml.if <- "no.if"
		names.used <- frml.ia.char
		x.var.name <- frml.ia.char[3]
	}
#------------------------------------------------------------------------------
# variable  indicates the type for the intake frequency modelling
# *****
# ~cs   = probs as cubis splines of age, with BetaBinomial logistics model
# ~cs1  = probs as constant of age, with BetaBinomial logistics model
# ***** all other types are logistic normal model and use lme4 and amer
# ~1    = probs with lmer model as constant
# ~fp   = probs as fractional polynomials of age
# other = or a constant or other covariables like FFQ
#------------------------------------------------------------------------------
	if (frml.if.char[1]!="no.if"){
		if (length(frml.if.char)==2)
			frml.if <- as.formula(paste(y.var.name,"~",frml.if.char[2]))
		if (frml.if.char[3] != "1" ){
			if (length(grep("fp",frml.if.char[3])) == 1){
				model.type <- "BCNfpLfp"
				if (backtrans.nr <= 1){
					message("f.spade: backtrans.nr=1 is changed into backtrans.nr=2\nsince",
						" backtrans.nr=1 is not implemented for modeltype = \"BCNfpLfp\".")
					backtrans.nr <- 2
				}
			} else if (length(grep("cs",frml.if.char[3])) == 1)
				model.type <- "BCNfpBBcs"
			else
				model.type <- "other"
			x.var.name <- frml.if.char[3]
		} else {
			x.var.name <- ""
			model.type <- "other"
		}
		names.used <- c(names.used,frml.if.char[3])
	} else
		model.type <- "BCNfp" # 1 part fractional polynomial
	
#-------------------------------------------------------------------
# Setting LOGBOOK names of spade objects
#         for all functions except f.spade4 and f.spade.multiple
#         for these functions a general LOGBOOK is defined in these
#         functions and only the details files use the various comp.
#-------------------------------------------------------------------
	
	if (fun.name == "spade"){
#		if (subgroups.ok || bootstrap.ok){
#			if (!exists("LOGBOOK.flnm", where = 1, inherits  = FALSE)){
#				assign("LOGBOOK.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
#						output.name, "_logbook.txt"), pos = 1)
#			} 
#		} else if (is.null(boot.dt.name)) # New developping the bootstrap (20200903)
#			assign("LOGBOOK.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
#					output.name, "_logbook.txt"), pos = 1)
#		# If f.spade is called from other functions: use the existing _logbook.txt
#		
#		# name for text file with all output (screen is now only essential output)
		
		if (!subgroups.ok & !bootstrap.ok){
			DETAILS.flnm <<- DETAILS.flnm <- paste0(spade.output.path, "/",
				SPADE.FOLDERS[2], "/", output.name, "_details.txt")
			LOGBOOK.flnm <<- LOGBOOK.flnm <- paste0(spade.output.path, "/",
				SPADE.FOLDERS[2], "/", output.name, "_logbook.txt")
			
			SPADE.version <- packageVersion("SPADE.RIVM")
			SPADE.date <-  packageDate("SPADE.RIVM")
			f.catSink(paste0(
					"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
					"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
				append = FALSE, where2print = wh2pr)
		}
	} 
	table.name <- paste0(output.name,"_table")
	model.name <- paste0(output.name,"_model")
	
	if ( !subgroups.ok & !bootstrap.ok & verbose) {
		txt <- paste("\nf.spade:\n   Making a model for ",y.var.name," from ",
			txt.dt.name,			sex.label.txt, min.age, "-", max.age, "...\n")
		if (frml.if == "no.if")
			txt <- paste(txt, "   - only intake amount modelling\n\n")
		else 
			txt <- paste("\n")
		f.catSink(txt, where2print = wh2pr)
	} 
	
# Next condition is added to make capture.output write all output to 
# 0_SCREEN/ txt folder in making the manual.
	if (fun.name == "spade") {
		##		on.exit(if (sink.number() > 0) sink(), add = TRUE)
#---------------------------------------------------------
# If back-transformation is desired, and co-variables
# are present, backtrans.nr is set to 2
#---------------------------------------------------------
		if (backtrans.nr <= 1) {
			if (!nocovariables ) {
# backtrans.nr = 1 and covariables present only pseudo sampling possible
				if (backtrans.nr == 1)
					backtrans.nr <- 2	
				if (verbose)
					f.catSink(paste(
							"\n************************************************************",
							"\nf.spade: covariables present, so",
							"\n         backtrans.nr set to 2 for pseudo sampling",
							"\n************************************************************\n"),
						wh = 3)
				if (n.ppa > 1000 & verbose) {
					n.ppa <- 100
					if (verbose)
						f.catSink(paste(
								"\n************************************************************",
								"\n   f.spade: covariables present, so",
								"\n            backtrans.nr set to 2 for pseudo sampling",
								"\n   n.ppa set to 100 for pseudo back-transformation",
								"\n   for pseudo sampling n.ppa should be between 100-1000",
								"\n************************************************************\n"),
							wh = 3)
				}
			}
		} else if (n.ppa > 1000) {
			n.ppa <- 100
			if (verbose)
				f.catSink(paste(
						"\n************************************************************",
						"\n   f.spade:\n   n.ppa set to 100 for pseudo back-transformation.",
						"\n   For pseudo sampling n.ppa should be between 100-1000",
						"\n************************************************************\n"),
					wh = 3)
		}
	}
	
	if (!subgroups.ok & !bootstrap.ok) {
		if (nocovariables ) {
			if (frml.if == "no.if")
				if (backtrans.nr == 1) {
					if (verbose)
						f.catSink(paste("\n   - exact back-transformation, ",
								"n.ppa and seed are not used\n\n"), wh = 3)
				} 
			if (n.ppa < 1000 & backtrans.nr == 1){
				n.ppa <- 1000
				if (verbose)
					f.catSink(paste(
							"\n************************************************************",
							"\n   f.spade:\n   n.ppa set to 1000 for back-transformation",
							"\n   For Monte Carlo sampling n.ppa should be at least 1000",
							"\n************************************************************\n\n\n"),
						wh = 3)
			}
		}
	}
	
#----------------------------------------------------------------------
# Prepare dt, spade.dt.if, spade.dt.prev, dt.pop , EAR's, UL's AI
#----------------------------------------------------------------------
	covarNames <- all.vars(frml.ia)
	if (!is.null(frml.if))
		cNms <- unique(c(covarNames, all.vars(frml.if)[-1]))
	if (!is.na(match("cs1", cNms)))
		cNms <- cNms[cNms != "cs1"]
	.Last_spade <<- .Last_spade <- list(id.function = "f.spade", date=date(),	
		version_f.spade= gsub("\\.", "_", packageVersion("SPADE.RIVM")), 
		dt.name = dt.name)
	
	dt.data <- f.spade.data.prep(data = data, min.age = min.age, max.age = max.age,	
		sex.label = sex.label,	y.var.name =	y.var.name, 
		covarNames = cNms, weights.name = weights.name, model.type = model.type,
		dt.name = dt.name,	backtrans.nr = backtrans.nr,	verbose = verbose, 
		data.pop = dt.pop, norms.ok = norms.ok,	EARnames = EAR.names, 
		AInames = AI.names,	ULnames = UL.names, 		fun.name = fun.name, 
		bootstrap.ok = bootstrap.ok,		boot.dt.name = boot.dt.name)
	
#==============================================================================
# yrs2predict is conditional on backtrans.nr and dt.pop :
#  a) backtrans.nr = 1 and dt.pop is given :  yrs2predict = min(age) : max(age)
#  b) backtrans.nr = 1 without dt.pop      :  yrs2predict unique(data$ages)
#     in this case dt.pop is constructed based on the data
#  c) backtrans.nr > 1 pseudo sampling is used so yrs2predict unique(data$ages)
#
# This became important in February 2021, when age = 0 and missing ages in
# data were allowed. 
# Attention: yrs2predict has to be calculated every bootstrap run, but
#            age.classes only the first time
#==============================================================================
	yrs2predict <- sort(unique(dt.data$age))
	if (backtrans.nr == 1 & !is.null(dt.pop))
		yrs2predict <- min.age : max.age
	
	if (!bootstrap.ok){
		if (length(yrs2predict) < length(age.classes) -1 ){
			age.classes <- c(yrs2predict[1] - 1, yrs2predict)
		}
	}
	
	spade.dt.ia <- get("spade.dt.ia", pos = 1)
	if (frml.if != "no.if")
		spade.dt.if <- get("spade.dt.if", pos = 1)
	spade.dt.pred <- get("spade.dt.pred", pos = 1)
	if (norms.ok){
		if (!is.null(EAR.names))
			if (length(EAR.names) == 1)
				EAR.names <- "spade.EAR.1"
			else if (length(EAR.names) == 2)
				EAR.names <- c("spade.EAR.1", "spade.EAR.2")
			else stop("f.spade: only two EARs are allowed")
		
		if (!is.null(AI.names))
			AI.names <- "spade.AI"
		
		if (!is.null(UL.names))
			if (length(UL.names)==1)
				UL.names <- "spade.UL.1"
			else if (length(UL.names)==2)
				UL.names <- c("spade.UL.1","spade.UL.2")
			else stop("f.spade: only two ULs are allowed")
	}
	
	obs.per.age <- data.frame(age = as.numeric(names(table(dt.data$age))),
		nobs = as.numeric(table(dt.data$age)))
	n.yrs <- nrow(obs.per.age) 
## until 20170221max.age-min.age+1
# added 20150607 if n.yrs == 1 no fp(age) and cs(age) are allowd
# only 1 and cs1
	if (n.yrs < 4 & ( (length(grep("fp",frml.ia.char[3]))>0) |
			length(grep("cs",as.character(frml.if))>0) )){
		if (length(grep("fp",frml.ia.char[3])>0))
			if (n.yrs==1)
				stop ("\nOnly  ~ 1 is allowed in frml.ia, since there is  1 age unit\n")
		if (length(grep("cs(age)",frml.if.char[3]))==1 )
			stop ("\nThere are less than 4 age units, so only ~cs1 of fp(age,1) are",
				"allowed in frml.if",
				"\nAt least 4 age units are needed for using ~ cs(age)\n")
	}
	if (is.null(dt.pop) & backtrans.nr == 1){
# In this case dt.pop is constructed with population numbers
# equal to nobs per age, to do a right post stratification weighting, 
# assuming that the data reflects the population numbers. 
# In this case one has to use obs.per.age, since dt.pop is build based on 
# the data.
#	NOTE: This is not needed in case backtrans.nr == 2 and the survey weights
#       contain also age, which should be the case (see documentation)
#
#      change also yrs2predict because no dt.pop weights for missing years
#
		dt.pop <- data.frame(age=obs.per.age$age, 
			pop.male=rep(0,n.yrs),	pop.female=rep(0,n.yrs),stringsAsFactors = FALSE)
		if ( n.yrs != 2){
			dt.pop[,2] <- dt.pop[,3] <- obs.per.age$nobs
		} else 
		{
			for (ii in 1:nrow(obs.per.age))
				dt.pop[obs.per.age$age[ii]==dt.pop$age,2] <- obs.per.age[ii,2]
			dt.pop[,3] <- dt.pop[,2]
			if (sum(dt.pop[,2] == 0) > 0 & verbose) {
				f.catSink("f.spade: *** no observations for ages: ***\n", 
					object2print = dt.pop[dt.pop[,2]==0,"age"])
			}
		}
		assign("spade.dt.pop", dt.pop, pos = 1)
		if ( !subgroups.ok &  !bootstrap.ok & verbose)
			f.catSink(paste("f.spade: population data constructed for sample\n",
					"results represent only the sample, not the population.\n"))
	}
#-------------------------------------------------------------------------	
# Calculation of  sample statistices
#-------------------------------------------------------------------------	
	if (!bootstrap.ok){
		s.sts <- f.spade.sample.stats(dt.spade = dt.data, dt.spade.name = dt.name, 
			frml.if = frml.if, y.var.name = y.var.name, sex.label = sex.label,
			weights.name.original = weights.name.original, 
			weights.name = weights.name, dt.pop = dt.pop)
	} else 
		s.sts <- NULL
#--------------------------------------------------------
# Create dataset with one case per person to predict on
# and order w.r.t. age and id (this sequence!)
#--------------------------------------------------------
	spade.dt.pred <<- 
		spade.dt.pred[order(spade.dt.pred$age, spade.dt.pred$id),]
	if (boot3.ok) {
		DETAILS.flnm <<- paste0(spade.output.path,"/", SPADE.FOLDERS[2], 
			"/bootstrap3_log.txt")
	} # boot3.ok = TRUE only in f.spade.maxfort.bootstrap
	
#------------------------------------
# Keep original of selection
# and start of logistic regression
# with mfp/lmer or only lmer
#------------------------------------
	if (as.character(frml.if)[1] != "no.if"){
		formula.if <- as.formula(frml.if)
	} else
		formula.if <- frml.if
	tmp.last <- get(".Last_spade" , pos = 1) 
	.Last_spade <- c(tmp.last,
		list(formula.ia = as.formula(frml.ia), formula.if = frml.if,
			y.var.name = y.var.name, min.age = min.age, max.age = max.age,
			sex.label =	sex.label, sex.label.txt = sex.label.txt,  seed = seed,
			output.name = output.name, model.type = model.type, 
			weights.name.orig = weights.name.original, weights.name = weights.name, 
			age.classes = age.classes, dt.pop.name = dt.pop.name,
			yrs2predict = yrs2predict,
			backtrans.nr = backtrans.nr,	n.ppa = n.ppa,	obs.per.age=obs.per.age, 
			sample.AM = s.sts$sample.AM, 
			sample.AM.pos = s.sts$sample.AM.pos, 
			sample.AM.freq = s.sts$sample.AM.freq, 	
			sample.AM.page = s.sts$sample.AM.page, 
			sample.AM.pos.page = s.sts$sample.AM.pos.page, 
			sample.AM.freq.page = s.sts$sample.AM.freq.page, 	
			prb = prb, data.population = dt.pop,
			spade.output.path = spade.output.path)
	)
	assign(".Last_spade", .Last_spade, pos = 1)
	
	if (verbose){
		f.catSink("\n\n======  Info data and model f.spade  ======\n\n")
		# Make the data frame with number of persons per age etcetera
		# Is een beetje rommelig in f.spade.final.stats...
		f.spade.final.stats(spadeModelFS = .Last_spade, dtIntakeFS = dt.data, 
			output.name = DETAILS.flnm, where2print = 31)
	}
	if (!subgroups.ok)
		ttl.line <-paste(sex.label.txt, "age", min.age, "-", max.age)
	else 
		ttl.line <- paste(sex.label, "age", min.age, "-", max.age)
	psample <- NULL
	
	if (as.character(frml.if)[1] != "no.if") {
#---------------------------------------------------------------------------
# Use spade.dt.if for modelling the y.var.name  frequency family=binomial 
# with  a) mfp and glmer in case ~fp(age)
#       b) gamlss in case ~cs1 or ~cs(age)
#       c) glmer ~1  in case fp1
#---------------------------------------------------------------------------
		spade.dt.if <- get("spade.dt.if",pos=1)
		if (frml.if.char[3]=="fp1" || frml.if.char[3]=="cs1")
			frml.if.lme <- paste(y.var.name,"~ 1 + (1|id)")
		else 
			frml.if.lme <- paste(y.var.name,"~",frml.if.char[3],"+ (1|id)")
		if (!bootstrap.ok)
			f.catSink(paste("\n      f.spade model = ",model.type," formula freq = ",
					frml.if.lme,"\n"))
		assign("frml.if.lme",frml.if.lme,pos=1)
		on.exit(if (exists("frml.if.lme", where = 1, inher = FALSE)) 
				rm(frml.if.lme,pos = 1) , add = TRUE)
		fitted.nu.if <- NULL # remains NULL if extra covariables in model
#==========================================================================
# Start modelling intake frequency by fractional polynomials fp(ageScaled)
#==========================================================================
		if (model.type == "BCNfpLfp" ){
			if (!is.na(match("age",all.vars(frml.if))))
				frml.if.char[3] <- gsub("age","ageScaled",frml.if[3])
			frml.if.lme <- assign("frml.if.lme",
				paste(y.var.name,"~",frml.if.char[3],"+ (1|id)"), pos=1)
			
			f.catSink(paste("\nf.spade: start modelling intake frequency with",
					"fractional polynomials\n"), object2print = frml.if.lme, digits = NULL,
				where2print = wh2pr)
			
			cf.frml <- paste(y.var.name,"~ ",frml.if.char[3])
			cf.mfp <- mfp (as.formula(cf.frml),data=get("spade.dt.if",pos=1),
				family=binomial,rescale = FALSE)
			cfcf <- as.character(cf.mfp$formula)
			cf.mfp$formula <- paste(cfcf[2],cfcf[1],cfcf[3])
			frml.if.lme <- paste0(cfcf[2],cfcf[1],cfcf[3],	" + (1|id)")
			nn.if <- nrow(spade.dt.if)
			if (!is.null(weights.name.original))
				res.lme.if <- glmer(as.formula(frml.if.lme), data=get("spade.dt.if",pos=1),
					na.action =	na.omit, weights = spade.dt.if[,weights.name],
					family=binomial,nAGQ=20)
			else
				res.lme.if <- glmer(as.formula(frml.if.lme), data=get("spade.dt.if",pos=1),
					na.action =	na.omit,  family=binomial,nAGQ=20)
			if (backtrans.nr <= 1) {
				f.catSink("f.spade: ATTENTION\n")
				if (model.type!="BCNfpLfp")
					fitted.nu.if <- predict(cf.mfp, data.frame(age = yrs2predict))
				else {
					aRV <- spade.dt.pred[1,"age"] / spade.dt.pred[1,"ageScaled"] 
					fitted.nu.if <- 
						predict(cf.mfp, data.frame(ageScaled = (yrs2predict)/aRV))
				}
			} else {
				psample <- spade.dt.pred
				n.psample <- nrow(psample)
				mdl.matrix <- model.matrix(res.lme.if)
				if (ncol(mdl.matrix)==1)
					mdl.matrix <- matrix(mdl.matrix,ncol=1)
				psample$food.nu <- mdl.matrix %*% fixef(res.lme.if)
				if (sum(names(psample) == "age") > 0) {
					fitted.nu.if <- tapply(psample$food.nu, psample$age ,mean)
				}	else
					fitted.nu.if <- rep(mean(psample$food.nu), length(yrs2predict))
				sigma.between.if <- sqrt(c(VarCorr(res.lme.if)$id))
				psample$food.sigma <- rep(sigma.between.if,n.psample)
				psample$id <- as.numeric(as.character(psample$id))
			}
			.Last_spade$resLfp.if <- lme4.summary(res.lme.if)
		}	else if (model.type == "BCNfpBBcs") {
#------------------------------------------------------------------------------
# Start gamlls fit Beta-Binomial model with: mu=logit scale / sigma log scale
#------------------------------------------------------------------------------
#
#----------------------------------------------------------------------------
# First analysis of BetaBinomial logistic model in gamlss
# to find out if sigma should be constant (res1) of age dependent (res2)
#----------------------------------------------------------------------------
			# If weights.name == NULL make all gamlls.wghts equal to 1  (20221205)
			if (is.null(weights.name)){
				yyy.w <- rep(1, times = nrow(spade.dt.if))
			} else {
				if (min(spade.dt.if[, weights.name]) == 0)
					stop("f.spade: zero's in",weights.name)
				else
					yyy.w <- spade.dt.if[, weights.name]
			}
			assign("gamlss.wghts", yyy.w,pos=1)
			on.exit( if (exists("gamlss.wghts", where = 1, inher = FALSE))
					rm.exist("gamlss.wghts", pos = 1), add = TRUE)
			if (length(grep("cs1",frml.if.char[3])) == 0 )
				frml.if.use <- frml.if
			else {
				frml.if.use <- as.formula(paste(frml.if.char[2],frml.if.char[1],1,
						substring(frml.if.char[3],4)))
# Check that cs1 is not in formula (possible for variables)
				if (length(grep("cs1",as.character(frml.if.use)[3])) == 1)
					stop("f.spade: a co-variable name contains \"cs1\" : change name")
			}
			mean.freq <- tapply(spade.dt.if$consump, spade.dt.if$age, mean)
			mean.freq <- data.frame(age=as.numeric(names(mean.freq)),
				mu.freq = as.numeric(mean.freq))
			if (!bootstrap.ok) {
				if (length(grep("cs1", frml.if.char[3])) == 1 )
					f.catSink(paste("\nf.spade: start modelling intake frequency with\n"),
						obj = frml.if.use, where2print = wh2pr, digits = NULL)
				else
					f.catSink(paste("\nf.spade: start modelling intake frequency with\n"),
						obj = frml.if, where2print = wh2pr , digits = NULL)
				
				res1 <- gamlss(frml.if.use, data = spade.dt.if, family = BB,
					weights = gamlss.wghts,	method = RS(),
					control = gamlss.control(trace = FALSE, c.crit  = 0.1, n.cyc = 100),
					i.control = glim.control())
				
#	   		if (length(grep("age",frml.if.char[3])) > 0){
# no variable sigma but implementation is still present
#
				if (FALSE){
#----------------------------------------------------------	   		
# no second model possible, since age is not a co-variable
#----------------------------------------------------------
					if (verbose)
						print(paste(as.character(frml.if)[2],"~",as.character(frml.if)[3],
								", sigma.formula = ~cs (age)"))
					res2 <- try(gamlss(frml.if,sigma.formula=~cs(age), data=spade.dt.if,
							family=BB,weights=gamlss.wghts,method=RS()), silent = TRUE)
					if (!inherits(res2, "try-error")) {
						GAIC.res <- GAIC(res1,res2)
						n.best <- as.numeric(substring(dimnames(GAIC.res)[[1]][1],4,4))
					} else {
						n.best <- 1
						GAIC.res <- NULL
					}
				} else {
					n.best <- 1
					GAIC.res <- NULL
				}
				switch(n.best,
					{
						res.BB <- res1
						BB.best.formula <- c(paste(frml.if.char[2],frml.if.char[1],
								frml.if.char[3]),"   ~ 1")
					},{
						res.BB <- res2
						BB.best.formula <- c(paste(frml.if.char[2],frml.if.char[1],
								frml.if.char[3])," ~ cs(age)")
					})
				.Last_spade$BB.best.formula <- BB.best.formula
				.Last_spade$model.fit.BB <- res1 ## res.BB is replaced by res1
				assign(".Last_spade", .Last_spade, pos = 1)
				
				## 20140411 NExt line changed from if "(plot.dev[1] > 0)" into actual
				if (plot.dev[1] > 0 & !bootstrap.ok) {
#------------------------------------------------------------------------------				
# Plot 1 if BB model is used best model fit, but we use only sigma.formula ~ 1
#------------------------------------------------------------------------------
					for (dev.ii in plot.dev) {
						f.dev.on(dev.ii, spade.output.path, output.name)
						ttl.gamlss <- paste("Diagnostic plot for Beta-Binomial model fit",
							"of\n",y.var.name," in ",txt.dt.name,"   ", ttl.line)
						f.gamlss.plot(res.BB, main.txt = ttl.gamlss, xvar = spade.dt.if$age,
							colours.ok=colours.ok,summaries = FALSE,cex.main=1.25)
						f.ask.return(automatic.ok)
						if (dev.ii == 2 || dev.ii == 3)	dev.off(dev.cur())
					}
				}
				
#-----------------------------------------------------------------
# If  verbose : write to Console and to _details file
#    !verbose : write only to file also during a bootstrap
#    ii = 2 : write to file
#-----------------------------------------------------------------
				if (!bootstrap.ok)
					if (frml.if.char[3] != "1"){
						f.catSink("\n\n======== Results modelling intake frequency ========\n\n",
							where2print = wh2pr)
#						cat(">>> BEST GAMLSS MODEL from GAIC\n")
#						cat(">>> for",y.var.name,"in ", dt.name,ttl.line,"\n")
#						cat(BB.best.formula,"\n")
#						if (!is.null(GAIC.res)) {
#							cat("GAIC results:\n")
#							print(GAIC.res)
#							cat("\nResults for best beta-binomial model\n")
#						}
					}
				if (length(unique(gamlss.wghts)) > 0){
					f.catSink(txt = "Summary of weights used in gamlss\n", 
						obj = summary(gamlss.wghts), wh = wh2pr)
				} else {
					f.catSink(txt = "No weights used in gamlss\n", wh = wh2pr)
					gamlss.weights <- NULL
				}
				model.res.if <- f.summary.gamlss(res.BB, type = "qr", robust = TRUE, 
					verbose = verbose)
				f.catSink("\nFit of Beta-Binomial logit model with cubic splines\n", 
					obj = model.res.if, wh = wh2pr)
				
				.Last_spade$res.gamlss.diagnostics <- f.gamlss.diagnostics(res.BB, 
					xvar = NULL, verbose, subgroups.ok, bootstrap.ok)
				.Last_spade$gamlss.weights <- gamlss.wghts
				
				if (!is.null(weights.name) &  !subgroups.ok &  !bootstrap.ok)
					if (length(unique(gamlss.wghts)) > 1){
						f.catSink(obj = model.res.if, digits = dgts, wh = wh2pr)
						f.catSink(paste(
								"\n=======================================================\n",
								" Attention, weights are used in this gamlss model.\n",
								" Therefore, only the Estimates values are valid and used.\n",
								" Confidence intervals for the percentiles of the\n",
								" habitual intake distributions and population proportions\n",
								" can be obtained with a bootstrap\n"), wh = wh2pr)
					}
			} else {
#-------------------------------------------------
# During bootstrap fit only the best BB-model
# and use as parameter start values the values
# of paste0(model.name)
				
				sigma.frml <- .Last_spade$BB.best.formula[2]
# Change 30-5-2013 frml.if changed into frml.if.use where ~ cs1 
# is changed into 1
				res.BB <- try(gamlss(frml.if.use,
						formula.sigma=as.formula(sigma.frml), data = spade.dt.if, family = BB,
						weights = gamlss.wghts, method = RS(),
						control = gamlss.control(trace = FALSE, c.crit = 0.1, n.cyc = 100),
						i.control = glim.control()), silent = TRUE)
				if (inherits(res.BB, "try-error")){
# in case gamlss crashes kk.imat = kk.imat+1 and kk remains kk in
					return(NULL)
				}
			}
			f.catSink("\n", wh = wh2pr)
			rm(list="gamlss.wghts",pos=1)
#-------------------------------------------------------
# Fit of best model for mu and sigma to use in f.spade
# if no other covariables are present then age
#-------------------------------------------------------
			warn.off()
			if (backtrans.nr < 2) {
				BB.pars <- data.frame(age = yrs2predict)
				zzz <- predictAll(res.BB, newdata = BB.pars, type = "response", 
					verbose = FALSE)
				BB.pars <- data.frame(BB.pars,mu=zzz$mu,sigma=zzz$sigma)
				BB.pars$alpha <- BB.pars$mu  / BB.pars$sigma
				BB.pars$beta  <- (1-BB.pars$mu) / BB.pars$sigma
				.Last_spade$fitted.nu.if <- BB.pars
				.Last_spade$psample <- NULL
				psample <- NULL
			} else if (backtrans.nr >= 2) {
# Next step is needed to make that the prediction is o.k.
				zzz <- predictAll(res.BB,newdata=spade.dt.pred,type="response", 
					verbose = FALSE)
				psample <- spade.dt.pred
				psample$food.alpha <- zzz$mu  / zzz$sigma
				psample$food.beta  <- (1-zzz$mu) / zzz$sigma
				psample$id <- as.numeric(as.character(psample$id))
			}
			## 20201111		.Last_spade$Start.RSeed.BB <- .Random.seed
			assign(".Last_spade", .Last_spade, pos = 1)
			## 20210907 changed from if ( !subgroups.ok & !bootstrap.ok & !nocovariables) {
			if (!bootstrap.ok) {
#-----------------------------------------------------
# BB model plot 2: best model fit in case covariables!
#-----------------------------------------------------
#-----------------------------------------------------
# BB model plot 2a: density of best fitted BB model
#                   in case of covariables
#-----------------------------------------------------
				spade.dt.if$freq.pred <- predict(res.BB, type = "response", verbose = FALSE)
				Espade <- tapply(spade.dt.if$freq.pred, spade.dt.if$age, mean)
				Espade <- data.frame(age=as.numeric(names(Espade)),
					Efreq=as.numeric(Espade))
				## 20140411 Next line changed from if (plot.dev[1] > 0) into actual
				## 20210907 changed if (plot.dev[1] > 0 &  !subgroups.ok & !bootstrap.ok)
				if (plot.dev[1] > 0 &  !bootstrap.ok) {
					for (dev.ii in plot.dev) {
						f.dev.on(dev.ii, spade.output.path, output.name)
						par(mfrow = c(1, 1))
						plot(spade.dt.if$age, spade.dt.if$freq.pred, lwd = 2,type = "n",
							ylim=c(0,1.25),	xlab="age",	ylab="intake frequency",main=
								paste("Logit model with Beta-Binomial distibution",
									"\n", y.var.name, "of ", txt.dt.name, "\n", ttl.line), cex.main = 0.60)
						points(mean.freq, col=clrs$blue, pch = 19, cex = 0.65)
						lines(Espade, col = clrs$red, lwd = 2)
						points(Espade, col = clrs$red, pch = 17, cex = 0.65)
						points(spade.dt.if$age, spade.dt.if$freq.pred, cex = .6, pch = 1)
						legend("topleft",legend=c("sample: mean frequency per age",
								"Spade: mean predicted frequency per age",
								"Spade:predictions per \"basic person\""),
							col=c(clrs$blue,clrs$red,clrs$black),cex=0.65,pch=c(19,17,1))
						if (dev.ii == 2 || dev.ii == 3)
							dev.off(dev.cur())
						f.ask.return(automatic.ok)
					}
				}
			}
			warn.on()
			if (backtrans.nr >=2) {
				psample$spade.times <- f.spade.times (psample, n.ppa, weights.name,
					dt.pop, min.age, max.age,	sex.label)
			}
			if (backtrans.nr == 5){
#==============================================================
#== cs - gamlls model                                        ==
#== backtrans.nr = 5: end of f.spade in case of 3-part model ==
#==    needed in f f.spade3 part 3a: supplement modelling    ==
#==    which uses f.spade.supplement                         ==
#==============================================================
				names(psample)[names(psample) == "food.alpha"] <- "supp.alpha"
				names(psample)[names(psample) == "food.beta"] <- "supp.beta"
				.Last_spade$res.BB <- res.BB
				.Last_spade$pseudo.sample <- psample
				assign(paste0(output.name, "_model"), .Last_spade, pos = 1)
				if (plot.dev == 4 & fun.name != "spade.supplement" & fun.name != "spade4") 
					graphics.off()
				return (psample)
			} 
		} else {
#==================================================================
# Start modelling intake frequency by logit-Normal y.var.name ~ 1
#==================================================================
			f.catSink(paste("\nf.spade: start modelling intake frequency",
					y.var.name," ~ 1 \n"), object2print = frml.if.lme)
			if (is.null(weights.name.original))
				res.lme.if <- glmer (as.formula(frml.if.lme),data=get("spade.dt.if",pos=1),
					na.action=na.omit,family=binomial,nAGQ=20)
			else {
				res.lme.if <- glmer (as.formula(frml.if.lme),data=spade.dt.if,
					na.action=na.omit,family=binomial,weights=if.wghts,nAGQ=20)
			}
			model.res.if <- lme4.summary(res.lme.if)
			f.catSink(object2print = model.res.if, digits = dgts)
			if (backtrans.nr == 1 & frml.if.char[3] == "fp1") {
				# R 3.0.2 changed res.lme.if@fixef[1] into fixef(res.lme.if)[1]
				fitted.nu.if <- rep(fixef(res.lme.if)[1],length(yrs2predict))
			} else {
# new in spade_v2.10
				psample <- spade.dt.pred
				n.psample <- nrow(psample)
				spade.dt.pred$id <- as.factor(spade.dt.pred$id)
				mdl.matrix <- model.matrix(res.lme.if)
				if (ncol(mdl.matrix)==1)
					mdl.matrix <- matrix(mdl.matrix,ncol=1)
				assign("zzz", res.lme.if, pos = 1)
				psample$food.nu <- mdl.matrix %*% fixef(res.lme.if)
				if (sum(names(psample)=="age") > 0) {
					fitted.nu.if <- tapply(psample$food.nu,psample$age,mean)
				}	else
					fitted.nu.if <- rep(mean(psample$food.nu),length(yrs2predict))
				sigma.between.if <- sqrt(c(VarCorr(res.lme.if)$id))
				psample$food.sigma <- rep(sigma.between.if,n.psample)
				psample$id <- as.numeric(as.character(psample$id))
# new 19-10-2012 next three lines
#==============================================================
#== ~fp(age) or ~ 1 - lme4 model                              ==
#== backtrans.nr = 5: end of f.spade in case of 3-part model ==
#==    needed in f f.spade3 part 3a: supplement modelling    ==
#==    which uses f.spade.supplement                         ==
#==============================================================
				if (backtrans.nr == 5) {
					names(psample)[names(psample)=="food.nu"] <- "supp.nu"
					names(psample)[names(psample)=="food.sigma"] <- "supp.sigma"
					.Last_spade$pseudo.sample <- psample
					assign(model.name, .Last_spade, pos = 1)
					## if (plot.dev == 4) graphics.off() pdf open laten staan
					return(psample)
				}
			}
		}
#-----------------------------------------------------
# after fit actions for all Logistic models (not cs)
#-----------------------------------------------------
		if (model.type == "BCNfpLfp") {
			nms.fixed <- names(fixef(res.lme.if))
			fixed <- fixef(res.lme.if)
			dims.N <- res.lme.if@devcomp$dims["n"]
			var.between.if <- c(VarCorr(res.lme.if)$id)
			.Last_spade$var.between.if <- var.between.if 
			.Last_spade$fitted.nu.if <- fitted.nu.if
			if (backtrans.nr < 2) {
				.Last_spade$psample <- NULL
			} else {
				psample$spade.times <- f.spade.times (psample,n.ppa,weights.name,
					dt.pop,min.age,max.age,	sex.label)
			}
			if (backtrans.nr == 5){
#==============================================================
#== backtrans.nr = 5: end of f.spade in case of 3-part model ==
#==    needed in f f.spade3 part 3a: supplement modelling    ==
#==============================================================
				names(psample)[names(psample)=="food.nu"] <- "supp.nu"
				names(psample)[names(psample)=="food.sigma"] <- "supp.sigma"
				.Last_spade$fitted.nu.if <- fitted.nu.if
				.Last_spade$pseudo.sample <- psample
				assign(model.name, .Last_spade, pos = 1)			  
				if (plot.dev==4) graphics.off()
				return (psample)
			}
			if (verbose){
				model.res.if <- summary(res.lme.if)
				f.catSink(object2print = model.res.if, digits=dgts, wh = wh2pr)
			}
			.Last_spade <- c(.Last_spade,list(lmer.formula.if = frml.if.lme,
					lmer.family.if= "binomial", fitted.nu.if = fitted.nu.if,
					n.indiv.if=dims.N, var.between.if=var.between.if)) 
			## not used 20201112			Start.RSeed.BB = .Random.seed))
			assign(".Last_spade", .Last_spade,pos=1)
			if (verbose){
				model.res.if <- summary(res.lme.if)
				print(model.res.if, digits=dgts)
			}
			model.res.if <- lme4.summary(res.lme.if,cor = FALSE)
			f.catSink("\n\n=========== Results modelling intake frequency ==========\n",
				obj = model.res.if, digits = dgts, width = 120)
			f.catSink("========================================================\n")
			f.catSink("\n\n=========== Results modelling intake frequency ==========\n", 
				object2print = model.res.if, digits = dgts)
			f.catSink("========================================================\n")
		}
		if (exists("frml.if.lme",where=1,inher = FALSE))
			remove("frml.if.lme",pos=1)
	} # End of frequency modelling  (beginning at line )
	
	
 #---------------------------------------------------------------
# START modelling of amounts (2 cases)
#		a) In case of modelling the frequencies
#				 all rows with a zero are eliminated
#		b)	Only daily intakes assumed all cases are considered
#---------------------------------------------------------------
#
#----------------------------------------------------
# Start the modelling of the habitual intakes
# for individuals with at least ONE positive intakes.
#----------------------------------------------------
	
	iter.ok <- TRUE
	first.step <- TRUE
	if (frml.ia.char[3] == "1"){
		x.var.name <- ""
	} else
		x.var.name <- frml.ia.char[3]
#-----------------------------------------------------------------------
# START modelling intake amounts
#-----------------------------------------------------------------------
	f.catSink("\n\n======== Results modelling intake amounts ========\n\n",
		where2print = wh2pr)
	while(iter.ok) {
		res.BC <- f.boxcox.lm(as.formula(paste(y.var.name, "~ 1")), 
			data = spade.dt.ia, lambda = lambda.orig, alpha.ci = 0.05, plotit = FALSE)
		f.catSink(txt = "Fit of Box-Cox transformation parameter lambda\n", 
			object2print = res.BC,	digits = dgts, where2print = wh2pr)
#-------------------------------------------------
# Next statement is needed during the bootstrap
#-------------------------------------------------
		# Next line was max(0,res.BC$lambda) but if lambda is very small ~ 10^(-16)
		# the Box-Cox transformation gives wrong results
		lambda <- max(0, round(res.BC$lambda, digits = 4))
		spade.dt.ia$intake.trans <- f.boxcox(spade.dt.ia[, y.var.name], lambda)
		assign("spade.dt.ia",spade.dt.ia,pos=1)
		dt.data <- get("spade.dt.ia",pos=1)
#---------------------------------------------------------
# if plot.dev > 0: plot the first 5 plots for the amounts
#---------------------------------------------------------
		sex.age.line <- paste0("\n ",	sex.label.txt, " ; age ",min.age, "-",
			max.age)
		if (plot.dev[1] > 0) {
			for (dev.ii in plot.dev) {
				f.dev.on(dev.ii,spade.output.path, output.name)
				##------------------------------------------------------------------------------				
				## Plot 0 Histogram original intakes 
				##------------------------------------------------------------------------------
#				MASS::truehist(dt.data[,y.var.name],xlab = paste(y.var.name,"intakes"),
#					main=	paste("Original data for ", y.var.name," in ",
#						txt.dt.name,sex.age.line),col=clrs$truehist)
#				if (dev.ii== 2 || dev.ii == 3) {
#					on.exit(.spade.plot.nr <<- 0, add = TRUE)
#					dev.off(dev.cur())
#				}
#				if (dev.ii == 1) f.ask.return(automatic.ok)
#------------------------------------------------------------------------------				
# Plot 1 Original intakes (with age-means) plotted against age
#------------------------------------------------------------------------------
				plot(dt.data$age,dt.data[,y.var.name],pch=".",cex=2,
					xlab="age",ylab = paste(y.var.name,"intakes"))
				if (first.step)
					title(main=	paste("Original data for ", y.var.name," in ",
							txt.dt.name,sex.age.line))
				else
					title(main=	paste0(y.var.name, " in ", txt.dt.name, sex.age.line,
							"\n", nrow(spade.dt.outliers), " outliers removed\n lambda = ",
							round(lambda,digits=dgts)), cex.main = 0.75)
				points(sort(unique(dt.data$age)),
					tapply(dt.data[,y.var.name], dt.data$age, mean, na.rm = TRUE))
				if (dev.ii== 2 || dev.ii == 3) dev.off(dev.cur())
				if (dev.ii == 1) f.ask.return(automatic.ok)
#------------------------------------------------------------------------------				
# Plot 2 Histogram original intakes 
#------------------------------------------------------------------------------
				f.dev.on(dev.ii,spade.output.path,output.name)
				MASS::truehist(dt.data[,y.var.name],xlab = paste(y.var.name,"intakes"),
					main=	paste("Original data for ", y.var.name," in ",
						txt.dt.name,sex.age.line),col=clrs$truehist)
				if (dev.ii== 2 || dev.ii == 3) {
					on.exit(.spade.plot.nr <<- 0, add = TRUE)
					dev.off(dev.cur())
				}
				if (dev.ii == 1) f.ask.return(automatic.ok)
#----------------------------------------
# Plot 3 Estimation of Box-Cox parameter
#----------------------------------------
				if (is.null(lambda.orig)) {
					f.dev.on(dev.ii,spade.output.path,output.name)
					f.boxcox.lm(as.formula(paste(y.var.name, "~ 1")), data = spade.dt.ia,
						lambda = lambda.orig, alpha.ci = 0.05,plotit = TRUE)
					lambda.line <- paste0( "\nlambda = ", round(res.BC$lambda,dgts),
						"  (",round(res.BC$LB,dgts),",",	round(res.BC$UB,dgts),")")
					if (first.step)
						title(main=	paste("Box-Cox plot for original data for ", y.var.name,
								" in ", txt.dt.name,sex.age.line,lambda.line),cex.main=0.8)
					else
						title(main=	paste(y.var.name," in ",txt.dt.name,sex.age.line,
								"\n",nrow(spade.dt.outliers), " outliers removed",lambda.line),
							cex.main=0.8)
					if (dev.ii== 2 || dev.ii == 3) dev.off(dev.cur())
					if (dev.ii == 1) f.ask.return(automatic.ok)
				}
#------------------------------------------------------------------------------				
# Plot 4 Original + transformed intakes: histogram and qqplot (no residuals)
#------------------------------------------------------------------------------
				f.dev.on(dev.ii,spade.output.path,output.name)
				par(mfrow = c(2, 2), oma = c(0, 0, 2.5, 0))
				hist(dt.data[, y.var.name], main = "Intakes before\nBox-Cox trans.",
					cex = 0.75, xlab = y.var.name)
				hist(dt.data$intake.trans, main = "Intakes after \nBox-Cox trans.",
					cex = 0.75, xlab = paste(y.var.name, "transformed"))
				qqnorm(dt.data[, y.var.name], main =
						"Normal Q-Q plot\nOriginal intakes", cex.main = 0.8)
				qqline(dt.data[, y.var.name])				
				qqnorm(dt.data$intake.trans,
					main = paste("BoxCox transformed intakes\nlambda =",
						round(lambda, digits = dgts)), cex.main = 0.8)
				qqline(dt.data$intake.trans)
				mtext(paste("Diagnostic plots for ", y.var.name," in ",txt.dt.name,
						sex.age.line), outer = TRUE, cex.main = 0.8)
				par(mfrow = c(1, 1))
				if (dev.ii== 2 || dev.ii == 3) dev.off(dev.cur())
				if (dev.ii == 1) f.ask.return(automatic.ok)
#------------------------------------------------------------------------------				
# Plot 5 Plot of transformed intakes against age
#------------------------------------------------------------------------------
				f.dev.on(dev.ii,spade.output.path,output.name)
				plot(dt.data$age, dt.data$intake.trans, xlab = "age", ylab =
						"Transformed intakes", type = "n")
				if (first.step)
					title(main=	paste("Transformed data for",y.var.name," in ", txt.dt.name,
							sex.age.line,"   lambda = ",round(lambda,digits=dgts)))
				else
					title(main=	paste("Transformed ", y.var.name," of ",txt.dt.name,
							sex.age.line,"\n", nrow(spade.dt.outliers),
							"outliers removed   lambda = ",	round(lambda,digits=dgts)),
						cex.main=0.75)
				points(dt.data$age, dt.data$intake.trans, pch = ".")
				points(sort(unique(dt.data$age)),
					tapply(dt.data$intake.trans,dt.data$age,mean,na.rm = TRUE))
				if (dev.ii== 2 || dev.ii == 3) dev.off(dev.cur())
				##			if (dev.ii == 1) f.ask.return(automatic.ok)
			}
		}	
#----------------------------------------------------------------
# Fit the LM or FP model on intake.trans with lm or mpf library
#----------------------------------------------------------------
		if (match("age", all.vars(frml.ia), nomatch = 0) == 0) {
			if (!is.null(weights.name)  & length(unique(spade.dt.ia[,weights.name])) > 1){ 
				res.mfp <- lm(as.formula(paste("intake.trans ~ ",frml.ia.char[3])),
					data=spade.dt.ia,	weights=spade.dt.ia[, weights.name])
				wwweights <- sqrt(res.mfp$weights / mean(res.mfp$weights))
				spade.resid <- wwweights * res.mfp$residuals
			} else {
				res.mfp <- lm(as.formula(paste("intake.trans ~ ",frml.ia.char[3])),
					data=spade.dt.ia)
				spade.resid <- res.mfp$residuals
			}
			res.mfp$powers <- NULL
			res.mfp$scale <- NULL
			res.mfp$formula <- as.formula(paste("intake.trans ~ ",frml.ia.char[3]))
		} else {
			
			# age as covariable ONLY
			frml.ia <- as.formula(paste("intake.trans ~",	as.character(frml.ia)[3]))
#-----------------------------------------------------------------------------
# Change 31-3-2015 mfp weights in mfp: should be possible, but it uses
#                  the weights in another way than we need
# 2015-09-16 gamlss takes the weights as we need, but the implementation is
# not as in Sauerbrei. Carrying out a bootstrap turned out it is very instable
# Choice: the first approach were the elderly are slightly weighted more
# 20201107 Take weighted mean per age (only for ~fp(age)) and fit this model
#-----------------------------------------------------------------------------
			if (length(all.vars(frml.ia)) == 2 & !is.null(weights.name.original) &
				length(unique(spade.dt.ia[,weights.name])) > 1){
				# last condition added 20200911 since differences between f.spade and
				# f.spade.subgroups in case there anre no weights / alle weights == 1
# NExt chunck wat too rigid, eg. FAO Mexico
#				if (FALSE){ ## 20230419 This way is too rigid
#					mean.per.age <- tapply(spade.dt.ia$intake.trans, spade.dt.ia$age, mean)
#					spade.dt.tmp <- data.frame(age = as.numeric(names(mean.per.age)),
#						intake.trans = mean.per.age)
#					for (ii in 1:nrow(spade.dt.tmp)){
#						lst <-  spade.dt.ia$age == spade.dt.tmp$age[ii]
#						spade.dt.tmp$intake.trans[ii] <- weighted.mean(
#							spade.dt.ia[lst, "intake.trans"], spade.dt.ia[lst, weights.name]) 
#					}
#				}
#				## spade.dt.tmp <<- spade.dt.tmp 
#				##spade.dt.tmp <<- spade.dt.ia
				res.mfp <- mfp(frml.ia, data = spade.dt.ia, rescale = TRUE, weights =
						spade.dt.ia[, weights.name]) 
				spade.resid <- 
					predict(res.mfp, newdata = spade.dt.ia) - spade.dt.ia[, "intake.trans"]
			} else {    
				# not yet possible to take weights into account in mfp, when age
				# is not the only covariable
				res.mfp <- mfp(frml.ia, data = spade.dt.ia, rescale = TRUE)
				spade.resid <- res.mfp$residuals
			}
		}
		dt.spade.resid <- cbind(
			spade.dt.ia[, c("id", "sex", "age", weights.name, "intake.trans")], 
			spade.resid)
		names(dt.spade.resid)[ncol(dt.spade.resid)] <- "resid"
		
		spade.mfp.weights <- rep(1, length(spade.resid))
		model.res.ia <- summary(res.mfp)
#-----------------------------------------------------------------------
# change 10-11-2011 predict on spade.dt.pred if backtrans >= 2
#-----------------------------------------------------------------------
#  	spade.dt.pred$food.fit <- predict(res.mfp,newdata=spade.dt.pred)
		f.ask.return(automatic.ok)
		if (first.step) {
			if (verbose){
				f.catSink(
					txt = "\n\n==== Fractional Polynomial model results intake amounts ===\n",
					object2print = summary(res.mfp), close = FALSE, width = 100)
				f.catSink("===========================================================\n")
			}
			
			if (length(grep ("age", x.var.name)) == 0)
				.Last_spade <- c(.Last_spade,list(spt ="=======================",
						dt.name.ia = "dt.data", model.mfp.ia = summary(res.mfp),
						mfp.formula.ia = res.mfp$formula,
						mfp.powers.ia = res.mfp$powers, mfp.coef.ia=res.mfp$coef,
						mfp.scale.ia=res.mfp$scale,	lambda.orig = lambda.orig,
						lambda = lambda, res.BC=res.BC, lambda.last = lambda, lambda2 = -999,
						id.outliers = NULL, resid.mfp = dt.spade.resid))
			else
				.Last_spade <- c(.Last_spade,list(spt ="=======================",
						dt.name.ia = "dt.data", model.mfp.ia = summary(res.mfp),
						mfp.formula.ia = res.mfp$formula,
						mfp.powers.ia = res.mfp$powers, mfp.coef.ia=res.mfp$fit$coef,
						mfp.scale.ia=res.mfp$scale, lambda.orig = lambda.orig,
						lambda = lambda, res.BC=res.BC, lambda.last = lambda, lambda2 = -999,
						id.outliers = NULL, resid.mfp = dt.spade.resid))
		} else
			.Last_spade$lambda.last <- lambda
		assign(".Last_spade", .Last_spade, pos = 1)
#---------------------------------------------
# Start modelling the amounts in dt.data
#---------------------------------------------
		frml.ia.ch <- as.character(res.mfp$formula)
		frml.ia.lme <- paste(frml.ia.ch[2],frml.ia.ch[1],frml.ia.ch[3],
			"+ (1|id)")
		if (!is.null(weights.name))
			dt.lme.ia <- lmer(as.formula(frml.ia.lme), data = spade.dt.ia,
				weights = spade.dt.ia[,weights.name])
		else
			dt.lme.ia <- lmer(as.formula(frml.ia.lme), data = spade.dt.ia)
		model.res.ia <- list (frml.ia.lme = frml.ia.lme,
			fit.mfp = summary(res.mfp,cor = FALSE), 
			fit.variances=summary(dt.lme.ia))
#
# Print the mixed effect model results for the amounts
#
		
		f.catSink("\nModel results for the intake amounts\n", 
			object2print = summary(dt.lme.ia), where2print = wh2pr, width = 120)
		if (!is.null(.Last_spade$weights.name.orig)) 
			if (length(unique(dt.data[,weights.name])) > 1) {
				f.catSink(paste0("\nf.spade: Attention weights present:\n",
						"         the standard errors above are not valid\n"),
					where2print = wh2pr)
			}
		
		
		# Changes for R-3.0.2 dt.lme.ia@fixef into fixef(dt.lme.ia)
		fixed <- fixef(dt.lme.ia)
		dims.N <- dt.lme.ia@devcomp$dims["n"]
		var.inner.ia <- attr(VarCorr(dt.lme.ia),"sc")^2
		var.between.ia <- c(VarCorr(dt.lme.ia)$id)
		if (var.between.ia < STOP_bpVAR){
			if (!bootstrap.ok)
				warning ("f.spade: the between person variance < 1E-4 ")
			else 
				stop("between person variance too low, have another try")
		}
#------------------------------------------------------------------------
# Save the help model results for the intake amounts  at the first step
#------------------------------------------------------------------------
		if (first.step) {
			if (backtrans.nr >= 2) {
				if (frml.if != "no.if"){
# get fitted intake amounts (fixed effects) in case 2-part model
					food.fit <- predict(res.mfp, newdata = spade.dt.pred)
					psample <- cbind(psample,food.fit)
					fitted.nu.ia <- tapply(psample$food.fit, psample$age, mean)
					psample$spade.times <- f.spade.times (psample, n.ppa, weights.name,
						dt.pop, min.age, max.age,	sex.label)
#--------------------------------------------------------------
# Note
# a) pseudo samples are only possible with weights
#    and the weights should be the same for the amounts as the
#    frequency part in case of frml.if != "no.if"
# b) if  frml.if != "no.if" predict amounts on psample which
#    contains spade.dt.if and also mu, sigma alpha and beta
#--------------------------------------------------------------
				}	else {
					food.fit <- predict(res.mfp, newdata = spade.dt.pred)
# get fitted intake amounts (fixed effects) in case 1-part model
#					print(summary(res.mfp))
#					print(summary(dt.lme.ia))
#          food.fit <- predict(res.mfp)[unique.list]
#          food.fit <- fitted(dt.lme.ia)[unique.list]
					psample <- data.frame(
						id          = as.numeric(as.character(spade.dt.pred$id)),
						age         = spade.dt.pred$age, 
						spade.times = f.spade.times (spade.dt.pred, n.ppa, weights.name, 
							dt.pop, min.age, max.age, sex.label),
						food.fit = food.fit
					)
					fitted.nu.ia <- tapply(psample$food.fit, psample$age, mean)
				}
				if (backtrans.nr == 4) {
					if (frml.if != "no.if")
						if (fun.name == "spade.multiple")
							.Last_spade$res.BB <- 
								f.summary.gamlss(res.BB,type = "qr", robust = TRUE, verbose = FALSE)
						else
							.Last_spade$res.BB <- 
								f.summary.gamlss(res.BB,type = "qr", robust = TRUE, verbose = verbose)
					.Last_spade$model.res.ia <- model.res.ia
					assign(".Last_spade",.Last_spade, pos = 1)
					##				assign("tmp",dt.lme.ia,pos=1)
					if (length(grep("mfp",class(dt.lme.ia)))>0 &
						length(grep("lme4",class(dt.lme.ia)))==0)
						dims.N2 <- dt.lme.ia$df.residual
					else if (length(grep("lm",class(dt.lme.ia)))>0& 
						sum(names(dt.lme.ia)=="df.residual")>0)
						dims.N2 <- dt.lme.ia$df.residual
					else
						dims.N2 <- dt.lme.ia@devcomp$dims["n"]
					.Last_spade <- c(get(".Last_spade", pos = 1),list(lmer.ia.formula =
								as.formula(frml.ia.lme),dt.method=dt.method, 
							pseudo.sample=psample, n.indiv.ia=dims.N,lmer.ia.fixef=fixed, 
							dims.N=dims.N2, fitted.nu.ia = fitted.nu.ia, var.inner.ia = 
								var.inner.ia,	var.between.ia = var.between.ia))
					if (frml.if == "no.if")
						names (.Last_spade$pseudo.sample) <- c("id","age","spade.times",
							"food.fit")
					assign(model.name, .Last_spade, pos = 1)              
#					assign(paste0(output.name, "_model"), .Last_spade, pos = 1)
					assign(".Last_spade", .Last_spade, pos = 1)
#new 9-9-2011
#------------------------------------------------------------------------------				
# Plot 5 qqplot and histogram of model-residuals
#------------------------------------------------------------------------------				
					if (plot.dev[1] > 0)
						for (dev.ii in plot.dev) {
							f.dev.on(dev.ii, spade.output.path, output.name)
							qqnorm(spade.resid, main=paste("QQ-normal: residuals of model\n",
									"intake.trans ~", frml.ia.char[3],sex.age.line, "   for   ",
									y.var.name, 		" in ",txt.dt.name),cex.main=0.85)
							qqline(spade.resid)
							f.dev.on(dev.ii, spade.output.path, output.name)
							res.dens <-	density(spade.resid, adj = 0.75)
							res.hist <- hist(spade.resid, plot = FALSE)
							MASS::truehist(spade.resid, 
								ymax  =max(c(res.dens$y, res.hist$density)) + 0.05,
								main = paste("Histogram: residuals of model\n",	"intake.trans ~",
									frml.ia.char[3], sex.age.line, "   for   ", y.var.name, "   in   ",
									txt.dt.name), xlab = "residuals", cex.main = 0.90, col = clrs$truehist)
							lines(res.dens, col = clrs$black, lwd = 1)
						}
					if (fun.name != "spade3")
						if (plot.dev==4) graphics.off()
					return(invisible())
				}
				fitted.nu.ia <- NULL
			} else {
#-------------------------------------------------------------------
# backtrans.nr == 1 now
# no-covariables only age, so no psample but fitted.nu.ia
# Attention, when age = 0 there is also a shift. This shift, 
# together with shape should be taken into account when predicting
#-------------------------------------------------------------------
				fitted.nu.ia <- f.mfp.predict(mfp.model = .Last_spade,
					newdata = data.frame(age = yrs2predict),
					other.coef = fixef(dt.lme.ia),	type = "tia") 
				psample <- NULL
			}
			# 20210215 if statement removed because both part were equal!!
			xx.dims.N <- dt.lme.ia@devcomp$dims["n"]
			.Last_spade <- c(get(".Last_spade",pos=1),list(lmer.ia.formula =
						as.formula(frml.ia.lme),dt.method=dt.method, pseudo.sample=psample,
					n.indiv.ia = dims.N, lmer.ia.fixef = fixed, dims.N = xx.dims.N,
					fitted.nu.ia = fitted.nu.ia,
					var.inner.ia = var.inner.ia, var.between.ia = var.between.ia,
					summary.model.ia = model.res.ia))
			
			first.step <- FALSE
			assign(".Last_spade", .Last_spade, pos = 1)
			if (outlier.ok)
				f.catSink("f.spade: start outlier detection\n", where2print = wh2pr)
#----------------------------------------------------------------------
# f.spade.bootstrap generates bootstrap.ok = TRUE
#----------------------------------------------------------------------
			if (outlier.ok)
				f.catSink("f.spade: start outlier detection\n", where2print = wh2pr)
			
		} # End first step
#----------------------------------------------			
# Start with some diagnostics 
# - fit of fixed affects 
# - qqplot and histogram of residuals of lmer 
#----------------------------------------------
#------------------------------------------------------------------------------				
# Plot 5 qqplot and histogram of model-residuals
#------------------------------------------------------------------------------
		if (plot.dev[1]>0)
			for (dev.ii in plot.dev) {
				f.dev.on(dev.ii, spade.output.path, output.name)
				qqnorm(spade.resid, main = paste("QQ-normal: residuals of model\n",
						"intake.trans ~", frml.ia.char[3], sex.age.line, "   for   ",
						y.var.name, 		" in ",txt.dt.name), cex.main = 0.85)
				qqline(spade.resid)
				f.dev.on(dev.ii, spade.output.path, output.name)
				res.dens <-	density(spade.resid,adj=0.75)
				res.hist <- hist(spade.resid,plot = FALSE)
				MASS::truehist(spade.resid,ymax=max(c(res.dens$y,res.hist$density))+0.05,
					main=paste("Histogram: residuals of model\n",	"intake.trans ~",
						frml.ia.char[3],sex.age.line, "   for   ", y.var.name, "   in   ",
						txt.dt.name),xlab="residuals",cex.main=0.90,col=clrs$truehist)
				lines(res.dens,col=clrs$black,lwd=1)
			}
		f.ask.return(automatic.ok) 
#--------------------------------------------
# Start detecting outliers
# if not called by f.spade.bootstrap.
# This is checked by use of bootstrap.ok
#--------------------------------------------
		if (!exists("spade.dt.outliers", where = 1))
			spade.dt.outliers <- NULL
		if (outlier.ok & !bootstrap.ok){
			f.catSink("\n\n>>>>>     Start outlier detection     <<<<<\n")
			dt.data$resid <- spade.resid
			n.dt.start <- nrow(dt.data)
			# 20200527 since also one observation per person is allowed
			# only the outlier itself have to be removed and not the person (id)
			outliers.test <- TRUE 
			lst <- NULL
			while(outliers.test) {
				n.dt.data <- nrow(dt.data)
				G.abs <- abs(dt.data$resid - mean(dt.data$resid))/ sd(dt.data$resid)
				G.stat <- max(G.abs)
				if (G.stat > f.grubbs(n.dt.data, 0.05)) {
					lst <- G.stat == G.abs
					spade.dt.outliers <- rbind(spade.dt.outliers, dt.data[lst, ])
					dt.data <- dt.data[!lst, ]
					spade.dt.ia <<- spade.dt.ia <- spade.dt.ia[!lst,]
				}	else outliers.test <- FALSE
			}
			assign("spade.dt.outliers", unique(spade.dt.outliers), pos = 1)
#------------------------------------------------------
# End outlier detection / removing outliers
# New lambda
#------------------------------------------------------
			if (plot.dev[1] > 0) {
				for (dev.ii in plot.dev) {
					f.dev.on(dev.ii,spade.output.path,output.name)
					par(mfrow = c(1, 2), oma = c(0, 0, 2.5, 0))
					qqnorm(spade.resid, main = "residuals\nwith outliers")
					qqnorm(dt.data$resid, main = "residuals\nwith outliers removed")
					par(mfrow = c(1, 1))
					mtext(paste("QQ plot for model residuals ", y.var.name," in ",
							txt.dt.name,	sex.age.line), outer = TRUE, cex.main = 0.8)
					if (dev.ii== 2 || dev.ii == 3) dev.off(dev.cur())
					if (dev.ii == 1) f.ask.return(automatic.ok)
				}
			}
			min.resid <- min(dt.data$resid)
			if (min.resid < 0)
				dt.data$resid <- dt.data$resid - min.resid + 0.001
			if (is.null(lambda.orig))
				boxcox.res2 <- f.boxcox.lm(resid ~ 1, data = dt.data, alpha.ci = NULL,
					plotit = FALSE)
			else
				boxcox.res2 <- NULL
#--------------------------------------------------------
# Restart the analysis
#--------------------------------------------------------
			if (is.null(lst)) {
				iter.ok <- FALSE
			}
			if (is.null(spade.dt.outliers))
				rm(spade.dt.outliers, pos = 1)
		}	
		else
			iter.ok <- FALSE 
	} # End of while loop modelling intake amounts and removing outliers
	
	if (!bootstrap.ok && outlier.ok){
		f.catSink("\n\n===== OUTLIERS =====\n\n", obj = spade.dt.outliers, wh = 1)
		f.catSink("\n\n===== detected OUTLIERS =====\n", obj = spade.dt.outliers)
		f.catSink("===== detected OUTLIERS =====\n\n")
	}
	
	.Last_spade <- c(.Last_spade,list(dt.outliers=spade.dt.outliers, n.ppa=n.ppa))
	.Last_spade$txt.output.file <- paste0(spade.output.path,"/", SPADE.FOLDERS[2],
		"/", output.name, "_logbook.txt")
	assign(".Last_spade", .Last_spade, pos = 1)
	
	if (model.name != "boot.model") {
		assign(model.name, .Last_spade, pos = 1)
		save(list = model.name, file = paste0(spade.output.path,
				"/", SPADE.FOLDERS[4], "/", model.name,	".bin"))
		remove(list = model.name, pos = 1)
	} else 
		assign("boot.model", .Last_spade, pos = 1)
	f.catSink(paste("f.spade: Model saved in", model.name, "\n\n"), wh = wh2pr)
#=====================================================
# Presence of extra co-variables : backtransr.nr == 2!
#=====================================================
	if (backtrans.nr == 1) {
		f.catSink("f.spade: f.spade.backtrans started for back-transformation\n",
			wh = wh2pr)
# ------------------------------------------------
# Back-transformation only for age as co-variable
# ------------------------------------------------
		res <- f.spade.backtrans(.Last_spade, output.name= output.name, 
			yrs2predict = yrs2predict, dt.pop = spade.dt.pop,
			EAR.names=EAR.names,	AI.names = AI.names, UL.names = UL.names, 
			age.classes = age.classes,	plot.dev=plot.dev, colours.ok=colours.ok, 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, verbose = verbose, 
			eps.prob=eps.prob, eps.norm=eps.norm, weights.name = weights.name, 
			spade.output.path = spade.output.path,	automatic.ok = automatic.ok, 
			R.ok = R.ok, boot.dt.name = boot.dt.name, bootstrap.ok = bootstrap.ok)
		if (bootstrap.ok || !is.null(boot.dt.name))
			return(res)
	}	else if (backtrans.nr == 2 || backtrans.nr == 3) {
# ---------------------------------------------------
# Back-transformation for age and other co-variables
# by f.spade.pseudo.sampling and f.spade.backtrans2
# ---------------------------------------------------
		
		if (!bootstrap.ok & !subgroups.ok)
			f.catSink(txt = paste("f.spade: start f.spade.pseudo.sampling\nmodel.name =",
					model.name,"\n"))
#------------------------------------------------------------
# Note that the pseudo sampling is not in f.spade.backtrans2
# to allow us with f.spade3 to take also intermediate results
#------------------------------------------------------------
		
		HI.dens <- f.spade.pseudo.sampling (model.name, n.ppa = n.ppa, prb=prb,
			plot.dev = plot.dev, dgts = dgts, automatic.ok = automatic.ok,
			spade.output.path = spade.output.path, verbose = verbose, 
			colours.ok = colours.ok, bootstrap.ok = bootstrap.ok, 
			boot.dt.name = boot.dt.name)
		if (backtrans.nr == 2){
			if (!bootstrap.ok  & !subgroups.ok)
				f.catSink(paste("\n\nf.spade: f.spade.backtrans2 started for",
						"back-transformation\n"))
			res.boot <- f.spade.backtrans2(model.name, HI.dens, 
				output.name = output.name, fun.name = fun.name, age.classes = age.classes,
				EAR.names2 = EAR.names, AI.names2 = AI.names, UL.names2 = UL.names,	
				colours.ok = colours.ok, 
				dgts = dgts, dgts.distr = dgts.distr,	dgts.dri = dgts.dri, 
				spade.output.path = spade.output.path, plot.dev = plot.dev, R.ok = R.ok,	
				boot.dt.name = boot.dt.name,	bootstrap.ok = bootstrap.ok, verbose = verbose)
			if (bootstrap.ok || !is.null(boot.dt.name) )
				return(res.boot)
		}	else if (backtrans.nr == 3){
			if (!bootstrap.ok & fun.name != "spade3"){
				f.catSink(paste(
						"\n\n      within-individual variance  =",	
						signif (.Last_spade$var.inner.ia, dgts),
						"\n      between-individual variance =",
						signif (.Last_spade$var.between.ia, dgts),
						"\n      ratio var.inner/var.between for intake amounts =",signif (
							.Last_spade$var.inner.ia/.Last_spade$var.between.ia, dgts), 
						"\n"), wh = wh4compar)
				f.comparison.means(sample.stats = s.sts, HIdata = HI.dens, dt.pop = dt.pop,
					weights.name = weights.name.original, digits = dgts, wh = wh4compar)
#				f.catSink(paste("f.spade: exporting HI.pseudo for",txt.dt.name,"\n"))
		
				# New 20240326 spade.HI.AM and spade.mean.per.age.HI are saved in
    # .Last_spade for the scenario calculations
				if (save.last.spade.ok){
					.Last_spade[["spade.HI.AM"]] <- mean(HI.dens[, "HI"])
					.Last_spade[["spade.HI.AM.page"]] <- tapply(HI.dens$HI, HI.dens$age, mean)
					assign(".Last_spade", .Last_spade, pos = 1)	
				}
			}
			if (plot.dev == 4) graphics.off()
			return(HI.dens) 
		}
	} else {
		if (!bootstrap.ok & !subgroups.ok)
			f.catSink(paste("\n   f.spade: no direct back-transformation carried out  ",
					"\n\nf.spade:\n   Model is saved in", model.name, "\n"))
	}
	
	if (plot.dev == 4) graphics.off()
	if (backtrans.nr == 0 & bootstrap.ok)
		return(1) # needed in f.spade.bootstrap (old version)
	if ((!bootstrap.ok && is.null(boot.dt.name)) && !subgroups.ok){
		##	rm.exist(".Last_spade")
		## cat("\n\nCleaned up your working directory and ",
		##   "removed internal SPADE objects\n")
		if (fun.name != "spade4" & fun.name != "spade.multiple")
			rm.exist("LOGBOOK.flnm")
		
		## new on 20240116 possibility to save .Last_spade
		## last spade contains now also the residuals data frame to make the
		## qqplot and the residuals against age plot
		if (!save.last.spade.ok){
			rm.exist(".Last_spade")
		}
		rm.exist(c(".MESSAGE_FOLDERS", "info_list", "spade_INFO", ".spade.plot.nr",
				"SPADE.FOLDERS", "spade.dt.pop", "spade.dt.pred", 
				"spade.EAR.1",	"spade.EAR.2",	"spade.AI", "spade.UL.1", "spade.UL.2", 
				"spade.dt.outliers",	"DETAILS.flnm", ls(pat = output.name, pos = 1)))
	} else
		message("\n\n>>>> No objects are removed <<<<\n\n")
	
	return(invisible())
}