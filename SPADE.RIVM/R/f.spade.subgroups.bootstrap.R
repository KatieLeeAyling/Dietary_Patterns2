#' subgroups of the data and provides consistent output tables for the 
#' subgroups and the combined subgroups.
#' 
#' @param FUN basic SPADE functions that can be used: 
#'        \code{f.spade}, \code{f.spade3} or \code{f.spade4} (without quotes). 
#'        No default is given, so it is \emph{mandatory} to specify 
#'        this argument. Information on these functions and their 
#'        specific arguments can be found in the manual (\code{f.spade}
#'        see chapters 4 and 5; \code{f.spade3} see chapter 7, \code{f.spade4} 
#'        see chapter 8).
#'        The user has to define the function specific arguments by typing 
#'        the argument and its value. 
#'        This can be done everywhere in the function call and is represented 
#'        by the three dots, the last argument of \code{f.spade.subgroups}. 
#' @param ... dot dot dot, for the different arguments of \code{f.spade}, 
#'        \code{f.spade3} and \code{f.spade4}
#' @param data a SPADE data frame, with three mandatory columns 
#'        \code{id}, \code{sex} and \code{age} 
#'        (manual, section 3.1). \bold{the name of this data
#'        object may not contain dots but underscores are allowed to 
#'        provide consistent SAS output file names.}
#' @param min.age an integer, indicating the minimum age in the analysis,
#'        see chapter 4.1 for more detailed information of the arguments of
#'        \code{f.spade}.
#' @param max.age an integer, indicating the maximum age in the analysis
#' @param sex.label a string indicating which part of the data to use.
#'        Allowed is only "both", and internally this is checked and corrected
#' @param groups.frml formula which describes the factor(s) for the subgroups,
#'        to be analysed, e.g. \code{groups.frml ~ sex} or 
#'        \code{groups.frml ~ sex + SES}. 
#'        More explanation in Details section below
#' @param seed integer to set the initial seed of the .Random.seed in order
#'        to get the same results of an earlier run.
#' @param lambda numeric indicating the Box-Cox transformation parameter.
#'        The default is NULL which means that lambda will be estimated 
#'        automatically. 
#' @param weights.name a string with the name of the data column which 
#'        contains the normalized survey weights; default NULL, 
#'        no weighting in the analysis (section 4.3.2 of the manual).
#'        \strong{The actual version of \code{f.spade.subgroups} assumes that 
#'        there are survey weights and that they include age. See chapter 5
#'        of the manual of \code{f.spade.subgroups}}.
#' @param dt.pop data frame with population data
#' @param n.ppa an integer, indicating the number of pseudo persons to be 
#'        generated per individual in the data to construct a sample
#'        representative for the population. Default \code{n.ppa = 100}.
#' @param stratum.name = "age"
#' @param boot.alpha real, confidence level for the confidence intervals
#' @param n.boot integer, number of bootstrap replicates
#' @param boot.alpha real, confidence level for the confidence intervals
#' @param n.sgbs.fac an integer which is a multiplying factor for n.boot.
#'        Default n.sgbs.fac = 3. 
#'        The total number of bootstrap weights that are made in data.bs is
#'        n.sgbs.fac * n.boot, in order to have enough bootstrap samples
#'        to obtain n.boot results.
#' @param spade.output.path string, indicating the path for the SPADE output,
#'        i.e. txt and pdf files (see manual \code{f.spade.subgroups}, 
#'        section 3)
#' @param output.name string indicating the first part of the ouput name
#'        default = NULL, which generates automatically the output names
#' @param	age.classes list of (named) age classes with age class definition
#'        \code{c(t1,t2,t3,t4)} means three classes \emph{(t1, t2]}, 
#'        \emph{(t2, t3]} and \emph{(t3, t4]}
#'        -- even if the age classes are larger than the data, the age classes
#'        -- are reported as defined by the user (new 2018-04-11)
#'        (see section 4.3.1 for the use of one age class in the basic SPADE
#'        functions).
#' @param prb the probabilities for which the percentiles of the usual intake 
#'        distribution should be reported 
#'        default \code{prb = c(1, 2, 2.5, 3,...97, 97.5, 98,99)/100}.
#' @param EAR.men a list of data frames with the EAR for men, 
#'        see section 4.3.3 of the manual for the requirements
#' @param AI.men a list of data frames with the AI for men, 
#'        see section 4.3.3 of the manual for the requirements
#' @param UL.men a list of data frames with the UL for men, 
#'        see section 4.3.3 of the manual for the requirements
#' @param EAR.women a list of data frames with the EAR for women, 
#'        see section 4.3.3 of the manual for the requirements
#' @param AI.women a list of data frames with the AI for women, 
#'        see section 4.3.3 of the manual for the requirements
#' @param UL.women a list of data frames with the UL for women, 
#'        see section 4.3.3 of the manual for the requirements
#' @param dgts integer indicating the number of digits in the model outcomes
#'        default dgts = 3 (see also section 4.3.5 of the manual)
#' @param dgts.distr integer, (default = 0) digits in percentiles
#'        (see also section 4.3.5 of the manual)
#' @param dgts.dri integer, (default = 1) digits in percentages
#'        (see also section 4.3.5 of the manual)
#' @param verbose boolean indicating if output should be printed,
#'        \code{verbose = TRUE} or not \code{verbose = FALSE}
#' @param plot.dev integer, default \code{plot.dev = 4}, save all plots in pdf
#'        (see also section 4.3.6 of the manual)
#' @param boot3.ok boolean as \code{bootstrap.ok} used in \code{f.spade3}
#' 
#' @details 
#' \code{f.spade.subgroups} runs \code{f.spade} or \code{f.spade3} or
#' \code{f.spade4} for user defined subgroups of the data and provides 
#' consistent output tables for each subgroup or combination of subgroups, 
#' i.e. gives table for \code{men}, \code{women} and \code{both} men and women.
#' \code{f.spade.subgroups} is a wrapper around the SPADE.RIVM functions 
#' \code{f.spade}, \code{f.spade3}, \code{f.spade4}.
#' \code{f.spade.subgroups} applies the function given by argument \code{FUN} 
#' to a data set only when \code{groups.frml} 
#' (e.g. \code{groups.frml = sex + user_alcohol}) is defined and
#' then runs \code{FUN} on \code{men} / \code{women} / 
#' \code{men&levels of other factor} / \code{women&levels of other factor}. 
#' The produced tables are written to different sheets in
#' one Excel output file (see manual of \code{f.spade.subgroups}, section 3.3).
#' 
#' \code{f.spade.subgroups} allows various types of age classes and for each age 
#' class a corresponging Excel file is made
#' \code{age.classes = list (GR = c(6,12,18,30,50,69), ch_ad = c(6,18,69))}
#' 
#' \code{f.spade.subgroups} allows various \emph{dri} definitions by defining lists. 
#' Note that these list should have corresponding dri- definitions for men and
#' women (see manual of \code{f.spade.subgroups}, chapter 4)
#' 
#' @return this function makes in SPADE.OUTPUT.PATH 5 subdirectories, 
#'
#' \describe{
#'   \item{1_plots}{the diagnostic plots for each \code{f.spade} model}
#'   \item{2_logbooks}{For Logbook and model txt files}
#'   \item{3_excel_tables}{Excel tables for each type of age classes}
#'   \item{4_csv_tables}{For csv files}
#'   \item{5_r_binaries}{For Rds files, experts only!}
#' }
#'
#' @examples 
#' set.seed(20180226)
#' f.spade.subgroups.bootstrap ( FUN = f.spade,
#' 	frml.ia = folate ~ fp(age),
#' 	frml.if = "no.if", 
#' 	data = DNFCS,
#' 	min.age = 7,
#' 	max.age = 69,
#' 	sex.label = "both",
#' 	weights.name = "w_demoseas_comb_nas",
#'  seed = 20180226,
#' 	age.classes = list( 
#' 		VCP   = c(6, 9, 12, 18, 30, 50, 69), 
#' 		ch_ad = c(6, 18, 69),
#' 		EFSA  = c(6, 10, 14, 19, 30, 40, 50, 60, 69)),
#' 	n.ppa = 100,
#'  n.boot = 10, # to make a short try-out
#' 	groups.frml = ~ sex
#' )
#' @export 

f.spade.subgroups.bootstrap <-
	function (FUN, ..., data, min.age , max.age, sex.label = "both", 
		groups.frml = NULL, seed = NULL, lambda = NULL, weights.name = NULL,  
		dt.pop = NULL, n.ppa = 100, stratum.name = "age", boot.alpha = 0.05, 
		n.boot = 200,	n.sgbs.fac = 3, 
		spade.output.path = SPADE.OUTPUT.PATH, output.name = NULL,	
		age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, EAR.men = NULL, 
		AI.men = NULL, UL.men = NULL, EAR.women = NULL, AI.women = NULL, 
		UL.women = NULL, dgts = 3, dgts.distr = 4, dgts.dri = 1, verbose = TRUE, 
		plot.dev = 4, boot3.ok = FALSE)
{
#-----------------------------------------------------------------------------
# f.spade.subgroups.bootstrap
# ============================
#
# Part 1 : prepare data.frame data.bs with columns
#          id/age/sex/subgroup.var/yvar/weights/wbs-1/wbs-2/.../wbs-n.boot
#          save for original model run (first one) all output
# Part 2 : run (parallized?) the bootstrap for loop with 1+n.boot analyses
# Part 3 : Make and save two data sets
#          *_sex_boot.rds list of 2*(1+n.boot) data frames age-hi-sex
#          *_sex&subgroup.var_boot.rds list of 2*nlvls*(1+n.boot) data frames
# Part 4 : Calculate the desired confidence intervals with sd's and assumption
#          of normally distributed bootstrap estimates
#------------------------------------------------------------------------------
	# memory.limit(100000)
	#=============================================================================
	# Part 1 : Checks and prepare minimum data in R-object data.bs
	#=============================================================================
	
	tables2report = c("original", "LB", "UB") # fixed, only these sheets
	
	original.weights.name <- weights.name
	
	if (!is.null(dt.pop)){
		# Since SPADE assumes that the weights should include age, dt.pop can
		# only be used if there are no survey.weights
		if (!is.null(original.weights.name) & 
			length(unique(data[, weights.name])) > 1){
			stop("f.spade.subgroups can either be used with survey weights\n",
				"or with population data, but not with both")
		} else {
			dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
		}
	} else {
		dt.pop.name <- "no population data used"			
	}
	
	if (verbose)
		wh2pr <- 1:3
	else 
		wh2pr <- 3
	
	fun.name <- deparse(substitute(FUN))
	if (substring(fun.name, 1, 2) == "f.")
		fun.name <- substring(fun.name, 3)
	param_list <- list(...)
	
	if (sex.label != "both") {
		sex.label <- "both"
	}
	
	group.names <- all.vars(groups.frml) 
	if (is.null(groups.frml))
		stop("f.spade.subgroups\n  define argument groups.frml or use f.spade")
	if (length(grep("sex", group.names)) == 0)
		stop("Formula for groups.frml = ~ sex  or groups.frml = ~ sex + subgroup")
	else
		group.names <- c("sex", group.names[group.names != "sex"])
	n.groups <- length(group.names)
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	spade.output.path <- f.set.paths(spade.output.path = spade.output.path,	
		csv = NULL, ia.method = NULL)
	
	f.set.seed(seed = seed, verbose = FALSE)
	
	if (is.character(data)) {
		dt.spade.name <- data
		dt.spade <- get(data,pos=1) }
	else {
		dt.spade.name <- as.character(substitute(eval(data)))[2]
		dt.spade <- data
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt.spade), ")")
	
	if (f.is.tibble(dt.spade))
		data <- as.data.frame(dt.spade)
	
	if (is.null(weights.name)){
		dt.spade$spade.weights <- rep(1,nrow(dt.spade))
		weights.name <- "spade.weights"
	} else {
		dt.spade$spade.weights <- dt.spade[, weights.name]
	}
	weights.name <- "spade.weights"
	
#	param_list <- f_check_arguments (fun.name, param_list)
	if (fun.name == "spade"){
		if (length(grep("frml.ia", names(param_list))) > 0)
			y.var.name <- all.vars(param_list$frml.ia)[1]
		else
			stop("Check if \"frml.ia\" and/or \"frlm.if\" are explicitely given in",
				" function call")
	}
	if (fun.name == "spade3"){
		if (length(grep("frml.ia.su", names(param_list))) > 0)
			y.var.name <- all.vars(param_list$frml.ia.su)[1]
		else
			stop("Check if \"frml.ia.su\" and/or \"frlm.if.su\" are explicitely given",
				" in function call")
	}
	# make from dots in the name immediately underscores
	if (fun.name == "spade4")
		y.var.name <- param_list$compound.name	
	
#-----------------------------------------------------------------------------
# Test on dots in fun.name / dt.spade.name / y.var.name / output.name / group.names
# and stop if a dot is found. This guarantees that the output names are SAS
# compatible
#-----------------------------------------------------------------------------
	f.check.dot.in.name <- function (txt, what.name){
		if (!is.null(txt))
			if (regexpr("\\.", txt) > 0){
				cat(what.name, " = ", txt, " contains still a dot. This is not allowed\n")
				stop()
			} else {
				return(invisible())
			}	else
			return(invisible())
	}
	
	f.check.dot.in.name(fun.name, "fun.name")
	f.check.dot.in.name(dt.spade.name, "dt.spade.name")
	
	if (fun.name == "spade")
		f.check.dot.in.name(y.var.name, "y.var.name")
	
	if (fun.name == "spade3"){
		param.nms <- names(param_list)
		f.check.dot.in.name(y.var.name, "y.var.name user/non-user part")
		if (match ("frml.ia.supp", param.nms, nomatch = 0) > 0)
			f.check.dot.in.name(all.vars(param_list$frml.ia.supp)[1], 
				"y.var.name suppl part")
		f.check.dot.in.name(param_list$supp.user.name, "supp.user.name")
	}
	
	if (fun.name == "spade4"){
		param.nms <- names(param_list)
		f.check.dot.in.name(y.var.name, "compound.name")
		if (match ("frml.ia.multi", param.nms, nomatch = 0) > 0)
			for ( ii in 1:length(param_list$frml.ia.multi))
				f.check.dot.in.name(all.vars(param_list$frml.ia.multi[[ii]])[1],
					"y.var.name multi part")
		if (match ("frml.ia.non", param.nms, nomatch = 0) > 0)
			f.check.dot.in.name(all.vars(param_list$frml.ia.non)[1],   
				"y.var.name non-user part")
		if (match ("frml.ia.supp", param.nms, nomatch = 0) > 0)
			f.check.dot.in.name(all.vars(param_list$frml.ia.supp)[1], 
				"y.var.name suppl part")
	}
	# new 20221212 This check gives the right error if compound.name is omitted
	frml_list <- f_check_arguments(fun.name, 
		list(unlist(param_list), groups.frml = groups.frml))
	
	user.output.name <- output.name # Needed for Excel file name
	output.name <- f.sg.set.output.name(fun.name = fun.name, 
		dt.name = dt.spade.name, y.var.name = y.var.name, output.name = output.name, 
		group.names = group.names,		bootstrap.ok = TRUE)	
#
# remove corresponding files from an earlier analysis
#
	f.sg.remove.results(spade.output.path = spade.output.path, output.name = 
			output.name, group.names = group.names, sg.folders = SPADE.FOLDERS, 
		bootstrap.ok = bootstrap.ok)	
	
	if (length(group.names) == 1)
		NM <- output.name
	else
		NM <- paste0(output.name, paste(group.names, collapse = "&"))
	assign("LOGBOOK.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
			NM, "_logbook.txt"), pos = 1)
	
	DETAILS.flnm <- paste0(spade.output.path, "/",
		SPADE.FOLDERS[2], "/", NM, "_details.txt")
	assign("DETAILS.flnm", DETAILS.flnm, pos = 1)
	
	SPADE.version <- packageVersion("SPADE.RIVM")
	SPADE.date <-  packageDate("SPADE.RIVM")
	f.catSink(paste0(
			"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
			"\nData used          : ", dt.spade.name, "  (version ", comment(data), 
			")\n"),	append = FALSE, where2print = wh2pr)
	
	f.catSink("\nStart f.spade.subgroups.bootstrap", wh = wh2pr) 
	
	extra.yvars <- NULL
	
	if (fun.name == "spade4"){
		param_nms <- names(param_list)
		if (match("frml.ia.multi", param_nms, nomatch = 0) > 0)
		{ 
			n.multi <- length(param_list$frml.ia.multi)
			for (ii in 1:n.multi)
				extra.yvars <- c(extra.yvars, all.vars(param_list$frml.ia.multi[[ii]]))
		}
		if (match("frml.if.multi", param_nms, nomatch = 0) > 0)
		{ 
			n.multi <- length(param_list$frml.if.multi)
			par.list <- list()
			for (ii in 1:n.multi)
				par.list[[ii]] <- all.vars(param_list$frml.if.multi[[ii]])
			extra.yvars <- c(extra.yvars, unlist(par.list, use.names = FALSE))
		}
		# Attention take also neveruser.name into account
		if (match("frml.ia.never", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.ia.never),
				param_list$neveruser.name)
		if (match("frml.if.never", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.if.never))
		# Attention take also neveruser.name into account
		if (match("frml.ia.supp", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.ia.sup),
				param_list$supp.user.name)
		if (match("frml.if.supp", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.if.sup))
	}
	
	if (fun.name == "spade3"){
		param_nms <- names(param_list)
		if (match("frml.ia.supp", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.ia.sup),
				param_list$supp.user.name)
		if (match("frml.if.supp", param_nms, nomatch = 0) > 0)
			extra.yvars <- c(extra.yvars, all.vars(param_list$frml.if.sup))
		extra.yvars <- c(extra.yvars, param_list$supp.user.name)
	}
	
	extra.var.nms <- unique(c(group.names, extra.yvars))
	if ( match("cs1", extra.var.nms, 0) > 0 )
		extra.var.nms <- extra.var.nms[ -match("cs1", extra.var.nms) ]
	if (fun.name != "spade4"){
		data.bs <- dt.spade[ , 
			unique(c("id", "age", y.var.name, extra.var.nms,	weights.name)) ]
	} else {
		# f.spade4
		extra.var.nms <- extra.var.nms[extra.var.nms != "~"]
		if (!is.na(match(y.var.name, names(dt.spade))))
			data.bs <- dt.spade[, unique(	c("id", "age", "sex", y.var.name, 
						extra.var.nms,	weights.name))]
		else
			data.bs <- dt.spade[, unique(	c("id", "age", "sex", extra.var.nms,	
						weights.name))]
	}	
	
	if (is.null(age.classes))
		age.classes <- list (ALL_ages = (min.age - 1) : max.age)
	if (!is.list (age.classes))
		stop("f.spade.subgroups: age.classes should be a list")
	
	if (stratum.name == "age"){
		group.names <- all.vars(groups.frml)
		if (length(group.names) == 1)
			data.bs$newStratum <- interaction(factor(data.bs$sex), factor(data.bs$age))
		else 
			data.bs$newStratum <- interaction(factor(data.bs[, group.names[1]]),
				factor(data.bs[, group.names[2]]), factor(data.bs$age))
	} else 
		data.bs$newStratum <- data.bs[, stratum.name]
# order data.bs
	data.bs <-	data.bs [ order(data.bs$newStratum), ]
	assign("data.bs", data.bs , pos = 1)
	
	#=============================================================================
	# Part 2 : bootstrap while-loop with the try function
	#          the bootstrap is similar to f.spade.bootstrap
	#=============================================================================
	n.class <- length(age.classes)
	counter_convergence <- 0
	ii <- 0
#===============================================================================
#                                                                 *name_counter*
#                                                                           ****
# AC.list is a list of bootstrap.array.lists for each set of age classes    *kk*
#    bootstrap.array.list is a list of bootstrap.arrays for each group      *jj*
#                            i.e. for Total/Men/Women/etcetera
#       bootstrap.array is array of 1+n.boot output tables *counter_convergence*
# ii is bootstrap.sample counter, but counter_convergence counts where a new
#         output.table should be added in bootstrap.array
#         in other words is always convergence menas ii == counter_convergence
#         if (ii > counter_convergence) this means sometimes NO comvergence
#===============================================================================
	sheet.INFO <- list()
	AC.list <- list() 
	
	while	( ii <= n.sgbs.fac * n.boot  &  counter_convergence <= n.boot){		
		if (ii == 0){
			bs.ok <- FALSE # needed for the first HI's
			out.name <- output.name 
			boot.dt.spade.name = "data.bs"
			bs.plot.dev = 4
			bs.verbose <- TRUE
			assign(".spadeBOOT.Random.seed" , .Random.seed, pos = 1)
		} else {
			if (ii >= 1)
				.Random.seed <- get(".spadeBOOT.Random.seed", pos = 1)
			dt_boot <- f.spade.sampling (data.bs,	stratum.name = "newStratum",	
				data.ordered = FALSE)
			# Save the .Random.seed to continue with seed chain for next boot sample
			# (next line was missing in SPADE.RIVM 4.1.15 in RGV analyses )
			assign(".spadeBOOT.Random.seed", .Random.seed, pos = 1)
			assign("dt_boot", dt_boot, pos = 1)		
			boot.dt.spade.name = "dt_boot"
			bs.ok <- TRUE
			out.name <- output.name
			bs.plot.dev = 0
			bs.verbose <- FALSE
		}
		f.catSink(paste0(
				"\nBootstrap step ", counter_convergence, " with cycle ", ii), wh = wh2pr)
		
		res <- try( 
			do.call(
				f.spade.subgroups,	args = c(param_list, list(FUN = paste0("f.", fun.name), 
						data         = boot.dt.spade.name, 
						min.age      = min.age,	
						max.age      = max.age, 
						sex.label    = sex.label, 
						weights.name = weights.name, 
						dt.pop       = dt.pop,
						age.classes  = age.classes, 
						prb          = prb, 
						seed         = seed,
						EAR.men      = EAR.men, 
						EAR.women    = EAR.women,	
						AI.men       = AI.men, 
						AI.women     = AI.women, 
						UL.men       = UL.men,	
						UL.women     = UL.women, 
						n.ppa        = n.ppa, 
						dgts.distr   = dgts.distr,	
						bootstrap.ok = bs.ok, 
						plot.dev     = bs.plot.dev, 
						verbose      = bs.verbose, 
						groups.frml  = groups.frml, 
						output.name  = out.name,
						boot.dt.name = boot.dt.spade.name,
						spade.output.path = spade.output.path
					)
				)
			) , silent = TRUE
		) 

		#=====================================================================
		# structure of res for age.classes called AC and BD
		# res[["AC"]] and res[["BD"]] are two lists with names
		#   names(res[["AC"]]) : 
		# age.class.name / INFO.df / n.tables / sheet.names / table.list
		# where table.list is res[[kk]][["table.list"]] with list of tables
		#=====================================================================
		
		if (!inherits(res, "try-error"))
			if(!is.null(res)){
				# Attention, since workbook is prepared to write to Excel 
				# all columns are characters and no numbers. First one, with classes
				# First column, with class description should remain character
				counter_convergence <- counter_convergence + 1
				n.tables <- res[[1]]$n.tables
				
				for (kk in 1:n.class){
					if (ii == 0){ 
						# make bootstrap structure and write results
						# for one or more sets of age classes
						
						tmp.INFO <- res[[kk]]$INFO.df # data frame with names
						fie <- strsplit(x = tmp.INFO[, "SPADE.function"], split = " / ")[[1]]
						tmp.INFO[, "SPADE.function"] <- paste0(fie[1], ".bootstrap / ", fie[2])
						tmp.INFO["bootstrap"] <- paste("bootstrap with" , n.boot, "replicates")
						tmp.INFO[, "data_set"] <- paste0(dt.spade.name, "    ", data.comment)
						n.tmp <- length(tmp.INFO)
						sheet.INFO[[kk]] <- tmp.INFO[c(1:5, n.tmp, 6:(n.tmp - 1))]
						
						sheet.INFO[[kk]]["survey.weights"] <- original.weights.name
						
						dri.info <- f.sg.dri.report(sheet.INFO[[kk]])
						sheet.INFO[[kk]] <- dri.info[[1]]
						DRI.dataframe <- dri.info[[2]]
						
						if (kk == n.class)
							names(sheet.INFO) <- names(age.classes)
						
						tmp.table <- res[[kk]]$table.list[[1]]
						dm2.names <- dimnames(tmp.table)
						
						boot.array <- array(0, dim = c(dim(tmp.table), (n.boot+1))) # one array
						dimnames(boot.array) <- list(dm2.names[[1]], dm2.names[[2]],
							c(spade_INFO$survey.weights, paste0("bw_", 1 : n.boot)))
						
						boot.array.list <- vector(mode = 'list', length = res[[kk]][["n.tables"]])
						names(boot.array.list) <- res[[kk]][["sheet.names"]]
						
						for (jj in 1:n.tables){
							boot.array.list[[jj]] <- boot.array # definition, first time call
							boot.array.list[[jj]][, , counter_convergence] <- 
								unlist(res[[kk]][["table.list"]][[jj]])
						}
						# AC.list is constructed and filled with first (original) results
						AC.list[[kk]] <- boot.array.list # Here AC.list is constructed and filled
					} else { # ii > 0 write result in bootstrap structure
						for (jj in 1:n.tables){
							AC.list[[kk]][[jj]][, , counter_convergence] <- 
								unlist(res[[kk]]$table.list[[jj]])	
						}
					}
				}
			} else if (ii == 0){ # no convergence with this bootstrap sample
				f.catSink(paste(
						"\n\nf.spade.subgroups.bootstrap:\n   convergence problems with the",
						"original model: \n"), wh = wh2pr)
				stop("f.spade.subgroups.bootstrap, please, read the above result.\n")
				ii <- Inf # and stop the bootsttrap immediately!
			}
		ii <- ii + 1
	}

	names(AC.list) <- names(age.classes)
	assign("AC.list", AC.list, pos = 1)
	
	f.catSink(paste0(
			"\n",
			"\n      n.boot = ", n.boot,
			"\n n.converged = ", counter_convergence-1, # first one is original data
			"\nsamples used = ", ii-1), wh = wh2pr)  # bootstrap samples, not orig. data
	
	if (counter_convergence < n.boot)
		f.catSink(paste("Number of converged bootstrap sample =", 
				counter_convergence-1, "which is smaller than n.boot =",
				n.boot, "\n"), wh = wh2pr)
	
	if (counter_convergence < 200)
		f.catSink(paste(
				"\n\nf.spade.subgroupsbootstrap with ", fun.name, ":",
				"\nNumber of convergences of bootstrap = ", counter_convergence - 1, 
				"\n   this is not enough for safe bootstrap intervals", 
				"\n   a minimum number of 200 is needed and sufficient.\n\n"), wh = wh2pr)
	
#=============================================================================
# Part 3 : Calculate the desired confidence intervals for each 'sheet' in
#          boot.array.list
#=============================================================================
	
	boot.res.list <- list()
	
	for (kk in 1:n.class){
		
		for (ii in 1:n.tables){
#			# age.classes of length 1 are not yet implemented
			if (dim(AC.list[[kk]][[1]])[1] == 1){
				message("Attention, due to a technical problem in R\n",
					"you need to define at least 2 age classes\n",
					"e.g. change one age class = c(0, 10) into two age classes = c(0, 5, 10)", 
					"and use only (0, 10] the first row.")
				stop("Only one age class is not yet implemented")
				}
			boot.res.list[[ii]] <- f.bootstrap.calc (AC.list[[kk]][[ii]], 
				tables2report =		tables2report,
				n.perc = 1 + length(prb), n.EAR = length(EAR.men), n.AI = length(AI.men),
				n.UL = length(UL.men), boot.alpha = boot.alpha)
		}
		names(boot.res.list) <- sheet.names <- res[[kk]][["sheet.names"]]
		
		# Assign array of orig+n.boot bootstrap tables
		array.name <- paste0(output.name, "_array")
		assign(array.name, AC.list, pos = 1 )
		save(list= array.name, file = paste0(spade.output.path, "/", SPADE.FOLDERS[4], 
				"/", array.name, ".bin"))
		rm.exist(array.name)
		
		# Assign list of {list of three tables: original, LB and UB tables}
		#        for each outcome level
		table.name <- paste0(output.name, "_table")
		assign(table.name, boot.res.list, pos = 1 )
		save(list = table.name, file = paste0(spade.output.path, "/", 
				SPADE.FOLDERS[4],	"/", table.name, ".bin"))
		rm.exist(table.name)
#=============================================================================
# Part 4: Start writing to Excel (With information from first run)
#=============================================================================
		sheet.tables2report <- gsub("_original", "", paste0("_", tables2report))
		wb.bootstrap <- createWorkbook()
		addWorksheet(wb.bootstrap, sheet = "Info")		
		
		for (ii in 1:length(AC.list[[kk]])){
			for (jj in 1:length(tables2report)){
				sheet.name <- paste0(sheet.names[ii], sheet.tables2report[jj])
				addWorksheet(wb.bootstrap, sheet = sheet.name)
				writeData(wb.bootstrap, sheet.name, x = boot.res.list[[ii]][[jj]],
					colNames = TRUE, rowNames = TRUE)
			}
		}
		
		setColWidths(wb.bootstrap, sheet = "Info", 
			cols = c(1,2), widths = c(25,50))
		sheet.INFO[[kk]] <- cbind(sheet.INFO[[kk]], data.frame(End_time = date()))
		writeData(wb.bootstrap, sheet = "Info", x = t(sheet.INFO[[kk]]),	
			colNames = FALSE, rowNames = TRUE)	
		# Coloring the headers in sheet Info
		lst <- match(c("FUNCTION", "MODEL", "DATA", "REPORT", "OUTPUT"), 
			names(sheet.INFO[[kk]]), nomatch = -1)
		headerSt <- createStyle(fontColour = "#FFFF00", bgFill = "#003366")
		
		addStyle(wb.bootstrap, sheet = "Info", style = createStyle(wrapText = TRUE, 
				border = c("left", "top",	"right", "bottom"), borderColour = "#003366", 
				borderStyle = "thin", valign = "center", fgFill = "#FFFFFA"),
			rows = 1:(1 + ncol(sheet.INFO[[kk]])), cols = 1:2, gridExpand = TRUE, 
			stack = TRUE)		
		
		for (ii in lst)
			conditionalFormatting(wb.bootstrap, sheet = "Info", cols = 1:2, 
				rows = ii,	rule = "",		style = headerSt, type = "contains")
		
		# Set file name Excel including the name of the age class
		if (substring(output.name, nchar(output.name)) == "_") {
			output.name4age.class <- paste0(spade.output.path, SPADE.FOLDERS[3], "/",
				output.name, sheet.INFO[[kk]][, "name.age.class"], ".xlsx")
		} else { 
			output.name4age.class <-  paste0(spade.output.path, SPADE.FOLDERS[3], "/",
				output.name, "_", sheet.INFO[[kk]][, "name.age.class"], ".xlsx")
		} 
		
		f.catSink(paste("\nWrite output to Excel file:", output.name4age.class),
			wh = wh2pr)
		
		if (!is.null(DRI.dataframe)) {
			addWorksheet(wb.bootstrap, sheet = "Dietary Reference Intakes")
			writeData(wb.bootstrap, sheet = "Dietary Reference Intakes", 
				x = DRI.dataframe, colNames = TRUE, rowNames = FALSE)	
		}
		
		f.add.sessionInfo(wb.bootstrap)
		saveWorkbook(wb.bootstrap, file = output.name4age.class, overwrite = TRUE)	
		rm(wb.bootstrap)
	}
	f.catSink("\n", wh = wh2pr)
	
	if (TRUE)
		rm.exist(c("data.bs", "dt.user", "dt_boot", "dt.split.su", 
				"SP.AI.men", "SP.AI.women", "SP.EAR.men", "SP.EAR.women","SP.UL.men", 
				"SP.UL.women", "SPADE.FOLDERS", ".MESSAGE_FOLDERS", "AC.list[[kk]]", 
				ls(pat="_model", pos = 1), ls(pat="spade.dt", pos = 1), "DETAILS.flnm", 
				"LOGBOOK.flnm", "AC.list", "info_list", "spade_INFO"),	pos = 1)
	if (dev.cur() > 1)
		while (dev.cur() > 1)
			dev.off(dev.cur())
	
	return(invisible())
}
