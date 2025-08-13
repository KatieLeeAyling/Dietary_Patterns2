#' Runs \code{f.spade}, \code{f.spade3}, \code{f.spade4} for user defined 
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
#' @param weights.name a string with the name of the data column which 
#'        contains the normalized survey weights; default NULL, 
#'        no weighting in the analysis (section 4.3.2 of the manual).
#'        \strong{The actual version of \code{f.spade.subgroups} assumes that 
#'        there are survey weights and that they include age. See chapter 5
#'        of the manual of \code{f.spade.subgroups}}.
#' @param groups.frml formula which describes the factor(s) for the subgroups,
#'        to be analysed, e.g. \code{groups.frml ~ sex} or 
#'        \code{groups.frml ~ sex + SES}. 
#'        More explanation in Details section below
#' @param lambda numeric indicating the Box-Cox transformation parameter.
#'        The default is NULL which means that lambda will be estimated 
#'        automatically. 
#' @param prb the probabilities for which the percentiles of the usual intake 
#'        distribution should be reported 
#'        default \code{prb = c(1, 2, 2.5, 3,...97, 97.5, 98,99)/100}.
#' @param	age.classes list of (named) age classes with age class definition
#'        \code{c(t1,t2,t3,t4)} means three classes \emph{(t1, t2]}, 
#'        \emph{(t2, t3]} and \emph{(t3, t4]}
#'        -- even if the age classes are larger than the data, the age classes
#'        -- are reported as defined by the user (new 2018-04-11)
#'        (see section 4.3.1 for the use of one age class in the basic SPADE
#'        functions).
#' @param n.ppa an integer, indicating the number of pseudo persons to be 
#'        generated per individual in the data to construct a sample
#'        representative for the population. Default \code{n.ppa = 100}.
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
#' @param plot.dev integer, default \code{plot.dev = 4}, save all plots in pdf
#'        (see also section 4.3.6 of the manual)
#' @param output.name string indicating the first part of the ouput name
#'        default = NULL, which generates automatically the output names
#'        (see the manual of \code{f.spade.subgroups})
#' @param dgts integer indicating the number of digits in the model outcomes
#'        default dgts = 3 (see also section 4.3.5 of the manual)
#' @param dgts.distr integer, (default = 0) digits in percentiles
#'        (see also section 4.3.5 of the manual)
#' @param dgts.dri integer, (default = 1) digits in percentages
#'        (see also section 4.3.5 of the manual)
#' @param spade.output.path string, indicating the path for the SPADE output,
#'        i.e. txt and pdf files (see manual \code{f.spade.subgroups}, 
#'        section 3)
#' @param csv.output.path string, depricated since all csv output
#'        is written directly to SPADE.OUTPUT.PATH/SPADE.FOLDERS[2]
#' @param verbose boolean indicating if output should be printed,
#'        \code{verbose = TRUE} or not \code{verbose = FALSE}
#' @param bootstrap.ok boolean of \code{f.spade} is ran under bootstrap default
#'        \code{bootstrap.ok = FALSE}
#' @param boot3.ok boolean as \code{bootstrap.ok} used in \code{f.spade3}
#' @param save.last.spade.ok boolean, default FALSE, indicating of .Last_spade
#'          should be removed or save in .Last_spade.
#'          This option is added on 20240116 to allow the DISC (scenarios)
#'          developpers to show the QQ-plot of the mfp residuals and 
#'          a plot of the residuals against age as a check for the fit of 
#'          scenarios (see details). These objects are saved in 
#'          .last.spade.list.gender (men/women) and
#'          .last.spade.list (sex*levels of extra factor)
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
#' \code{save.last.spade.ok} is added for the DISC tool (scenario calculations)
#' and allows the DISC tool to assess fitted model values for checking the
#' model assumptions. 
#' 
#' @return this function makes in SPADE.OUTPUT.PATH 4 subdirectories, 
#'
#' \describe{
#'   \item{1_plots}{the diagnostic plots for each \code{f.spade} model}
#'   \item{2_logbooks}{For Logbook and model txt files}
#'   \item{3_excel_tables}{Excel tables for each type of age classes}
#'   \item{4_r_binaries}{For Rds files, experts only!}
#' }
#'
#' @examples 
#' f.spade.subgroups ( FUN = f.spade,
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
#' 	groups.frml = ~ sex
#' )
#' @export 

f.spade.subgroups <-
	function (FUN, ..., data, min.age , max.age, sex.label = "both", 
		groups.frml = NULL, seed = NULL, lambda = NULL, weights.name = NULL, 
		dt.pop = NULL, n.ppa = 100,	spade.output.path = SPADE.OUTPUT.PATH, 
		output.name = NULL, age.classes = NULL,	
		prb = c(5, 10, 25, 50, 75, 90, 95)/100, EAR.men = NULL, AI.men = NULL, 
		UL.men = NULL, EAR.women = NULL,	AI.women = NULL, UL.women = NULL, 
		dgts = 3, dgts.distr = 0, dgts.dri = 1, verbose = TRUE, plot.dev = 4, 
		fun.name = "spade", bootstrap.ok = FALSE, boot3.ok= FALSE, 
		boot.dt.name = NULL, backtrans.nr = 2, save.last.spade.ok = FALSE)
{
	#------------------------------------------------------------------------
	# f.spade.subgroups.bootstrap
	# ============================
	# a wrapper for f.spade/f.spade3/f.spade4 with a new option group.names
	# f.spade/f.spade3/f.spade4 will be executed for all levels of the factor
	# newbie which is the intersection of all factors in groups.formula
	#
	# Attention: only backtrans.nr = 3 is allowed, which returns
	# at least for f.spade the pseudo sample age HI
	#=================================================================	
	# new option
	# group.frml = formula e.g. ~ sex + region
	#
	# Comparison with the EAR, AI and UL is possible in the THIRD part of this
	# function
	# for male: use EAR.male, AI.names.male and UL.names.male
	# for female: use EAR.female, AI.female and UL.female	
	# and for both, 
	#
	# f.spade.groups consists in 3 parts
	# 1 - divide the data in the subgroups in newbie
	# 2 - call f.spade / f.spade3  / f.spade4 with their arguments and deliver
	#     the pseudo sample
	# 3 - make the tables with percentiles and percentages for all levels
	#     and (sub)total levels
	#----------------------------------------------------------------------------
	#
	##===========================================================================##
	## START OF INTERNAL FUNCTION DEFINITION OF  grep.files + f.print.table.list ##
	##===========================================================================##
	grep.files <- function(path , file.name, type){
		# Selects files with file.name starting with file.name and ending witht type
		# returns all files with file.name[[everything]]type
		lst <- list.files(path, pattern = type)
		if (length(lst) > 0){
			lst <- lst[ grepl(file.name, lst) ]
			return( paste0(path, "/", lst))}
		else
			return(NULL)
	}
	f.print.table.list <- function(table.list, dgts.distr = 0, dgts.dri = 2, 
		n.prb, verbose = TRUE, wh2print = wh2pr){
		
		row.names <- table.list[[1]][,1]
		col.names <- names(table.list[[1]])[-1]
		n.list <- length(table.list)
		nms.list <- names(table.list)
		for (ii in 1:n.list){
			if (verbose){
				f.catSink(paste0("\n", nms.list[ii]), wh = wh2print)
				x <- table.list[[ii]]
				x[, 1:n.prb] <- round(x[, 1:n.prb], dgts.distr )
				x[, -(1:n.prb)] <- round(x[, -(1:n.prb)], dgts.dri )
				f.catSink("\n", obj = x, wh = wh2print)
			}
		}
		return(invisible())
	}
	##===========================================================================##
	##  END  OF INTERNAL FUNCTION DEFINITION OF  grep.files + f.print.table.list ##
	##===========================================================================##
	
	# Next line is to be sure that earlier results are removed (date 20240829)
	rm.exist(c(".last.spade.list.gender", ".last.spade.list"))
	
	fun.name = as.character(substitute(eval(FUN)))[2]
	
	if (fun.name == "f.spade.neverconsumers")
		stop("Please use f.spade4 with only neverconsumer-part")
	if (fun.name == "f.spade.supplement")
		stop("Please use f.spade4 with only supplement-part")
	
	if (verbose)
		wh2pr <- 1:3
	else 
		wh2pr <- 3
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	# be sure these two lists from a previous run are removed
	rm.exist(c(".last.spade.list.gender", ".last.spade.list.levels"))
	
	if (!bootstrap.ok){
		rm.exist("spade_INFO")
		
		if (sex.label != "both") {
			sex.label <- "both"
		}
		
		if (is.null(age.classes))
			age.classes <- list (ALL_ages = (min.age - 1) : max.age)
		
		if (!is.list (age.classes))
			stop("f.spade.subgroups: age.classes should be a list")
		
		if (!is.null(weights.name) & !is.character(weights.name))
			stop("f.spade.subgroups: weights.name should either be NULL or a string")
		
		#-------------------------------------------------------------------------
		# Check if group.frml is defined
		#-----
		if (is.null(groups.frml))
			stop("f.spade.subgroups\n  define argument groups.frml or use f.spade")
	}
	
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
	
	#-------------------------------------------------------------------------
	# check/set SPADE.OUTPUT.PATH and CSV.OUTPUT.PATH and nex als
	#           spade.output.path and csv.output.path (for eventually added /
	if (substring(fun.name, 1, 2) == "f.")
		fun.name <- substring(fun.name, 3)
	
	param_list <- list(...)
	
	##============================================================================
	## PART 1 : Various checks on all input : FUN and its arguments, data
	##============================================================================
	if (length(prb) > 10)
		prb.txt <- as.character(substitute(eval(prb)))[2]
	else 
		prb.txt <- prb
	
	if (!bootstrap.ok){
		f.set.seed(seed = seed, verbose = FALSE)
		
		if (save.last.spade.ok){
			saveRDS(list(), "last.spade.list.gender.RDS")
			if (length(all.vars(groups.frml) > 1))
				saveRDS(list(), "last.spade.list.RDS")
		}
		
		spade.output.path <- f.set.paths(spade.output.path = spade.output.path, 
			csv = NULL, ia.method = NULL)
		
		weights.name.original <- weights.name
		# If weights.name is NULL add "spade.weights" with all value 1
		# 20200911 This gives quite different outcomes!! w.r.t f.spade without weights
		weights.name <- f.set.weights(weights.name, data)
		data <- get("spade__data__with__weights", pos = 1) #not nice but needed
		rm("spade__data__with__weights", pos = 1)
		
		if (!is.null(dt.pop)){
			# Since SPADE assumes that the weights should include age, dt.pop can
			# only be used if there are no survey.weights
			if (!is.null(weights.name.original) & 
				length(unique(data[, weights.name])) > 1){
				stop("f.spade.subgroups can either be used with survey weights\n",
					"or with population data, but not with both")
			} else {
				dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
			}
		} else {
			dt.pop.name <- "no population data used"			
		}
		
		frml_list <- f_check_arguments(fun.name, 
			list(unlist(param_list), groups.frml = groups.frml))
		info_list <<- f_check_data(fun.name, frml_list = frml_list, data = data, 
			name.data.orig = dt.name, min.age = min.age, max.age = max.age, 
			fun.name = fun.name, sex.label = "both", weights.name = weights.name,	
			verbose = FALSE, data.comment = data.comment)
		spade_INFO <<- f_make_spade_INFO(fun.name, 
			main.fun.name = "f.spade.subgroups",
			frml_list = frml_list,
			info_list = info_list, 
			todo_list = list(age.classes = names(age.classes), percentiles = prb,
				weights.name = weights.name.original, seed = seed,
				dt.pop.name = dt.pop.name, backtrans.nr = 2, 		
				EAR.men = names(EAR.men), EAR.women = names(EAR.women), 
				AI.men = names(AI.men), AI.women = names(AI.women), 
				UL.men = names(UL.men), UL.women = names(UL.women)),
			# now follow extra arguments for ... in the call
			backtrans.nr = 2, bootstrap.ok = bootstrap.ok,  n.boot = NULL,
			n.ppa = n.ppa,		seed = seed)
		
		extra.output.tables <- param_list$extra.output.tables
		#
		# New 20220707 : check if the variables in extra.output.tables are present
		#                in data
		if (!is.null(extra.output.tables)) {
			if (!is.list(extra.output.tables))
				test.vars <- extra.output.tables <- all.vars(extra.output.tables)
			else {
				for (ii in 1 : length(extra.output.tables) )
					extra.output.tables[[ii]] <- all.vars(extra.output.tables[[ii]])
				test.vars <- unique(unlist(extra.output.tables))
			}
			if (length(setdiff(test.vars, names(data))) > 0)	{
				stop(paste("You have some typo's in argument extra.output.tables.",
						setdiff(test.vars, names(data)), 
						"are not present in your data"))
			}
		}
	}
	
	# During bootstrap no diagnostic plots needed
	if(bootstrap.ok & save.last.spade.ok){
		save.last.spade.ok <- FALSE
		f.catSink("\nsave.last.spade.ok is set to FALSE during bootstrap\n")
	}
	
	if (!is.null(spade_INFO$compound.name)){
		y.var.name <- spade_INFO$compound.name
		# Test if compound.name is a column in data
		if (is.na(match(y.var.name, names(data))))
			stop(paste("f.spade.subgroups:", y.var.name, "is not a column in", 
					dt.name))
	} else
		y.var.name <- spade_INFO$yvar.names
	
	### Selection of the data ###
	data <- f.select(data, min.age = min.age, max.age = max.age, 
		sex.label = "both")
	
	if (sum(is.na(data[, y.var.name])) > 0)
		stop(sum(is.na(data[, y.var.name])), " missing values in ", y.var.name)
	#-------------------------------------------------------------------------
	# Check if all DRI lists exists (or are NULL)
	# Check for existing lists equal length for men and women (if not: STOP)
	#           select for every data frame in each list only c("age", y.var.name)
	#-----
	n.EAR <- f.dri.check.list(EAR.men, EAR.women, dri.type = "EAR", 
		data.age = data[, "age"], y.var.name = y.var.name)
	n.AI  <- f.dri.check.list(AI.men,  AI.women,  dri.type = "AI", 
		data.age = data[, "age"], y.var.name = y.var.name)
	n.UL  <- f.dri.check.list(UL.men,  UL.women,  dri.type = "UL", 
		data.age = data[, "age"], y.var.name = y.var.name)
	
	##============================================================================
	## PART 2 : Preparation of groups, levels and names
	##============================================================================	
	
	group.names <- all.vars(groups.frml) 
	n.groups <- length(group.names)
	lambda.orig <- lambda
	
	#
	# Make first part of the output name based on output.name
	#
	user.output.name <- output.name
	if (!bootstrap.ok & is.null(boot.dt.name)){
		output.name <- f.sg.set.output.name(fun.name = fun.name, dt.name = dt.name,
			y.var.name = y.var.name, output.name = output.name, 
			group.names = group.names, bootstrap.ok = bootstrap.ok)
	}
	
#
# Check if Excel files are closed
#
	nms.agecl <- names(age.classes)
	for ( ii in 1:length(nms.agecl)){
		# Attention if the user has given a part of the output file, it is possible
		# that the end contains already sex&2ndname (20220823)
		if (n.groups == 2){
			groups.part <- paste(group.names, collapse = "&")
			nchar.groups.part <- nchar(groups.part)
			if (substring(output.name, nchar(output.name), nchar(output.name)) == "_")
				tmp.output.name <- substring(output.name, 1, nchar(output.name) - 1)
			else 
				tmp.output.name <- output.name
			group.names.in.output.name <- 
				substring(tmp.output.name, nchar(tmp.output.name)-nchar.groups.part+1) ==
				groups.part
			if (group.names.in.output.name){
				flnm <- paste0(tmp.output.name, "_", nms.agecl[ii])
			} else 
				flnm <- paste0(tmp.output.name, groups.part, "_", nms.agecl[ii])
		} else 
			flnm <- output.name
		
		if (!bootstrap.ok) {
			# Remove of old results files needed for f.spade.subgroups AND
			# zero cycle of f.spade.subgroups.bootstrap
			# NOTE: the AI.csv output file is in SPADE.FOLDERS[2]
			#       the excel  output file is in SPADE.FOLDERS[3]
			
			# Attention output.name has extra "boot_" if boot.dt.name = "data.bs"
			if (substring(output.name, nchar(output.name)) == "_")
				tmp.output.name <- substring(output.name, 1, nchar(output.name) - 1)
			if (is.null(boot.dt.name))
				file2remove <- tmp.output.name
			else if (boot.dt.name == "data.bs")
				file2remove <-paste0("boot_", tmp.output.name)
			if (is.null(user.output.name))
				file2remove <- paste0(file2remove, nms.agecl[ii])
			#-------------------------------------------------------------------------
			# check if xlsx is available to make one Excel file with
			# info (Sheet 1)
			# the SPADE output table for each level of each group (Sheet ...)
			#----			
			for (ii in 2:3){
				lst <- list.files(paste0(SPADE.OUTPUT.PATH, "/", SPADE.FOLDERS[ii]), 
					ignore.case = TRUE)
				lst <- lst[grep(file2remove, lst)]
				if (length(lst > 0)){
					for (jj in 1:length(lst))
						res <- try(!file.remove(paste0(SPADE.OUTPUT.PATH, "/", SPADE.FOLDERS[ii],
									"/", lst[jj])))
					if (inherits(res, "try-error"))
						stop(paste("\nPlease, close open Excel file with name: \n",
								paste0(file2remove, ".xlsx"), "\n\n"))
				}
			}
		}
	}
	indx <- 1:nrow(data)
# Next if-statement puts sex on first place, if sex is present!
	sex.in.groups <- match("sex", group.names, nomatch=0) > 0
	if (sex.in.groups){
		data$sexfact <- factor(data$sex, levels = c(1,2), labels = c("men", "women"))
		# put sex on first place in group.names
		group.names <- c("sex", group.names[ -match("sex", group.names)])
		if (n.groups == 1)
			data$newbie <- data$sexfact
		else {
			for (nms in group.names[-1]) {
				data[,nms] <- as.factor(data[,nms])
				data[,nms] <- factor(data[,nms],labels=paste0(nms,"=",levels(data[,nms])))
			}
		}
		#
		# 20200824 : droplevels added for project FAO/NCI/RIVM
		#            since men have only one level (normal) and women at least two
		#            normal / pregnant_lactating
		# 
		data$newbie <- droplevels(as.factor(
				interaction( data[,c("sexfact",group.names[-1]) ], sep = "&" ) ))
		# new 20200824 drop levels if needed
	} 
	
	if (n.groups == 1 & group.names[1] == "sex")
		only.sex <- TRUE
	else 
		only.sex <- FALSE
	
#
# remove corresponding files of an earlier analysis 
#
	if (!bootstrap.ok & is.null(boot.dt.name)){
		f.sg.remove.results (spade.output.path = spade.output.path, 
			output.name =	output.name, group.names = group.names, 
			sg.folders = SPADE.FOLDERS, bootstrap.ok = bootstrap.ok)
		# LOGBOOK.flnm is a global variable for use in 
		# f.comparison.means in f.spade. Technical note sep="" is needed here
		if (only.sex) {
			NM <- output.name
		} else if (!group.names.in.output.name) 
			NM <- paste0(output.name, "_", paste(group.names, collapse = "&"))
		else
			NM <- output.name
		assign("LOGBOOK.flnm", paste0(spade.output.path, SPADE.FOLDERS[2], "/",
				NM, "_logbook.txt"), pos = 1)
		DETAILS.flnm <- paste0(spade.output.path, "/",
			SPADE.FOLDERS[2], "/", NM, "_details.txt")
		assign("DETAILS.flnm", DETAILS.flnm, pos = 1)
#---------------------------------------------------------------------
		
		SPADE.version <- packageVersion("SPADE.RIVM")
		SPADE.date <-  packageDate("SPADE.RIVM")
		# start first time writing to LOGBOOK.flnm
		f.catSink(paste0(
				"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
				"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
			append = FALSE, where2print = wh2pr)
		
		f.catSink("\nStart f.spade.subgroups", wh = wh2pr) 
		
	}
# Start analysis and write logbook information to LOGBOOK.flnm groups
# dt.nwb (dt.newbie) = the splitted data according to factor variable newbie
	dt.nwb <- split(data, data[ ,"newbie"], drop = TRUE)
#----------------------------------------------------------------
# The factor may contain missings, coded by 999
# Do not analyse these levels by omitting them with -grep("999"...)
#----------------------------------------------------------------
	nms.lvls <- names(dt.nwb)
	missings.in.factor <- length(grep("999", nms.lvls)) > 0
	if (missings.in.factor)
		nms.lvls <- nms.lvls [-grep("999", nms.lvls )]
	n.lvls <- length(nms.lvls)
	n.types.agecl <- length(nms.agecl)
	if (!bootstrap.ok){
		#------------------------------------------------------------------------
		# For Info sheet: prepare the formula part depening on f.spade,3,4
		#------------------------------------------------------------------------
		formula.df <- f_fun_formula(fun.name, param_list)
		f.catSink(paste0(
				"\n==========\nf.spade.subgroups\n==========\n",
				"\nDate       :", spade_INFO$Start_time),
			obj = data.frame(model_formulas = t(formula.df)), wh = 3)
		f.catSink(paste0(
				"\nmin.age    :", min.age,
				"\nmax.age    :", max.age,
				"\n\nfactors and their levels"), wh = 3)
		for (jj in 1:n.groups) {
#			if (group.names[jj] == "sex"){
#				cat("\n if factor \"sex\" is present, \"sex\" is put first")
#				cat("\n sex = 1 = male // sex = 2 = female")
#			}
			f.catSink(paste0(
					"\n", c(group.names[jj],levels(data[,group.names[jj]]))),
				wh = 3)
		}
		f.catSink("\n\nLevels in new factor \"newbie\"\n",
			obj = data.frame(levels_newbie=levels(data$newbie)), wh = 3)
		if (missings.in.factor)
			f.catSink("Data with level 999 (NA) is only used in analyses for (wo)men\n",
				wh = 3)
		f.catSink(txt = 
				if (is.null(weights.name.original)){
					paste("\n ===  Results are for **unweighted**", y.var.name, 
						"intakes  ===\n")
				} else {
					paste("\n ===  Results are for **weighted**", y.var.name, 
						"intakes  ===\n")}, wh = wh2pr)
	}
	
	##============================================================================
	## PART 3 : Running FUN for the various subgroups
	##============================================================================	
	
	FUN <- match.fun(FUN)
#-----------------------------------------------------------------------------
# START ANALYSIS  1 : sex (in case ONLY SEX, the SECOND part will be used)
#                     in case !only sex men and women are extra and done here
#-----------------------------------------------------------------------------
	
	if (!only.sex){
		HIsex.split <- NULL
		nobs <- table(data[, "sex"]) # selection on age
		for (sex.lbl in c("men", "women")) {
			# In this way the outcomes without and with weights correspond with the 
			# separate modelling
			data_lbl <<- data_lbl <- f.select(data, 
				min.age = min.age, max.age = max.age, sex.label = sex.lbl)
			if (!bootstrap.ok){
				f.catSink(paste0("\n === ", output.name, sex.lbl,	" ==="), wh = wh2pr)
				f.catSink(paste0("\n      Number of observations : ", 
						ifelse(sex.lbl == "men", nobs[1],	nobs[2]), "\n"), wh = wh2pr)
			}
			HIsex.split[[sex.lbl]]  <- FUN (data = data_lbl, min.age = min.age, 
				max.age = max.age, sex.label = sex.lbl,		weights.name =	weights.name,	
				dt.pop = dt.pop, lambda = lambda.orig, prb = prb, n.ppa = n.ppa, 
				backtrans.nr = 3,	verbose = FALSE , EAR.names = NULL, 
				AI.names = 	NULL, UL.names = NULL, age.classes = NULL, plot.dev = plot.dev, 
				output.name = paste0(output.name, sex.lbl),	seed = seed,
				dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, 
				spade.output.path =	spade.output.path, bootstrap.ok = bootstrap.ok, 
				subgroups.ok = TRUE, fun.name = "spade.subgroups", 
				save.last.spade.ok = save.last.spade.ok, ...)
			### Next lines add sex to f.spade output HI.pseudo)
			if (sex.lbl == "men")
				HIsex.split[[sex.lbl]]$sex <- 1
			else
				HIsex.split[[sex.lbl]]$sex <- 2
			f.dev.off()
			
			if (save.last.spade.ok){
				last.spade.list.gender <- readRDS("last.spade.list.gender.RDS")
				if (fun.name != "spade3") # spade and spade4 are o.k.
					last.spade.list.gender[[sex.lbl]] <- get(".Last_spade", pos = 1)
				else 
					last.spade.list.gender[[sex.lbl]] <- get(".Last_spade_spade3", pos = 1)
				saveRDS(last.spade.list.gender, "last.spade.list.gender.RDS", 
					compress = FALSE)
				rm.exist("last.spade.list.gender") ; gc()
			}
			#
			# Diagnostics in spade.logbook compare the means of observations and HIs
			# this is done by f.comparisons.means, since the comparisons are quite
			# different for fun.name "spade" "spade3"and "spade4"
			#
			rm("data_lbl")
		}
	} # end of if (F) for sex	
	
#---------------------------------------------------------------------
# START ANALYSIS  2 : analysis of levels newbie (if needed)
#---------------------------------------------------------------------
	HI.split <- NULL
	for (jj in 1:n.lvls) {
		dt.level.name <- paste0(output.name, nms.lvls[jj])
		if (!bootstrap.ok){
			f.catSink(paste0("\n === ", dt.level.name, " ==="), wh = wh2pr)
		}
		#------------------------------------------------------------------------------
		# f.spade for the actual group dt.nwb[[jj]] and use backtrans.nr=3
		#------------------------------------------------------------------------------
		if (sex.in.groups) {
			if (substring(nms.lvls[jj],1,1) == "m")
				sex.lb <- "men"
			else 
				sex.lb <- "women"
		} else
			sex.lb <- "both"
		if (!bootstrap.ok) {
			f.catSink(paste("\n      Number of observations : ", nrow(dt.nwb[[jj]]), 
					"\n"), wh = wh2pr)
		}
		#message("spade.weights values :", unique(dt.nwb[[jj]][, "spade.weights"]))
		##		if (length(unique(dt.nwb[[jj]][, "spade.weights"])) == 1)
		##			weights.name <- NULL
		assign("dt.split", dt.nwb[[jj]], pos = 1, inherits = TRUE)
		
		on.exit( if (exists ("dt.split", where = 1)) 
				rm(dt.split, pos = 1 ), add = TRUE)
		
		HI.split[[jj]] <- FUN (data = "dt.split", min.age = min.age, 
			max.age = max.age, sex.label = sex.lb,	weights.name =	weights.name,	
			dt.pop = dt.pop, lambda = lambda.orig,	prb = prb, n.ppa = n.ppa, 
			verbose = FALSE, seed = seed, EAR.names = NULL, AI.names = 	NULL, 
			UL.names = NULL, age.classes = NULL, plot.dev = plot.dev, 
			output.name = dt.level.name,	dgts = dgts, dgts.distr = dgts.distr, 
			dgts.dri = dgts.dri, bootstrap.ok = bootstrap.ok,
			spade.output.path =	spade.output.path, backtrans.nr = 3, 
			subgroups.ok = TRUE, fun.name = "spade.subgroups", 
			save.last.spade.ok = save.last.spade.ok, ...)
		
		if(save.last.spade.ok){
			last.spade.list <- readRDS("last.spade.list.RDS")
			if (fun.name != "spade3"){
				last.spade.list[[ nms.lvls[jj] ]] <- get(".Last_spade", pos = 1)
			}	else {
				last.spade.list[[ nms.lvls[jj] ]] <- get(".Last_spade_spade3", pos = 1)
			}
			saveRDS(last.spade.list, "last.spade.list.RDS", compress = FALSE)
			rm.exist("last.spade.list") ; gc()
		}
		remove("dt.split", pos = 1)
		##  needed in f.spade en f.spade3, 			
		##  backtrans.nr = 3,bootstrap.ok=bootstrap.ok,boot3.ok=boot3.ok, ...)
		if (sex.lb == "men")
			HI.split[[jj]]$sex <- 1
		else if (sex.lb == "women")
			HI.split[[jj]]$sex <- 2
		f.dev.off()
	} # end of jj loop over the levels of factor newbie
	
	names(HI.split) <- nms.lvls
	
	if (save.last.spade.ok) {                             # 20240116 + 20240829
		# Attention last.spade.list exists always
		# sex_only:     then only .last.spade.list.gender (men/women)
		# not only sex: then .last.spade.list.gender (men / women)
		#               and last.spade.list contains sex*levels
		if (only.sex){
			assign(".last.spade.list.gender", readRDS("last.spade.list.RDS"), pos = 1)
			file.remove("last.spade.list.gender.RDS")
		} else {
			assign(".last.spade.list.gender", 
				readRDS("last.spade.list.gender.RDS"), pos = 1)
			assign(".last.spade.list", readRDS("last.spade.list.RDS"), pos = 1)
			file.remove(c("last.spade.list.gender.RDS", "last.spade.list.RDS"))
		}
		rm.exist(c(".Last_spade", ".Last_spade_spade3"))
		gc()
	} 
	
	if (backtrans.nr == 3) {
		message("backtrans.nr == 3")
		rm.exist(c(".Last_spade", ".MESSAGE_FOLDERS",
				##"SP.AI.men", "SP.AI.women",
				##"SP.EAR.men", "SP.EAR.women", "SP.UL.men", "SP.UL.women",
				"spade.dt.ia", "spade.dt.ia", "spade.dt.pop", "spade.dt.pred", "spade_INFO", 
				"LOGBOOK.flnm", "DETAILS.flnm",		ls(pat = output.name, pos = 1), 
				"SPADE.FOLDERS", "info_list", ls(pat = "data_lbl", pos = 1),
				ls(pat = "dt.nwb", pos = 1)))
		return(do.call(rbind, HI.split))
	}
#---------------------------------------------------------------------------
# If !only.sex, then HIsex.split is already saved
# Here we save the results for the lowest level sex&levels_of_factor
#---------------------------------------------------------------------------	
	
	##============================================================================
	##  PART 4 : Writing the results to the Excel files
	##           one file for each type of age classes
	## counters ii  for type of age class
	##          nm  for group.names
	##          lvl level of not-sex factor
	##
	##  IN CASE of BOOTSTRAP make a named list!
	##============================================================================
	
	if (bootstrap.ok || !is.null(boot.dt.name)){
		boot.list <- age.classes
	}
	
	n.prb <- 1 + length(prb)
	
	for (ii in 1:n.types.agecl){
		rm.exist("table.list")
		ageCL <- age.classes[[ii]]
		if (is.null(ageCL))
			ageCL <- (min.age-1):max.age
		# Check if highest age classes are <= max.age
		if (max(ageCL) > max.age)
			ageCL <- c(ageCL[ageCL < max.age], max.age)
		# Check if lowest age classes are >=  min.age
		if (min(ageCL) < min.age)
			ageCL <- c(min.age-1, ageCL[ageCL > min.age-1])
		#
		#	 First sheet = Info sheet (for subgroups and 0-round bootstrap
		#
		rm.exist("wb.HI")
		wb.HI <- createWorkbook()
		
		#------------------------------------------------------------
		# Prepare template for all tables 
		#------------------------------------------------------------
		table.tmp <- f.sg.construct.table.template (ageCL, prb, 
			EAR.men, EAR.women, AI.men, AI.women,	UL.men, UL.women, n.prb = n.prb,
			n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL)
		
		e.flnm <- paste0(spade.output.path, SPADE.FOLDERS[3], "/", 
			output.name, nms.agecl[ii], ".xlsx")
		
		if (!bootstrap.ok){		
			f.catSink(paste("\n ===  Start calculation tables for ", nms.agecl[ii] ,
					" ===\n"), 	wh = wh2pr)
			
			if (substring(spade_INFO$SPADE.function, 1, 11) != "f.spade.sub")
				spade_INFO$SPADE.function <- 
					paste("f.spade.subgroups /", spade_INFO$SPADE.function)
			
			spade_INFO$backtransformation <- paste("Backtransformation with", 
				spade_INFO$n.ppa, "pseudo persons per subject")
			
			addWorksheet(wb.HI, sheet = "Info")
			info.df <- cbind(
				data.frame( FUNCTION = " "),
				spade_INFO[,
					c("SPADE.RIVM","SPADE.function", "backtransformation", "seed")], 	
				data.frame(MODEL = " "),
				f_fun_formula(fun.name, frml_list),
				data.frame(
					DATA = " ", 
					data_set        = spade_INFO$data,
					compound        = spade_INFO$compound.name,
					gender          = spade_INFO$sex.label, 
					minimum.age     = spade_INFO$min.age, 
					maximum.age     = spade_INFO$max.age,
					survey.weights  = spade_INFO$survey.weights,
					population.data = spade_INFO$population.data,
					groups          = paste(group.names, collapse = " , "),
					nr.levels       = n.lvls,
					all.levels      = paste(nms.lvls, collapse = " , ")),
				data.frame (REPORT = " ",
					name.age.class = nms.agecl[ii],
					age.classes   = paste(
						paste0("(", ageCL[1 : (length(ageCL) - 1)], ",", ageCL[-1], "]") ,
						collapse=" , "),
					percentiles   = spade_INFO$percentiles,
					names_EAR.men = 
						ifelse(is.null(spade_INFO$EAR.men), " ", spade_INFO$EAR.men), 
					names_EAR.women = 
						ifelse(is.null(spade_INFO$EAR.women), " ", spade_INFO$EAR.women),  
					names_AI.men = 
						ifelse(is.null(spade_INFO$AI.men), " ", spade_INFO$AI.men), 
					names_AI.women = 
						ifelse(is.null(spade_INFO$AI.women), " ", spade_INFO$AI.women),   
					names_UL.men = 
						ifelse(is.null(spade_INFO$UL.men), " ", spade_INFO$UL.men), 
					names_UL.women = 
						ifelse(is.null(spade_INFO$UL.women), " ", spade_INFO$UL.women) 
				),
				data.frame(OUTPUT = " ", Start_time = spade_INFO$Start_time)
			)
			
			dri.info <- f.sg.dri.report(info.df) # result is a list of 2 elements
			info.df <- dri.info[[1]]
			DRI.dataframe <- dri.info[[2]]
			
		} else {
			info.df <- NULL
		}
		
		table.list.nr <- 0
		table.list <- list()
		sheet.names <- character()		
		
		for (nm in group.names){
			if (nm == "sex")
				nm.levels <- ""
			else
				nm.levels <- levels(data[, nm])
			if (missings.in.factor & nm != "sex")
				nm.levels <- nm.levels[-grep("999", nm.levels)]
			nms.HI.split <- names(HI.split)
			
			for (lvl in nm.levels) {
				#
				# Total = table for men and women together only possible if both exist
				#         
				if ((lvl == "") || (match(paste0("men&",lvl), nms.HI.split, 0) > 0) & 
					(match(paste0("women&",lvl), nms.HI.split, 0) > 0) ){
					
					table.list.nr <- table.list.nr + 1
					if (lvl == ""){
						sheet.names[table.list.nr]  <- 
							ifelse(fun.name == "spade4", "Total HI", " Total")
						#paste0("Total HI", spade_INFO["compound"]) , " Total")
					} else {
						sheet.names[table.list.nr] <- 
							ifelse(fun.name == "spade4", paste("Total HI", lvl) , paste("Total", lvl))
					}
					if (only.sex)
						HI_tot <- do.call(rbind, HI.split)
					else if (nm == "sex") 							
						HI_tot <- do.call(rbind, HIsex.split)
					else
						HI_tot <- do.call(rbind, list(HI.split[[paste0("men&",lvl)]],
								HI.split[[paste0("women&",lvl)]]))
					
					table.list[[table.list.nr]] <- f.sg.table.both (HIps = HI_tot,
						age.classes = ageCL,	EAR.men = SP.EAR.men, EAR.women = SP.EAR.women,
						AI.men = SP.AI.men, AI.women = SP.AI.women,
						UL.men = SP.UL.men, UL.women = SP.UL.women,
						prb = prb, n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
						res = table.tmp,	spade.output.path = spade.output.path, 
						output.name = flnm, level.name = paste("Total", lvl))
					
					if (fun.name == "spade3"){
						# 20220610 new handling all 7 tables of f.spade3 for Total / Men / Women	
						sp3tabs <- data.frame (
							nms =	c("_HItotALL", "_HItotUser", "_HIfdALL", "_HIfdNonU", "_HIfdUser",
								"_HIsupALL", "_HIsupUser"),
							col.name = c(rep("HI", 2), rep("food.fit", 3), rep("supp.fit", 2)),
							sel.sr = c(-1, 1, -1, 0, 1, -1, 1))  # sel.sr = selection.users
						
						main.sheet <- sheet.names[table.list.nr]
						sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[1, "nms"])
						
						for (kk in 2:nrow(sp3tabs)){
							table.list.nr <- table.list.nr + 1
							sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[kk, "nms"])
							
							HI_totSL <- HI_tot[, c("age", sp3tabs[kk, "col.name"], "users", "sex")]
							
							if (sp3tabs[kk, "sel.sr"] > -1)
								HI_totSL <- HI_totSL[HI_totSL[, "users"] == sp3tabs[kk, "sel.sr"], ]
							
							# Make now Total for f.spade3 tables
							table.list[[table.list.nr]] <- f.sg.table.both (HIps = HI_totSL,
								age.classes = ageCL, EAR.men = SP.EAR.men, EAR.women = SP.EAR.women,
								AI.men = SP.AI.men, AI.women = SP.AI.women,
								UL.men = SP.UL.men, UL.women = SP.UL.women,
								prb = prb, n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
								res = table.tmp,	spade.output.path = spade.output.path, 
								output.name = flnm, level.name = paste("Total", lvl))
						}
					} # end if (fun.name == "spade3") Total tables
					
					if (fun.name == "spade4"){					
						# 20220822 new handling all tables of f.spade4 for Total / Men / Women
						#   DEFAULT for Total HI and for each component
						#           + for all combinations in extra.output.tables
						#           all columns are already present in HI_tot
						# 
						# 20230511 To avoid non unique sheet names change first name HI into
						#          HI_HI_compound name so that this sheed name becomes HI_compound
						spade42do <- names(HI_tot)[substring(names(HI_tot), 1, 3) == "HI_"]
						if (spade42do[1] == "HI") {
							spade42do[1] <- paste0("HI_HI", compound.name)
							names(HI_tot)[match("HI", names(HI_tot))] <- spade42do[1]
							names(HI_men)[match("HI", names(HI_men))] <- spade42do[1]
							names(HI_women)[match("HI", names(HI_women))] <- spade42do[1]
						}
						if (length(spade42do) > 0){
							for (kk in 1:length(spade42do)){
								table.list.nr <- table.list.nr + 1
								# if-statement needed to avoid extra space caused by "" in paste()
								if (lvl == "")
									sheet.names[table.list.nr] <- 
										paste("Total", substring(spade42do[kk], 4))
								else 
									sheet.names[table.list.nr] <- 
										paste("Total", substring(spade42do[kk], 4), lvl)
								
								table.list[[table.list.nr]] <- f.sg.table.both (
									HIps = HI_tot[, c("age", spade42do[kk], "sex")],
									age.classes = ageCL, EAR.men = SP.EAR.men, EAR.women = SP.EAR.women,
									AI.men = SP.AI.men, AI.women = SP.AI.women,
									UL.men = SP.UL.men, UL.women = SP.UL.women,
									prb = prb, n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
									res = table.tmp,	spade.output.path = spade.output.path, 
									output.name = flnm, 
									level.name = paste("Total", substring(spade42do[kk], 4), lvl))
							}
						}
					} # end if (fun.name == "spade4") for Totals
				}
				
				if (nm == "sex"){
					lvl.m <- "Men"
					lvl.f <- "Women"
				} else{
					lvl.m <- paste0("Men_&_", lvl)
					lvl.f <- paste0("Women_&_", lvl)
				}
				
				#
				# Table for men
				#				
				if (lvl == "" || match(paste0("men&",lvl), nms.HI.split, 0) > 0) {
					table.list.nr <- table.list.nr + 1
					if (lvl == ""){
						sheet.names[table.list.nr]  <- 
							ifelse(fun.name == "spade4", "Men HI" , "Men")
					} else {
						sheet.names[table.list.nr] <- 
							ifelse(fun.name == "spade4", paste("Men HI", lvl) , paste0("Men ", lvl))
					}
					
					if (only.sex)
						HI_men <- HI.split[["men"]]
					else if (nm == "sex") 
						HI_men <- HIsex.split[["men"]]
					else
						HI_men <- do.call(rbind, list(HI.split[[paste0("men&",lvl)]])) 
					
					table.list[[table.list.nr]] <- f.sg.table.one (HIps = HI_men, 
						age.classes = ageCL, prb = prb, EAR = SP.EAR.men, AI = SP.AI.men,	
						UL = SP.UL.men, n.prb = n.prb,	n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
						res = table.tmp, spade.output.path = spade.output.path,	
						output.name = flnm, level.name = lvl.m)
					
					if (fun.name == "spade3"){
						main.sheet <- sheet.names[table.list.nr]
						sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[1, "nms"])
						
						for (kk in 2:nrow(sp3tabs)){
							table.list.nr <- table.list.nr + 1
							sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[kk, "nms"])
							
							HI_totMn <- HI_men[, c("age", sp3tabs[kk, "col.name"], "users", "sex")]
							if (sp3tabs[kk, "sel.sr"] > -1)
								HI_totMn <- HI_totMn[HI_totMn[, "users"] == sp3tabs[kk, "sel.sr"], 1:2]
							
							table.list[[table.list.nr]] <- f.sg.table.one (HIps = HI_totMn,
								age.classes = ageCL, prb = prb, EAR = SP.EAR.men, AI = SP.AI.men,	
								UL = SP.UL.men, n.prb = n.prb,	n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
								res = table.tmp, spade.output.path = spade.output.path,	
								output.name = flnm, level.name = lvl.m)
						}
					} # end if (fun.name == "spade3") for men
					
					if (fun.name == "spade4"){					
						# 20220822 new handling all tables of f.spade4 for Total / Men / Women
						if(length(spade42do) > 0)
							for (kk in 1:length(spade42do)){
								table.list.nr <- table.list.nr + 1
								if (lvl == "")
									sheet.names[table.list.nr] <- paste("Men", substring(spade42do[kk], 4))
								else
									sheet.names[table.list.nr] <- 
										paste("Men", substring(spade42do[kk], 4), lvl)
								
								table.list[[table.list.nr]] <- f.sg.table.one (
									HIps = HI_men[, c("age", spade42do[kk])],
									age.classes = ageCL, EAR = SP.EAR.men, AI = SP.AI.men, UL = SP.UL.men, 
									prb = prb, n.prb = n.prb, n.EAR = n.EAR,	n.AI = n.AI, n.UL = n.UL, 
									res = table.tmp,	spade.output.path = spade.output.path, 
									output.name = flnm, 
									level.name = paste("Men", substring(spade42do[kk], 4), lvl))
							}
					} # end if (fun.name == "spade4") for Men
				}
				#
				# Table for women
				#
				if ((lvl == "") || match(paste0("women&", lvl), nms.HI.split, 0) > 0) {
					table.list.nr <- table.list.nr + 1
					if (lvl == ""){
						sheet.names[table.list.nr]  <- 
							ifelse(fun.name == "spade4", "Women HI", "Women")
					} else {
						sheet.names[table.list.nr] <- 
							ifelse(fun.name == "spade4", 
								paste("Women HI", lvl) , paste0("Women ", lvl))
					}
					
					
					if (only.sex)
						HI_women <- HI.split[["women"]]
					else if (nm == "sex") 
						HI_women <- HIsex.split[["women"]]
					else
						HI_women <- do.call(rbind, list(HI.split[[paste0("women&", lvl)]])) 
					
					table.list[[table.list.nr]] <- 	f.sg.table.one (HIps = HI_women,
						age.classes = ageCL, prb = prb, EAR = SP.EAR.women, AI = SP.AI.women,	
						UL = SP.UL.women, n.prb = n.prb,	n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
						res = table.tmp, spade.output.path = spade.output.path, 
						output.name = flnm,	level.name = lvl.f)
					
					if (fun.name == "spade3"){
						main.sheet <- sheet.names[table.list.nr]
						sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[1, "nms"])
						
						for (kk in 2:nrow(sp3tabs)){
							table.list.nr <- table.list.nr + 1
							sheet.names[table.list.nr] <- paste0(main.sheet, sp3tabs[kk, "nms"])
							
							HI_totWm <- HI_women[, c("age", sp3tabs[kk, "col.name"], "users", "sex")]
							if (sp3tabs[kk, "sel.sr"] > -1)
								HI_totWm <- HI_totWm[HI_totWm[, "users"] == sp3tabs[kk, "sel.sr"], 1:2]
							
							table.list[[table.list.nr]] <- f.sg.table.one (HIps = HI_totWm,
								age.classes = ageCL, prb = prb, EAR = SP.EAR.women, AI = SP.AI.women,	
								UL = SP.UL.women, n.prb = n.prb,	n.EAR = n.EAR, n.AI = n.AI, 
								n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,	
								output.name = flnm,	level.name = lvl.m)
						}
					} # end if (fun.name == "spade3") for women
					
					if (fun.name == "spade4"){					
						# 20220822 new handling all tables of f.spade4 for Total / Men / Women
						if(length(spade42do) > 0)					
							for (kk in 1:length(spade42do)){
								table.list.nr <- table.list.nr + 1
								sheet.names[table.list.nr] <- 
									paste ("Women", substring(spade42do[kk], 4), lvl)
								
								table.list[[table.list.nr]] <- f.sg.table.one (
									HIps = HI_women[, c("age", spade42do[kk])],
									age.classes = ageCL, EAR = SP.EAR.women,	AI = SP.AI.women,
									UL = SP.UL.women,		prb = prb, n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI, 
									n.UL = n.UL, res = table.tmp,	spade.output.path = spade.output.path, 
									output.name = flnm, 
									level.name = paste("Women", substring(spade42do[kk], 4), lvl))
							}
					} # end if (fun.name == "spade4") for women
					
				}		
			}
		}
		
		# 20220913: remove white spaces at the end of a name (for sheet names)	
		sheet.names <- trimws(sheet.names)
		if (!bootstrap.ok & is.null(boot.dt.name)){
			for (ii in 1:length(sheet.names)){
				addWorksheet(wb.HI, sheet = sheet.names[ii])
				writeData(wb.HI, sheet = sheet.names[ii],	
					table.list[[ii]], rowNames = TRUE, colNames = TRUE)
			}
			
			setColWidths(wb.HI, sheet = "Info", 
				cols = c(1,2), widths = c(25,50))
			writeData(wb.HI, sheet = "Info", 
				x = t(cbind(info.df, data.frame(End_time = date()))),	
				colNames = FALSE, rowNames = TRUE)	
			# Coloring the headers in sheet Info
			lst <- match(c("FUNCTION", "MODEL", "DATA", "REPORT", "OUTPUT"), 
				names(info.df), nomatch = -1)
			headerSt <- createStyle(fontColour = "#FFFF00", bgFill = "#003366")
			
			for (kk in lst)
				conditionalFormatting(wb.HI, sheet = "Info", cols = 1:2, 
					rows = kk,	rule = "",		style = headerSt, type = "contains")
			
			addStyle(wb.HI, sheet = "Info", style = createStyle(wrapText = TRUE, 
					border = c("left", "top",	"right", "bottom"), borderColour = "#003366", 
					borderStyle = "thin", valign = "center", fgFill = "#FFFFFA"),
				rows = 1:(1 + ncol(info.df)), cols = 1:2, gridExpand = TRUE, stack = TRUE)
			
			if (!is.null(DRI.dataframe)) {
				addWorksheet(wb.HI, sheet = "Dietary Reference Intakes")
				writeData(wb.HI, sheet = "Dietary Reference Intakes", 
					x = DRI.dataframe, colNames = TRUE, rowNames = FALSE)	
			}
			
			f.add.sessionInfo(wb.HI)
		}
		
		names(table.list) <- sheet.names
		
		if (!bootstrap.ok & is.null(boot.dt.name)) {
			saveWorkbook(wb.HI, file = e.flnm, overwrite = TRUE)	
			rm(wb.HI)
			if (verbose){
				f.print.table.list(table.list, 
					dgts.distr = dgts.distr, dgts.dri = dgts.dri, n.prb = n.prb, 
					verbose = verbose, wh2print = wh2pr)
			}
		} else {
			boot.list[[ii]] <- list(age.class.name = nms.agecl[[ii]], 
				INFO.df = info.df, n.tables = table.list.nr,	sheet.names = sheet.names, 	
				table.list = table.list)
		}
		# Use flnm, made in this for loop over the ageclass types
		if ( !bootstrap.ok & is.null(boot.dt.name) ){
			save("table.list", file = paste0(spade.output.path, "/", 
					SPADE.FOLDERS[4],	"/",	flnm, "_table.bin"))
		}
	} # End of for-loop age.class.types
	
# return the list of output tables "boot.list" for the bootstrap
	if (bootstrap.ok || (!bootstrap.ok & !is.null(boot.dt.name))){
		return(boot.list)
	}
	
	rm.exist(c("spade.dt.ia",	"spade.dt.if", "spade.dt.pop", "spade.dt.pred"))
	
	if (!bootstrap.ok & is.null(boot.dt.name)){
		f.catSink(paste(
				"\nConfidence intervals:",
				"\n 1)  check first the plots and logbooks",
				"\n 2)  next use f.spade.subgroups.bootstrap.\n"), wh = wh2pr)
		f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
		rm.exist(c(".Last_spade", ".MESSAGE_FOLDERS", "SP.AI.men", "SP.AI.women",
				"SP.EAR.men", "SP.EAR.women", "SP.UL.men", "SP.UL.women",
				"spade.dt.ia", "spade.dt.ia", "spade.dt.pop", "spade.dt.pred", "spade_INFO", 
				"LOGBOOK.flnm", "DETAILS.flnm",		ls(pat = output.name, pos = 1), 
				"SPADE.FOLDERS", "info_list", ls(pat = "data_lbl", pos = 1),
				ls(pat = "dt.nwb", pos = 1), "backtrans.par", "dt.split.su"))
	}
	gc()
	return(invisible())
}