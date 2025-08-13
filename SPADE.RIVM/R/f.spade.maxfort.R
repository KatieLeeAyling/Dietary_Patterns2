#' This function estimates the free space available for voluntary fortification 
#' and/or dietary supplements and estimates the maximum fortification level 
#' for food and/or maximum dosage for dietary supplements for several scenarios
#' 
#' @description 
#' Intakes of vitamins or minerals below the tolerable upper intake level 
#' (\code{UL}) are proposed to be safe for the whole population. The \code{UL}
#' is set, by e.g. EFSA, for several vitamins and minerals separate for 
#' different age-gender groups. In addition to vitamins and minerals naturally 
#' present in foods, these compounds may also be added to foods (fortification) 
#' or consumed via dietary supplements. To make sure that the total intake of 
#' vitamins/minerals will remain below \code{UL} for large part of the 
#' population, authorities may (legally) set maximum levels for fortification 
#' and/or dietary supplements. This function estimates the free space available 
#' for (voluntary) fortification and/or dietary supplements, by subtracting the 
#' current vitamin/mineral intake from basic food (i.e. non voluntarily 
#' fortified foods) from the \code{UL}. In addition, this function estimates the 
#' maximum fortification level (per 100 kcal) and/or maximum dosage for 
#' dietary supplements. These maximum levels are interrelated. The free space 
#' is split in two, so there is a 'free space for fortification' and a 
#' 'free space for dietary supplements'. 
#' The 'free space for dietary supplements' can be used to set a maximum dosage 
#' for dietary supplements.  The 'free space for fortification' will be divided 
#' over a fraction of the energy intake (assumed to be maximally fortified in 
#' future) to get a maximum fortification level per 100 kcal.
#' 
#' @param frml.ia.multi (vector of) formula(s) for the intake amounts of a
#'          vitamin of mineral from basic foods, for \strong{one source} 
#'          \code{frml.ia.multi = salt ~ fp(age)} and 
#'          for \strong{multiple sources} 
#'          \code{frml.ia.multi = c(salt_1 ~ fp(age), salt_2 ~ fp(age))}
#' @param frml.if.multi (vector of ) formula(s) for intake frequency of a 
#'          vitamin or mineral from basic foods of one or more sources 
#'          \strong{one source} \code{frml.if.multi = salt ~ cs1}  
#'          (constant line) OR \code{frml.if.multi = salt ~ cs(age)} and for 
#'          \strong{multiple sources} 
#'          \code{frml.if.multi = c(salt_1 ~ cs(age), "no.if")} 
#' 
#' @param frml.ia.Emargarine        \strong{?? weg of toch behouden}
#' @param frml.ia.Enever.margarine  \strong{?? weg of toch behouden}
#' @param frml.if.Enever.margarine  \strong{?? weg of toch behouden}
#' 
#' @param frml.ia.never formula for the intake amounts of a vitamin or mineral 
#'           from basic foods in the function \code{f.spade.neverusers} which is 
#'           called by \code{f.spade4}
#' @param frml.if.never  formula for the intake frequencies of a vitamin or 
#'           mineral from basic foods in the function \code{f.spade.neverusers} 
#'           which is called by \code{f.spade4}
#' @param neveruser.name string with variable (column name in \code{data}) name, 
#'           indicating the never-consumers with values for users/neverusers
#' @param neveruser.index an integer indicating the never-consumers in
#' '         everuser.name
#' @param correct.neverusers a number to indicate what to do with neverusers 
#'           with pos. intake
#'           \code{0} (at default), check  and stop if neverusers with pos. int.
#'           \code{1} = correct.neverusers, i.e. change neverusers in users 
#'                      if positive intakes and give all neverusers a zero HI
#'           \code{2} = do nothing and give all neverusers a zero HI
#' 
#' @param frml.ia.supp	formula, defines which supplement to model for the
#'           intake amounts (ia) part (see manual for detailed information)
#' @param frml.if.supp formula, defines which supplement to model for the
#'           intake frequencies (if) part (see manual for detailed information)
#' @param supp.user.name string with the name of the column to identify 
#'           neversupplement-users, indicated by a \code{zero} (\code{0}), 
#'           and supplement users, indicated with a  \code{one} (\code{1}).
#' @param only.supp.users.ok logical, tells SPADE if the data should be split
#'           into a supplement-users part and the neversupplement-users part. 
#'           Default \code{only.supp.users.ok = FALSE}, so the data will be 
#'           split.
#' 
#' @param frml.ia.energy formula for daily energy intake, since this almost 
#'          always positive, only \code{frml.ia.energy} is needed and not 
#'          \code{frml.if.energy}  is not needed
#' 
#' @param UL.name the name of the column in the data with the upper limit for
#'           the intakes 
#'           (\emph{upper limit for the total of food and supplements}).
#' @param MaxFortLevel numeric, maximumn level of fortification per 100 Kcal
#'           \emph{take the right units in your data, i.e. kilogram or liter}, 
#'           e.g. for vitamin D MaxFortLevel = 4.5.
#'           Attention: MaxFortLevel is only used in the first 
#' @param MaxDosaSupp.name the name of the column in the data with the 
#'           maximum dosage for dietary supplements. If habitual intake of 
#'           current supplement intake is used, this value is not needed. 
#'           Further, if all 'free space' is for voluntary fortification, 
#'           this value is \code{0}.
#' @param fraction.energy a numerical variable/vector that inidcates the 
#'           fraction of the habitual energy intake, that will be available 
#'           for the fortification in future (specific for sex and age (groups)).
#'           Default = NULL, this means not used 
#' @param compound.name string, since \code{f.spade.maxfort} uses several 
#'           models with different variable names for the sources the function 
#'           needs also one overall name, the \code{compound.name}. This name 
#'           is needed for the SPADE output name. Since \code{compound.name} is 
#'           used in the output name, it may not contain any dot. 
#'           \code{compound.name} is \emph{not} used in this function for the 
#'           omparision with an \code{EAR} or \code{UL}.
#' 
#' @param data data a SPADE data frame, with three mandatory columns 
#'           \code{id}, \code{sex} and \code{age} 
#'           (manual, section 3.1). \bold{the name of this data
#'           object may not contain dots but underscores are allowed to 
#'           provide consistent SAS output file names.}
#' @param min.age an integer, indicating the minimum age in the analysis,
#'           see the manual for more detailed information of the arguments of
#'           \code{f.spade}.
#' @param max.age numeric, maximum age for the analysis
#' @param sex.label string with defines the gender to be analysed, 3 options
#'           sex.label = "male"/"men", sex.label = "female"/"women", 
#'           sex.label = "both"
#'           In the dataset sex = 1 means men/male and sex = 2 means 
#'           women/female
#' @param seed integer to set the .Random.seed (default NULL)
#' @param lambda value for the Box Cox transformation. Default = NULL, which
#'           means that \code{lambda} will be estimated with results 
#'           approximately the MLE estimator.
#' @param weights.name a string with the name of the data column which 
#'            contains the normalized survey weights; default NULL, 
#'            no weighting in the analysis (see manual for further information).
#'            \strong{The actual version of \code{f.spade} assumes that 
#'            there are survey weights and that they include age. See the manual 
#'            chapters of \code{f.spade}} (default = NULL).
#' @param dt.pop data frame with ages and the numbers for male and female in the
#'           population. These numbers are usually not needed if there survey
#'           weights are used which include also age.
#' @param n.ppa an integer, indicating the number of pseudo persons to be 
#'           generated per individual in the data to construct a sample
#'           representative for the population. Default \code{n.ppa = 100}.
#' @param spade.output.path string, indicating the path for the SPADE output,
#'           i.e. txt and pdf files (see manual \code{f.spade}
#' @param output.name string indicating the first part of the ouput name
#'           default = NULL, which generates automatically the output names
#'           (see the manual of \code{f.spade})
#' @param age.classes integer vector, defines the age classes for the report
#'           age classes 1-7 8-18 18-30 are defined as
#'           \code{age.classes = c(0, 7, 18, 30)}. 
#'           Default \code{age.classes = NULL} gives for each age class
#'           the habitual intake distribution percentiles etc.
#' @param prb the percentiles/quantiles of the habitual intake distribution 
#'           to be reported in the output table
#' @param dgts integer indicating the number of digits in the model outcomes
#'           default dgts = 3 (see also section 4.3.5 of the manual)
#' @param dgts.distr integer, (default = 0) digits in percentiles
#'           (see also the manual)
#' @param verbose boolean indicating if output should be printed,
#'           \code{verbose = TRUE} or not \code{verbose = FALSE}
#' @param plot.dev allowed values are \code{ {0, 1, 2, 3, 4}} and they define
#'           the way SPADE reports the graphical output (plots), 
#'           default \code{plot.dev = 4} saves graphical output in one PDF-file 
#'           in folder \code{spade.output.path/1_plots}, 
#'           \code{plot.dev = 0} means no graphical output, 
#'           \code{plot.dev = 1} means graphical output send to distinct 
#'              graphical windows in R
#'           \code{plot.dev = 2} and \code{plot.dev = 3} send graphical output 
#'              in distinct jpg-files and wmf files (in\code{spade.output.path}) 
#' @param colours.ok logical, defines to use colours, default 
#'           \code{colours.ok = TRUE}. \code{colours.ok = FALSE} means only
#'               greyscale e.g. for publications,
#' @param outlier.ok logical, possibility to check for potential outliers in 
#'           the intake amounts. At default \code{outlier.ok = FALSE} means
#'           no outlier detection. For outlier detection 
#'            \code{outlier.ok = TRUE}, records of potential outliers are 
#'           present in the data. However, the results are presented with the 
#'           outliers included, i.e. the user should omit by hand the outliers.
#' @param automatic.ok logical,  at default \code{automatic.ok = TRUE}, 
#'           which runs \code{f.spade} at once. Choose 
#'           \code{automatic.ok = FALSE}, to run \code{f.spade} step-by-step; 
#'           press to continue after each step.
#' @param fun.name, string, internal variable with the function name from which
#'           \code{f.spade} or one of the other user functions is called. 
#'           Default \code{fun.name = "f.spade"}. \code{f.spade} works 
#'           differently if it is called from itself or from other SPADE 
#'           functions.
#' @param save.last.spade.ok boolean, default FALSE, indicating of .Last_spade
#'           should be removed or save in .Last_spade. This option is added on 
#'           20240116 to allow the SCENARIO developpers to show the QQ-plot of 
#'           the mfp residuals and a plot of the residuals against age as a 
#'           check for the fit of scenarios.
#' @param subgroups.ok boolean, indicating if \code{f.spade.maxfort} is called
#'           by \code{f.spade.subgroups}  or not, 
#'           default \code{subgroups.ok = FALSE}
#' @param bootstrap.ok boolean of \code{f.spade.maxfort} is ran under 
#'           bootstrap, default\code{bootstrap.ok = FALSE}
#' @param boot3.ok boolean as \code{bootstrap.ok} used in \code{f.spade3}
#' @param boot.dt.name default NULL, is needed in the first call in 
#'           \code{f.spade.bootstrap}: here \code{bootstrap.ok = FALSE}, but the 
#'           results of \code{f.spade} should be the resulting table of the
#'           first run in \code{f.spade.bootstrap}
#' @param norm.ok (default \code{TRUE}) use the given norm Only in the call to 
#'           \code{f.spade} in \code{f.spade3} in the call to 
#'           \code{f.spade norm.ok = FALSE} to avoid the use of the norms at 
#'           the wrong place 
#' 
#' @details 
#' This function is able to estimate the maximum dosage for dietary supplements
#' OR the maximum fortification level for addition to foods. 
#' As these maxima are interrelated, if the maximum dosage for dietary 
#' supplements is estimated, the maximum fortification level is an input 
#' parameter and vice versa. 
#' For the fortification of food, the maximum fortification level is calculated
#' as a quantity per 100 kcal. Therefore, it is important that the user put all 
#' variables about intakes of a compound and energy in the right dimension 
#' in data set \code{data}.
#' 
#' Since energy is involved in the calculations, which can be correlated with
#' the compound of interest, it is important to know that SPADE is \emph{not} 
#' yet able to take correlations between the compound and energy into account. 
#' 
#' Before we describe the computational steps and formulas, we will give a 
#' description of some of the terms used in the formulas below.
#' 
#' \eqn{UL} is the tolerable upper intake level for the compound 
#' (vitamin/mineral) under study and this tolerable upper intake level can 
#' vary for gender and age. Therefore, this information should be available 
#' in \code{data} in column \code{UL.name}.
#' 
#' \eqn{MaxFortLevel} this variable can be used in two ways. 
#' In case of the estimation of the maximum dosage in a supplement,
#' \eqn{MaxFortLevel} will be a given value so
#' that the maximum dosage for the supplement can be estimated. 
#' In case of the calculation of the maximum fortification level, 
#' \eqn{MaxFortLevel} has to be estimated (Cases 3.2 and 3.3, below, and will
#' become a column in the pseudo sample, called 
#' \code{maxfortFood.MaxdosaSupp} and \code{maxfortFood.HI.supp}, respectively, 
#' depending on using a maximum dosage for dietary supplements, or taking into 
#' account the current intake from dietary supplements).
#' 
#' \eqn{MaxDosaSupp} this variable can be used in two ways. 
#' In case of the estimation of the daily maximum dosage intake, 
#' \eqn{MaxDosaSupp} has to be estimated and MaxForLevel will be a (by the user)
#' given constant.
#' In case of the calculation of the maximum fortification level, 
#' \eqn{MaxDosaSupp} will be used in case 3.2 as the maximum dosage for 
#' supplements (depending on age and sex) and is given in \code{data} with
#' column name defined in \code{MaxDosaSupp.name}.
#' 
#' \eqn{fraction.energy} 	is the fraction of the habitual energy intake, that 
#' at maximum may and will be consumed (in future) as foods fortified with the 
#' compound (vitamin/mineral) under study. \eqn{fraction.energy} has to be 
#' positive (>0), with maximum equal to 1. If \eqn{fraction.energy = 1},  
#' the total energy intake may be consumed as fortified with the compound 
#' under study. This fraction can be user dependent (age, sex)
#' and has to be a column in the data object called \code{fraction.energy}.
#' 
#' \eqn{HI.food} is the sum over all HI's of the \emph{food sources} in the 
#' multiple part and in the neverconusmers part.So the HI intakes from 
#' supplements, \code{HI.supp} are not included. The values are estimated by 
#' function \code{f.spade4} in SPADE.RIVM and will be result in column 
#' \code{HI.food} in the pseudo sample.
#' 
#' \eqn{freeSpace} is the \emph{total space} that is available for additional 
#' intake from dietary supplements or fortified foods until the \code{UL} is 
#' reached, where \code{UL} is sex/age dependent. Since the free space is 
#' calculated per pseudo-person, column \code{freeSpace} is calculated as
#' 
#' \eqn{freeSpace = UL - HI.food}.
#' 
#' There are 2 computational steps in the procedure to estimate the
#' free available space. These steps are
#' \itemize{
#'   \item{\strong{step 1}  }{Estimate the habitual intakes per pseudo person 
#'      of a compound (vitamin/mineral) from basic food (using the appropriate 
#'      model e.g. from one source, from multiple sources, 
#'      including never-consumers).}
#'   \item{\strong{step 2}  }{Estimate the free space for each pseudo person.}
#' }
#'
#' This free space is part of the formulas to estimate the maximum dosage for 
#' dietary supplements (case 3.1) or to estimate the maximum fortification 
#' level for addition of vitamin/mineral to foods (case 3.2 and 3.3).
#' 
#' The three cases are
#' 
#' \strong{Case 3.1:}
#' 
#' \eqn{MaxDosaSupp = 
#'    freeSpace - MaxFortLevel * fraction.energy * HI.energy / 100}
#' 
#' where \eqn{MaxDosaSupp} is the maximum daily dosage for dietary supplements, 
#' where a \emph{negative MaxDosaSupp value} means \emph{no space available}.
#' So \eqn{MaxDosaSupp} is the total free space minus the the maximum amount 
#' dedicated for the voluntary food fortification,  where 
#' \eqn{ MaxFortLevel} is a given constant depending on the compound and
#' \eqn{fraction.level} can be varied by the user.
#' 
#' 
#' \strong{Case 3.2:}
#' 
#' \eqn{maxfortFood.MaxdosaSupp = 100 * (freeSpace - MaxdosaSupp) / 
#'         (fraction.energy * HI.energy)}
#' 
#' In this case the maximum fortification level is calculated assuming a 
#' specific maximum daily dosage from dietary supplements, given by the user
#' in \code{data} in column, named \code{MaxDosaSupp}. This maximum daily 
#' dosage can be different for age-gender groups.
#' 
#' First the free space is calculated \eqn{freeSpace = (UL-HI.food)}
#' Second the free space for voluntary food fortification is calculated 
#' (free space-MaxdosaSupp), where MaxdosaSupp is the maximum daily dosage of the 
#' compound from food supplements. This is not based on the current intake, 
#' but (proposed) (legal) maximum amount.
#' Third the free space for voluntary food fortification is divided over a 
#' fraction (fraction.energy) of the energy intake (HI.energy)  that, 
#' at maximum, may and can be fortified in future. 
#' As the maximum fortification level (maxfortFood.MaxdosaSupp) is expressed 
#' per 100 kcal, the outcome in the third step is multiplied with 100.
#' 
#' \strong{Case 3.3:}
#' 
#' \eqn{maxfortFood.HI.supp = 100 * (freeSpace - HI.supp) / 
#'         (fraction.energy * HI.energy)}
#' 
#' In this case the maximum fortification level is calculated taking into 
#' account the current intake from dietary supplements. 
#' 
#' First the free space is calculated \code{UL-HI.food}.
#' 
#' Second the free space for voluntary food fortification is calculated 
#' \code{free space - HI.supp}, where code{HI.supp} is the current habitual 
#' intake from dietary supplements.
#' 
#' Third the free space for voluntary food fortification is divided over a 
#' fraction (\eqn{fraction.energy}) of the energy intake (\eqn{HI.energy)}  that, 
#' at maximum, may and can be fortified in future. 
#' As the maximum fortification level \code{maxfortFood.HI.supp} is expressed 
#' per 100 kcal, the outcome in the third step is multiplied with 100.
#' 
#' Volgende stukje nog wel bewaard maar kan misschien weg. Is voor later!
#' 
#' There is another, more complicated situation, where a part of
#' the available fortification space in food and energy is already occupied
#' by a maximum fortificated food source, e.g. margarine. The question is
#' how much free space is left for fortification of the other food sources, 
#' depending on the remaining energy intake. This case is not yet covered by 
#' and since this option is different from the other options it is added after 
#' the first three options (in the old software).
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#'  Still to do
#' @export
f.spade.maxfort <- function(frml.ia.multi, frml.if.multi, 
	frml.ia.never = NULL, frml.if.never = NULL, 
	neveruser.name = NULL, neveruser.index = NULL, correct.neverusers = 0,
	frml.ia.supp = NULL, frml.if.supp = NULL, supp.user.name = "user",	 
	only.supp.users.ok = FALSE,
	frml.ia.energy, UL.name = NULL,	MaxFortLevel = 4.5, 
	MaxDosaSupp.name = NULL, fraction.energy = NULL, compound.name,
	data, min.age, max.age, sex.label, seed = NULL, lambda = NULL, 
	weights.name = NULL, dt.pop = NULL, n.ppa = 400, 
	spade.output.path =	SPADE.OUTPUT.PATH, output.name = NULL,
	age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, dgts = 3, 
	dgts.distr = 0, verbose = TRUE, plot.dev = 4,	colours.ok = TRUE, 
	outlier.ok = FALSE, automatic.ok = TRUE, fun.name = "spade.maxfort",
	save.last.spade.ok = FALSE,	subgroups.ok = FALSE, bootstrap.ok = FALSE, 
	boot3.ok = FALSE, boot.dt.name = NULL, norm.ok = FALSE) {
	
#============================================================================
# author:  A.L.M. Dekkers PhD                           RIVM, 2014, March 28
# UPDATED: A.L.M. Dekkers and L. Tostrams               RIVM, February 2024
# rewritten from two earlier version by
# A.L.M. Dekkers and Janneke Verkaik-Kloosterman        RIVM, December 2024
#============================================================================
	R.ok <- FALSE
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
		csv = NULL, ia.method = NULL)
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)
	wh4compar <- wh2pr[["wh4compar"]] ; wh2pr <- wh2pr[["wh2pr"]]
	
	if (is.character(data)) {
		dt.name <- data
		dt.spade <- get(dt.name, pos = 1) }
	else {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt.spade <- data
	}
	
	data.comment <- paste0("(", comment(dt.spade), ")")
	assign("dt.spade", dt.spade, pos = 1)
	# Next two lines makes that the formula's with 1 formula are treated correctly
	# as lists
	frml.ia.multi <- c(frml.ia.multi)
	frml.ia.multi <- c(frml.ia.multi, frml.ia.energy)
	
	frml.if.multi <- c(frml.if.multi)
	frml.if.multi <- as.list(c(frml.if.multi, "no.if"))
	
	orig.dt.name <- dt.name 
	
	weights.name.orig <- weights.name
	weights.name <- f.set.weights(weights.name, data = dt.spade)
	dt.spade <- get("spade__data__with__weights", pos = 1)
	rm("spade__data__with__weights", pos = 1)
	
	if (!bootstrap.ok & is.null(boot.dt.name)){
		# NEW 2024 to make this function compatible with f.spade.multiple
		# i.e. same checks and construction of spade_INFO
		if (f.is.tibble(dt.spade))
			dt.spade <- as.data.frame(dt.spade)
		
		if (!is.null(dt.pop))
			dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
		else
			dt.pop.name <- NULL
		
		frml_list <<- frml_list <- f_check_arguments(fun.name = fun.name, 
			frml.ia.multi  = frml.ia.multi, # this is a list of formulas
			frml.if.multi  = frml.if.multi, # this is a list of formulas
			frml.ia.energy = frml.ia.energy, 
			frml.ia.never     = frml.ia.never, 
			frml.if.never      = frml.if.never, 
			neveruser.name     = neveruser.name, 
			neveruser.index    = neveruser.index, 
			correct.neverusers = correct.neverusers,
			frml.ia.supp         = frml.ia.supp, 
			frml.if.supp         = frml.if.supp, 
			supp.user.name       = supp.user.name,	 
			only.supp.users.ok   = only.supp.users.ok,
			UL.name              = UL.name,  
			MaxFortLevel         = MaxFortLevel, 
			MaxDosaSupp.name     = MaxDosaSupp.name,
			fraction.energy      = fraction.energy,
			compound.name        = compound.name)
		
		info_list <<- f_check_data("f.spade.maxfort", 
			frml_list = frml_list,	data = dt.spade, name.data.orig = dt.name, 
			min.age = min.age, max.age = max.age, sex.label = sex.label,	
			weights.name = weights.name, fun.name = fun.name,	verbose = FALSE, 
			data.comment = data.comment)
		
# todo_list is needed for special treatment
# last ... are for all one valued arguments to be set automatically to
# data.frame
		
		spade_INFO <<- spade_INFO <- f_make_spade_INFO("spade.maxfort", 
			main.fun.name = "f.spade.maxfort", 
			frml_list = frml_list,
			info_list = info_list, 
			todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
				weights.name.original = weights.name.orig,	dt.pop.name = dt.pop.name, 
				bootstrap.ok = bootstrap.ok, n.boot = NULL, n.ppa = n.ppa, seed = seed)
		)
		
		output.name <- f.set.output.name(fun.name = "spade.maxfort",
			dt.name = dt.name, y.var.name = compound.name, min.age = min.age, 
			max.age = max.age, sex.label = sex.label, output.name = output.name,
			bootstrap.ok = FALSE)
		
		spade_INFO <<- cbind(get("spade_INFO"), data.frame(output_name = output.name))
		
		DETAILS.flnm <<- DETAILS.flnm <- paste0(spade.output.path, "/",
			SPADE.FOLDERS[2], "/", output.name, "_details.txt")
		LOGBOOK.flnm <<- LOGBOOK.flnm <- paste0(spade.output.path, "/",
			SPADE.FOLDERS[2], "/", output.name, "_logbook.txt")
		
		SPADE.version <- packageVersion("SPADE.RIVM")
		SPADE.date <-  packageDate("SPADE.RIVM")
		f.catSink(paste0(
				"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
				"\nData used          : ", dt.name, "  (version ", comment(dt.spade), ")\n"), 
			append = FALSE, where2print = wh2pr)
	}
	#
	# orig.data is needed for making HIpsample.maxfort (backtrans.nr = 4) 
	#           with 1 line per participant. This data frame will be 
	#           used to make the predictions in f.spade4 
	#           (avoiding another argument in the call to f.spade4) 
	#
	orig.data <- f.select(dt.spade, 
		min.age = min.age, max.age = max.age, sex.label = sex.label)
	if (!is.null(weights.name.orig))
		v2select <- c("id", "age", "sex", weights.name.orig, UL.name, 
			MaxDosaSupp.name)
	else 
		v2select <- c("id", "age", "sex", UL.name, MaxDosaSupp.name)
	if (!is.na(match("formula.ia.never", names(spade_INFO))))
		v2select <- c(v2select, neveruser.name)
	if (!is.na(match("formula.ia.supp", names(spade_INFO))))
		v2select <- c(v2select, supp.user.name)
	
	HIpsample.maxfort <- as.data.frame(unique(orig.data[, v2select]))
	# attention: weights.name is weights.name.orig, but we work with 
	# spade.weights so change this
	if (!is.null(weights.name.orig)){
		names(HIpsample.maxfort)[names(HIpsample.maxfort) == weights.name.orig] <-
			weights.name
	}
	HIpsample.maxfort <<- HIpsample.maxfort # needed in f.spade4
	rm("orig.data")

	#
	# Part 1   Calculation of HI.food, HI.supp and HI.energy 
	#	
	res.maxf <- f.spade4(frml.ia.multi = frml.ia.multi, 
		frml.if.multi = frml.if.multi, frml.ia.never = frml.ia.never,
		frml.if.never = frml.if.never, neveruser.name = neveruser.name, 
		neveruser.index = neveruser.index,		correct.neverusers = correct.neverusers,
		frml.ia.supp = frml.ia.supp, frml.if.supp = frml.if.supp, 
		supp.user.name = supp.user.name, only.supp.users.ok = only.supp.users.ok,
		compound.name = compound.name, extra.output.tables = NULL,	
		data = dt.name, min.age = min.age,	max.age = max.age, sex.label = sex.label, 
		seed = seed, lambda = lambda, weights.name = weights.name.orig,	
		dt.pop = dt.pop, n.ppa = n.ppa, spade.output.path = spade.output.path, 
		output.name = output.name,	age.classes = age.classes,	prb = prb, 
		dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri,
		verbose = verbose, plot.dev = plot.dev, colours.ok = colours.ok, 
		AS.ok = FALSE, outlier.ok = FALSE, automatic.ok = TRUE, 
		fun.name = "spade.maxfort", subgroups.ok = subgroups.ok, 
		bootstrap.ok = bootstrap.ok,	boot3.ok = boot3.ok, boot.dt.name = boot.dt.name, 
		save.last.spade.ok = save.last.spade.ok, backtrans.nr = 4)
	
	names(res.maxf)[names(res.maxf) == 
			paste0("HI_", spade_INFO$yvar.name.energy)] <-	"HI.energy"
	food.names <- unique(strsplit(spade_INFO$yvar.names, " / ")[[1]])
	food.names <- food.names[food.names != spade_INFO$yvar.name.energy]
	if (!is.null(frml.ia.never))
		food.names <- food.names[ food.names != all.vars(frml.ia.never)[1] ]
	if (!is.null(frml.ia.supp)){
		food.names <- food.names[ food.names != all.vars(frml.ia.supp)[1] ]
		names(res.maxf)[names(res.maxf) == 
				paste0("HI_", all.vars(frml.ia.supp)[1])] <-	"HI.supp"
	}
	#	
	# Now construct column Total_food
	#
	if (length(food.names) == 1)
		res.maxf["HI.food"] <- res.maxf[, paste0("HI_", food.names)]
	else
		res.maxf["HI.food"] <- 
			apply(res.maxf[, paste0("HI_", food.names)], 1, sum)
	#
	# Part 2a  Calculation of free_space
	# 
	#   free_space = UL - HI.food
	#  
	res.maxf["freeSpace"] <- res.maxf[, UL.name] - res.maxf[, "HI.food"]	
	
	if (!is.null(fraction.energy)){
		frac.txt <- as.character(100 * fraction.energy)
		n.frac.energy <- length(fraction.energy)
		
		tmp.res <- data.frame(matrix(-1, ncol = 3 * n.frac.energy, nrow = nrow(res.maxf)))
		names(tmp.res) <- paste0(
			rep(c("maxDosaSupp_", "maxfortFood.MaxdosaSupp_", "maxfortFood.HI.supp_"), 
				times = n.frac.energy), rep(frac.txt, each = 3))
		res.maxf <- cbind(res.maxf, tmp.res)
		
		for (ii in 1:n.frac.energy){
			fracE <- fraction.energy[ii]
			#
			# Part 2b  Calculation of maxDosaSupp, where
			#
			#          maxDosaSupp = free_space - MaxfortLevel * fraction.energy.HI/100
			res.maxf[, paste0("maxDosaSupp_", frac.txt[ii])] <- 
				res.maxf[, "freeSpace"] - MaxFortLevel * fracE  * res.maxf[, "HI.energy"]/100
			#
			# Part 2c   Calculation of maxfortFood.MaxdosaSupp, where
			#
			#           maxfortFood.MaxdosaSupp = 100∗(freeSpace − MaxdosaSupp_byUSER) / 
			#                                     (fraction.energy * HI.energy)
			#
			#  MaxdosaSupp_byUSER = res.maxf[, MaxDosaSupp.name]
			#
			res.maxf[, paste0("maxfortFood.MaxdosaSupp_", frac.txt[ii])] <- 
				100 * (res.maxf[, "freeSpace"] - res.maxf[, MaxDosaSupp.name]) / 
				(fracE * res.maxf[, "HI.energy"])
			#
			# Part 2d   If supplements involved: calculation of maxfortFood.HI.supp, where
			#
			#           maxfortFood.MaxdosaSupp = 100∗(freeSpace − MaxdosaSupp_byUSER) / 
			#                                     (fraction.energy * HI.energy)
			if (!is.null(frml.ia.supp)){
				res.maxf[, paste0("maxfortFood.HI.supp_", frac.txt[ii])]<- 
					100 * (res.maxf[, "freeSpace"] - res.maxf[, "HI.supp"]) /
					(fracE * res.maxf[, "HI.energy"])
			}
		}
		
	}
	rm.exist(c("DETAILS.flnm", "dt.spade", "LOGBOOK.flnm", "SPADE.FOLDERS" ))
	return(res.maxf)
}