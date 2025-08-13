#' Function for the multiple-part model
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param backtrans.nr NULL, is only needed for compatibility in 
#'                     f.spade.bootstrap with f.spade and f.spade3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spade4 <- function (frml.ia.multi = NULL, frml.if.multi = NULL,
	frml.ia.never = NULL, frml.if.never = NULL, neveruser.name=NULL, 
	neveruser.index = NULL, correct.neverusers = 1, 
	frml.ia.supp = NULL, frml.if.supp = NULL, supp.user.name = "user", 	
	only.supp.users.ok = FALSE,	compound.name, extra.output.tables = NULL,
	data, min.age, max.age, sex.label, seed = NULL, lambda = NULL,
	weights.name = NULL, dt.pop = NULL, n.ppa = 100, 
	spade.output.path = SPADE.OUTPUT.PATH, output.name = NULL,
	age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, 
	EAR.names = NULL, AI.names = NULL,	UL.names = NULL, norms.ok = TRUE,
	dgts = 3, dgts.distr = 0, dgts.dri = 1, verbose = TRUE, plot.dev = 4, 
	colours.ok = TRUE, AS.ok = FALSE, outlier.ok = FALSE, automatic.ok = TRUE, 
	fun.name = "spade4", subgroups.ok = FALSE, bootstrap.ok = FALSE, 
	boot3.ok = FALSE,	boot.dt.name = NULL, save.last.spade.ok = FALSE,
	ia.method = NULL, csv.output.path = NULL, backtrans.nr = NULL)
{
#=============================================================================
#  f.spade4
#=================
#  function consists of four parts
#  part 1 and 2: daily / episodically intakes => f.spade.multiple
#  part 3: intakes with never-consumers       => f.spade.neverconsumers
#  part 4: supplement intakes                 => f.spade.supplement
#
#	 AS.ok = TRUE(default) also the ADD-SHRINK approach is applied and
#          both the empirical cumulative distribution functions of AS and SA
#          (Shrink-Add) are plotted in one figure
#
#  NOTE: only BETA-BINOMIAL model implemented at August 20, 2012
#=============================================================================
#  August 2012: at most one part may be NULL 1-2 or 3 or 4
#  december 6, 2022: f.spade4 can now handle alo one part of the three
#                    parts: multiple / neverconsumers / supplements
#=============================================================================
	R.ok <- FALSE
	
	if (save.last.spade.ok){
		rm.exist(c(".last.spade.list", ".last.spade.list.gender"))
	}
	
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	clrs <- f.spade.clrs(colours.ok)
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)[["wh2pr"]]
	
	lambda.orig <- lambda
	weights.name.original <- weights.name
	
	if (exists(".Last_spade", where = 1, inher = FALSE))
		remove(".Last_spade", pos = 1)
	
	if (is.character(data)) {
		dt.name <- data
		dt.spade <- get(dt.name, pos = 1) }
	else {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt.spade <- data
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt.spade), ")") 
	
	if (f.is.tibble(dt.spade))
		dt.spade <- as.data.frame(dt.spade)
	
	if (is.null(frml.ia.multi))
		multi.part.ok <- FALSE
	else
		multi.part.ok <- TRUE
	if (is.null(frml.ia.never))
		never.consumer.part.ok <- FALSE
	else
		never.consumer.part.ok <- TRUE
	if (is.null(frml.ia.supp))
		supp.part.ok <- FALSE
	else
		supp.part.ok <- TRUE
	
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else
		dt.pop.name <- NULL
	
#
# start to make spade_INFO
# 
	if (fun.name == "spade4")
		if (!subgroups.ok & !bootstrap.ok & is.null(boot.dt.name)) {
			
			f.set.seed(seed = seed, verbose = FALSE)
			
			if (is.null(age.classes))
				age.classes <- (min.age-1):max.age
			# Check if highest age classes are <= max.age
			if (max.age < max(age.classes))
				age.classes <- c(age.classes[age.classes < max.age], max.age)
			# Check if lowest age classes are >=  min.age
			if (min(age.classes) < min.age)
				age.classes <- c(min.age-1, age.classes[age.classes > min.age-1])
			
			weights.name <- f.set.weights(weights.name, dt.spade)
			dt.spade <- get("spade__data__with__weights", pos = 1)
			rm("spade__data__with__weights", pos = 1)
			
			spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
				csv = csv.output.path, ia.method = ia.method)
			
			frml_list <- f_check_arguments("spade4", 
				compound.name = compound.name,
				frml.ia.multi = frml.ia.multi, frml.if.multi = frml.if.multi,
				frml.ia.never = frml.ia.never,	frml.if.never = frml.if.never, 
				neveruser.name = neveruser.name, 
				frml.ia.supp = frml.ia.supp, frml.if.supp = frml.if.supp,
				supp.user.name = supp.user.name, extra.output.tables = extra.output.tables)
			
			# Attention: info_list needed in f.spade.multiple
			info_list <<- info_list <-f_check_data(f.spade4, frml_list = frml_list, 
				data = dt.spade, name.data.orig = dt.name, min.age = min.age, 
				max.age = max.age, sex.label = sex.label,  fun.name = fun.name, 
				verbose = FALSE, data.comment = data.comment)
			
			#Attention: spade_INFO needed in f.spade.multiple
			spade_INFO <<- spade_INFO <- f_make_spade_INFO("spade4", 
				main.fun.name = "f.spade4",
				frml_list = frml_list,
				info_list = info_list, 
				todo_list = list(weights.name = weights.name.original, 
					age.classes = age.classes, seed = seed,
					dt.pop.name = as.character(substitute(eval(dt.pop)))[2],
					EAR.names = EAR.names, AI.names = AI.names, 	UL.names = UL.names,
					neveruser.index = neveruser.index, correct.neverusers = correct.neverusers),
				# next lines are the dots ...
				backtrans.nr = 2, bootstrap.ok = bootstrap.ok, n.boot = NULL,
				n.ppa = n.ppa, seed = seed, percentiles = prb)
			
#---------------------------------------------------------------------------
# Defining global output.name
#---------------------------------------------------------------------------
			output.name <- f.set.output.name(fun = "spade4", dt.name = dt.name, 
				y.var.name = compound.name, min.age = min.age, max.age = max.age,
				sex.label = sex.label, output.name = output.name, bootstrap.ok = FALSE)
			model.name <- paste0(output.name, "_model")
			table.name <- paste0(output.name, "_table")
			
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
			
			f.catSink("===  Start  f.spade4   ===\n", wh = 2:3)
			
			warn.off()
			on.exit(warn.on(), add = TRUE)
#
# Testing that all variables are numeric
#
			for (ii in 1:ncol(dt.spade))
				if (!is.numeric(dt.spade[,ii])){
					dt.spade[,ii] <- as.numeric(as.character(dt.spade[,ii]))
					f.catSink(paste(
							"\nf.spade.neverconsumers: ",
							"\n   ATTENTION:",names(dt.spade)[ii],"is set to numeric\n"), wh = wh2pr)
				}
			
			if (!automatic.ok)
				plot.dev <- 1
			if (plot.dev == 4) graphics.off()
			if (is.null(dt.spade))
				stop("f.spade : data.frame data is missing")
			
			dt.spade <- f.select(dt.spade, min.age = min.age, max.age = max.age, 
				sex = sex.label)
		} 
	
#-----------------------------------------------------------------------
# Extracting data.frame name, formula and variable names part multiple
#-----------------------------------------------------------------------
#
# Check if the given formula's are ok
#
	yvar.names <- unlist(strsplit(spade_INFO$yvar.names, " / "))
	
	if (multi.part.ok){
		n.frml.ia.multi <- length(frml.ia.multi)
		if (n.frml.ia.multi > 0)
			multi.yvar.names <- yvar.names[1:n.frml.ia.multi]
		else
			multi.yvar.names <- yvar.names[1]
	}	else{
		n.frml.ia.multi <- 0
		multi.yvar.names <- NULL
	}
#---------------------------------------------------------------------------
# Extracting formula and variable names part neverconsumers
# if never.consumer.part.ok == TRUE
#---------------------------------------------------------------------------
	if (never.consumer.part.ok){
		never.y.var.name <- all.vars(frml.ia.never)[1]
	} else
		never.y.var.name <- NULL
#---------------------------------------------------------------------------
# Extracting formula and variable names part supplements
#---------------------------------------------------------------------------
	if (supp.part.ok) 
		supp.var.name <- yvar.names[length(yvar.names)]
	else
		supp.var.name <- NULL		 	
	yvar.names <- unique(yvar.names) # no duplicates
	
	if (norms.ok){
		#----- START --- internal function definition --- --- ---
		# This function gets the names object and 
		#checks if compound.name is a column in names object
		f.get.dri <- function(name, compound.name){
			if (length(name) == 1)
				spade.dri <- get(name, pos = 1)
			else stop("f.spade4: internal function \"f.get.dri\" only one name allowed.")
			if (!is.na(match(compound.name, names(spade.dri))))
				spade.dri  <- spade.dri [, c("age", compound.name)]
			else {
				spade.dri  <- data.frame(age = 0:99, cmp = rep(NA, 100))
			}
			names(spade.dri)[2] <- compound.name
			return(spade.dri)
		}
		#----- END --- internal function definition --- --- ---
		if (!is.null(EAR.names))
			if (length(EAR.names) == 1){
				spade.EAR.1 <<- spade.EAR.1 <- f.get.dri(EAR.names, compound.name)
				EAR.names <- "spade.EAR.1"
			} else if (length(EAR.names) == 2){
				spade.EAR.1 <<- spade.EAR.1 <- f.get.dri(EAR.names[1], compound.name)
				spade.EAR.2 <<- spade.EAR.2 <- f.get.dri(EAR.names[2], compound.name)
				EAR.names <- c("spade.EAR.1", "spade.EAR.2")
			}	else stop("f.spade: only two EARs are allowed")
		if (!is.null(AI.names))
			if (length(AI.names) == 1){
				spade.AI <<- spade.AI <- f.get.dri(AI.names, compound.name)
				AI.names <- "spade.AI"
			} else stop("f.spade: only one AI is allowed")
		if (!is.null(UL.names))
			if (length(UL.names) == 1){
				spade.UL.1 <<- spade.UL.1 <- f.get.dri(UL.names, compound.name)
				UL.names <- "spade.UL.1"
			} else if (length(UL.names) == 2){
				spade.UL.1 <<- spade.UL.1 <- f.get.dri(UL.names[1], compound.name)
				spade.UL.2 <<- spade.UL.1 <- f.get.dri(UL.names[2], compound.name)
				UL.names <- c("spade.UL.1", "spade.UL.2")
			}	else stop("f.spade: only two ULs are allowed")
	}	
	
	# part.nr is the number of the spade4 part to be analysed, needed for
	# external plot names
	part.nr <- 1 # part.nr is the number of the spade4 part to be analysed
	
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# SHRINK then ADD                                            SHRINK then ADD
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
	if (length(yvar.names) > 1)
		f.catSink(paste(
				"\n     =========================================",
				"\n             Start SHRINK-ADD  analysis",
				"\n     =========================================\n\n"), wh = wh2pr)
#===================================================
# START MULTIPLE PART	
#===================================================	
	if (multi.part.ok) {
		f.catSink(paste(
				"\n========================================",
				"\n start multiple part",
				"\n========================================\n"), wh = wh2pr)
		part.multi <- f.spade.multiple(
			frml.ia = frml.ia.multi, frml.if = frml.if.multi, data = dt.name,
			min.age = min.age, max.age = max.age, sex.label = sex.label, seed = seed,
			weights.name =	weights.name.original,	prb = prb, plot.dev = plot.dev, 
			n.ppa = n.ppa,	EAR.names =	NULL, AI.names = NULL, 
			UL.names = NULL, dgts = dgts, dgts.distr = dgts.distr, 
			dgts.dri = dgts.dri, compound.name = compound.name, fun.name = "spade4",
			age.classes = age.classes, dt.pop = dt.pop, backtrans.nr = 4, 
			spade.output.path = spade.output.path, 	
			output.name = paste0(output.name, "_", part.nr),
			verbose = verbose,colours.ok = colours.ok, bootstrap.ok = bootstrap.ok,
			boot.dt.name = boot.dt.name, save.last.spade.ok = save.last.spade.ok)
		backtrans.par <- get("backtrans.par",pos = 1)
		part.nr <- part.nr + 1
	} else {
		part.multi <- NULL
		backtrans.par <- NULL
	}
	#==============
	# NEW 20240830: 
	# if (save.last.spade.ok) f.spade.multiple has written 
	# in the workdirectory file  "last.spade.multiple.RDS"
	#==============
#===================================================
# START NON-CONSUMERS PART	
#===================================================
	if (never.consumer.part.ok) {
		f.catSink(paste("\n========================================",
				"\n start never-consumers-consumers part",
				"\n========================================\n"), wh = wh2pr)
		part.never <- f.spade.neverconsumers(
			frml.ia = frml.ia.never, frml.if = frml.if.never, 
			neveruser.name = neveruser.name,	neveruser.index = neveruser.index,	
			correct.neverusers = correct.neverusers, data = dt.name, min.age = min.age,
			max.age = max.age, sex.label = sex.label, seed = seed, prb = prb,
			weights.name = weights.name.original, dt.pop = dt.pop, colours.ok = colours.ok,
			plot.dev = plot.dev, age.classes = age.classes, n.ppa = n.ppa,	
			EAR.names = NULL, AI.names = NULL,	UL.names = NULL,	
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri,	verbose = verbose,
			backtrans.nr = 4, fun.name = "spade4", spade.output.path = spade.output.path,	
			output.name = paste0(output.name, "_", part.nr),	subgroups.ok = FALSE, 
			bootstrap.ok = bootstrap.ok, save.last.spade.ok = save.last.spade.ok)
		last.spade <- get(".Last_spade", pos = 1)
		part.nr <- part.nr + 1
		
		if (save.last.spade.ok)
			saveRDS(last.spade, "last.spade.never.RDS")
		
		if (is.null(backtrans.par)) {
			backtrans.par <- matrix(c(last.spade$lambda,	last.spade$var.inner.ia,	
					last.spade$var.between.ia),ncol=1)
			dimnames(backtrans.par) <- list(c("lambda","var.inner","var.between"),
				never.y.var.name)
		} else {
			backtrans.par <-cbind(backtrans.par,c(last.spade$lambda,
					last.spade$var.inner.ia,	last.spade$var.between.ia))
			dimnames(backtrans.par)[[2]][ncol(backtrans.par)] <- never.y.var.name
		}
	} else 
		part.never <- NULL
	if (!is.null(backtrans.par)){
		backtrans.par <- rbind(backtrans.par, 
			round(backtrans.par[2,] / backtrans.par[3,], 1))
		rownames(backtrans.par)[4] <- "ratio inner/between"
	}
#===================================================, 
# START SUPPLEMENT PART (only supplement)
#===================================================
	if (supp.part.ok) {
		f.catSink(paste("\n========================================",
				"\n start supplement part",
				"\n========================================\n"), wh = wh2pr)
		part.supp <- f.spade.supplement(
			frml.ia.supp = frml.ia.supp, frml.if.supp = frml.if.supp,
			supp.user.name = supp.user.name,  only.supp.users.ok = only.supp.users.ok, 
			data = dt.name, min.age = min.age, max.age = max.age, sex.label = sex.label, 
			seed = seed, n.ppa = n.ppa, plot.dev = plot.dev, 
			weights.name = weights.name.original, 
			EAR.names = NULL, AI.names = NULL, UL.names = NULL,	dgts = dgts,
			dgts.distr = dgts.distr, dgts.dri = dgts.dri, age.classes = age.classes, 
			dt.pop  =  dt.pop, backtrans.nr = 4, prb = prb, verbose = verbose, 
			spade.output.path = spade.output.path, fun.name = fun.name,
			boot.dt.name = 	boot.dt.name, colours.ok = colours.ok,
			output.name = paste0(output.name, "_", part.nr, "_", supp.var.name), 
			bootstrap.ok = bootstrap.ok, save.last.spade.ok = save.last.spade.ok)
		part.nr <- part.nr + 1
	} else 
		part.supp <- NULL
	
	if(save.last.spade.ok)
		saveRDS(get(".Last_spade", pos = 1), "last.spade.supp.RDS")
	
	if (multi.part.ok && !never.consumer.part.ok && !supp.part.ok)
		dt.pseudo.tot <- part.multi
	if (!multi.part.ok && never.consumer.part.ok && !supp.part.ok)
		dt.pseudo.tot <- part.never
	if (!multi.part.ok && !never.consumer.part.ok && supp.part.ok)
		dt.pseudo.tot <- part.supp
	if (multi.part.ok && never.consumer.part.ok && supp.part.ok) {
		dt.pseudo.tot <- merge(part.multi,part.never, by = c("id", "id"),
			suffix=c("",".y"))
		dt.pseudo.tot <- merge(dt.pseudo.tot,part.supp, by = c("id", "id"),
			suffix=c("", ".supp"))
	}
	if (multi.part.ok && never.consumer.part.ok && !supp.part.ok) {
		dt.pseudo.tot <- merge(part.multi,part.never,by =c ("id", "id"),
			suffix=c("", ".y"))
	}
	if (multi.part.ok && !never.consumer.part.ok && supp.part.ok) {
		dt.pseudo.tot <- merge(part.multi,part.supp,by = c("id", "id"),
			suffix=c("", ".supp"))
	}
	if (!multi.part.ok && never.consumer.part.ok && supp.part.ok) {
		dt.pseudo.tot <- merge(part.never,part.supp,by = c("id", "id"),
			suffix=c("", ".supp"))
	}
	
	if (AS.ok & length(yvar.names) > 1) { 		
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#  ADD and SHRINK  (.AS)                               ADD and SHRINK  (.AS)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
		yvar.names <- 	unlist(strsplit(spade_INFO$yvar.names, " / "))
		dt.spade["total_AS"] <- apply(dt.spade[, yvar.names], 1, sum)
		assign("spade.dt", dt.spade, pos = 1)
		
		frml.ia.total <- total_AS ~ fp(age) 
		if (sum(dt.spade$total_AS == 0) > 0.05 * nrow(dt.spade)){
			frml.if.total <- as.formula("total_AS ~ cs(age)")
			frml.if.txt <- paste(as.character(frml.if.total)[c(2,1,3)],collapse = " ")
		} else {
			frml.if.txt <- frml.if.total <- "no.if"
		}
		
		f.catSink(paste(
				"\n\n     =========================================",
				"\n             Start ADD-SHRINK analysis",
				"\n     =========================================\n\n",
				"f.spade4 first ADD then SHRINK\n"),  
			obj = t(data.frame (
					frml.ia.total = paste(as.character(frml.ia.total)[c(2,1,3)],
						collapse = " "),						frml.if.total = frml.if.txt,
					row.names = "formula")), wh = wh2pr)
		
		.plot.nr <<- 0
		HI.pseudo.AS <- f.spade(frml.ia = frml.ia.total, frml.if = frml.if.total, 
			data = spade.dt, min.age = min.age, max.age = max.age, 
			sex.label = sex.label, 
			weights.name = weights.name.original, dt.pop = dt.pop, backtrans.nr = 3, 
			n.ppa = n.ppa, seed = seed, lambda = lambda.orig,	age.classes = age.classes,
			prb = prb, EAR.names = NULL,	AI.names = NULL, UL.names =	NULL,	
			dgts = dgts, dgts.distr =	dgts.distr,	dgts.dri =	dgts.dri, 
			verbose = verbose, plot.dev = plot.dev,	colours.ok = colours.ok, 
			spade.output.path = spade.output.path, fun.name = "spade4", 
			output.name = paste0(output.name, "_", part.nr, "_AS"), 
			subgroups.ok = subgroups.ok, bootstrap.ok = FALSE, boot3.ok = FALSE,
			outlier.ok = outlier.ok, automatic.ok = automatic.ok,
			save.last.spade.ok = save.last.spade.ok)
		AS.par <- c(.Last_spade$lambda, .Last_spade$var.inner.ia,
			.Last_spade$var.between.ia, 
			round(.Last_spade$var.inner.ia/.Last_spade$var.between.ia))
		part.nr <- part.nr + 1
	} else {
		HI.pseudo.AS <- NULL
		AS.par <- NULL
		if (AS.ok & length(yvar.names) == 1){
			f.catSink(paste("\nNo ADD_SHRINK analysis possible, since model with only",
					"one compound\n"), wh = wh2pr)
			AS.ok <- FALSE
		}
	}
	if (!bootstrap.ok){
		if (!is.null(backtrans.par) || !is.null(AS.par))
			if (AS.ok) {
				if ( multi.part.ok || never.consumer.part.ok){
					f.catSink(paste(
							"\n**********************************************************",
							"\n Parameter estimates for Shrink-Add and Add-Shrink",
							"\n**********************************************************\n"), 
						obj = cbind(backtrans.par, data.frame(ADD_SHRINK = AS.par)), wh = wh2pr,
						digits = dgts)
				} else {
					f.catSink(paste(
							"\n**********************************************************",
							"\n Parameter estimates for Shrink-Add and Add-Shrink",
							"\n**********************************************************\n"), 
						obj = data.frame(ADD_SHRINK=AS.par), wh = wh2pr, digits = dgts)
				}
			} else if ( multi.part.ok || never.consumer.part.ok){
				f.catSink(paste(
						"\n**********************************************************",
						"\nParameter estimates for Shrink-Add",
						"\n**********************************************************\n"),
					obj = backtrans.par, wh = wh2pr, digits = dgts)
			}
		if (AS.ok || multi.part.ok || never.consumer.part.ok)
			f.catSink("\n**********************************************************\n",
				wh = wh2pr)
	}
#-------------------------------------------------------------
# Start of generating HI.pseudo
#-------------------------------------------------------------
	if (fun.name == "spade.maxfort"){
		# To avoid an extra argument to f.spade4, we take HIpsample.maxfort
		# from .Rdata to add the extra columns
		# merge tmp.max with dt.pseudo.tot with the model results
		tmp <- get("HIpsample.maxfort", pos = 1)
		dt.pseudo.tot <- merge(tmp, dt.pseudo.tot, by = c("id", "id"), all = TRUE, 
			suffixes = c("", "NotNeeded"))
	}
	
	dt.pseudo <- 
		dt.pseudo.tot [rep(1:nrow(dt.pseudo.tot), dt.pseudo.tot$spade.times), ]
	if (fun.name == "spade.maxfort"){
		HI.pseudo <- cbind(dt.pseudo[, 1:ncol(tmp)], HI = rep(0, nrow(dt.pseudo)))
	}	else
		HI.pseudo <- data.frame(age = dt.pseudo[, "age"], HI = rep(0, nrow(dt.pseudo)))
	
	if (multi.part.ok || never.consumer.part.ok){
		frml.if <- c(frml.if.multi, frml.if.never)
		for (ii in 1:length(frml.if)){
			f.catSink(paste(
					"\n*********************************",
					"\n Back-transformation of", yvar.names[ii], 
					"and adding the habitual amounts to HI",
					"\n*********************************\n"), wh = wh2pr)
			cmp.name <- paste0(yvar.names[ii],".food.fit")
			tot.fd <- dt.pseudo[, cmp.name]
			lst <- !is.na(tot.fd)  # lst are the users
			n.lst <- sum(lst)
#
# Generate for all pseudo persons with a positive cpm.name intake
# their own habitual amount (first statement)
# And back-transform to original scale (second statement)
#
			tot.fd[lst] <- tot.fd[lst] + rnorm(n.lst, 0,
				sqrt(backtrans.par["var.between", ii]))
			tot.fd[lst] <- f.gauss.quad(tot.fd[lst],sqrt(backtrans.par["var.inner", ii]),
				backtrans.par["lambda", ii],R.ok = R.ok)
# 
#first 2 line 
#
			if (frml.if[ii] != "no.if")
				tot.fd[lst] <- tot.fd[lst] * rbeta(n.lst, 
					dt.pseudo[lst, paste0(yvar.names[ii], ".food.alpha")], 
					dt.pseudo[lst,	paste0(yvar.names[ii], ".food.beta")])
# Backtransformation of NA's of never-users
			if (sum(!lst) > 0)
				tot.fd[!lst] <- 0      # !lst are the never-users
			HI.pseudo$HI <- HI.pseudo$HI + tot.fd
			HI.pseudo[paste0("HI_", yvar.names[ii])] <- tot.fd
			# Next three lines needed for use by f.spade.maxfort (20241008)
			if (fun.name != "spade4")
				dt.spade <- f.select(dt.spade, min.age = min.age, max.age = max.age, 
					sex = sex.label)
			if (!is.null(weights.name.original))
				sam.mean <- weighted.mean(dt.spade[, yvar.names[ii]], 
					w = dt.spade[, weights.name.original])
			else
				sam.mean <- mean(dt.spade[, yvar.names[ii]])
			f.comparison.means(sam.mean, 
				HIdata = mean(HI.pseudo[, paste0("HI_", yvar.names[ii])]),		wh = wh2pr,
				digits = dgts)
		}
	} # End of multi.part.ok || never.consumer.part.ok
#
# Add habitual supplement intake to the sum of the shrunken usual food intakes
# Habitual supplement intake is prob.intake * habitual amount for positive h.a.
#
	if (supp.part.ok) {
		if (length(yvar.names) > 1)
			f.catSink(paste(
					"\n*********************************",
					"\n Adding HI of supplement ", supp.var.name,
					"\n*********************************\n"), wh = wh2pr)
		lst.supp <- !is.na(dt.pseudo[, "supp.fit"])
		HI_supp.name <- paste0("HI_",supp.var.name)
		HI.pseudo[HI_supp.name] <- rep(0, nrow(HI.pseudo))
		HI.pseudo[lst.supp, HI_supp.name] <- dt.pseudo[lst.supp, "supp.fit"] * 
			rbeta(sum(lst.supp), dt.pseudo[lst.supp, "supp.alpha"],
				dt.pseudo[lst.supp, "supp.beta"])
		HI.pseudo[lst.supp, "HI"] <- 
			HI.pseudo[lst.supp, "HI"] + HI.pseudo[lst.supp, HI_supp.name]
		
		if (!is.null(weights.name.original))
			sam.mean <- weighted.mean(dt.spade[, supp.var.name], 
				w = dt.spade[, weights.name.original])
		else
			sam.mean <- mean(dt.spade[,supp.var.name])
		f.comparison.means(sam.mean, 
			HIdata = mean(HI.pseudo[, paste0("HI_", supp.var.name)]),		wh = wh2pr,
			digits = dgts)
	}
	
	if (fun.name == "spade.maxfort" || fun.name == "f.spade.maxfort"){
		# clean .Rdata and return HI.pseudo except column "HI"
		rm.exist(c("HIpsample.maxfort", "backtrans.par", "spade.dt", "dt.user", 
				"spade.dt.ia", "spade.dt.if", "spade.EAR.1", "spade.EAR.2", "spade.AI", 
				"spade.UL.1", "spade.UL.2", "spade.dt.pop", "spade_INFO", "spade.dt.pred", 
				ls(pat = "nonsu", pos = 1), ls(pat = "_model", pos = 1), 
				"info_list", "frml_list"))
		# 20241210 This removes res.su, but not res.subgroups!
		tmpRm <- ls(pat = "\\.su", pos = 1)
		tmpRm <- tmpRm[substring(tmpRm, nchar(tmpRm)-2) == ".su"]
		rm.exist(tmpRm)
		return(HI.pseudo[, names(HI.pseudo) != "HI"])
	}
	
	# 20240830 Add for neverconsumers + supplement spade.HI.AM and spade.HI.AM.page
	if (save.last.spade.ok){
		if (multi.part.ok){
			last.spade.multi <- readRDS("last.spade.multiple.RDS")
			file.remove("last.spade.multiple.RDS")
		}	else
			last.spade.multi <- list(
				no_multi_part = "f.spade4 : no multiple part in analysis")
		
		if (never.consumer.part.ok){
			yvar.never.name <- all.vars(frml.ia.never)[1]
			last.spade.never <- readRDS("last.spade.never.RDS")
			file.remove("last.spade.never.RDS")
			
			last.spade.never[["spade.HI.AM"]] <- 
				mean(HI.pseudo[, paste0("HI_", yvar.never.name)])
			last.spade.never[["spade.HI.AM.page"]] <- 
				tapply(HI.pseudo[, paste0("HI_", yvar.never.name)], HI.pseudo[, "age"], mean)
		} else
			last.spade.never <- list(
				no_never_part = "f.spade4 : no never-consumers part in analysis")
		
		if (supp.part.ok){
			yvar.supp.name <- all.vars(frml.ia.supp)[1]
			last.spade.supp <- readRDS("last.spade.supp.RDS")
			file.remove("last.spade.supp.RDS")
			
			last.spade.supp[["spade.HI.AM"]] <- 
				mean(HI.pseudo[, paste0("HI_", yvar.supp.name)])
			last.spade.supp[["spade.HI.AM.page"]] <- 
				tapply(HI.pseudo[, paste0("HI_", yvar.supp.name)], HI.pseudo[, "age"], mean)
		}
		else
			last.spade.supp <- list(
				no_supp_part = "f.spade4 : no supplement part in analysis")
		
		assign(".Last_spade", list(
				multi = last.spade.multi, 
				never = last.spade.never, 
				supp  = last.spade.supp), pos = 1)
		rm.exist(c("last.spade.multi", "last.spade.never", "last.spade.supp")) ; gc()
	}
	#===================================================================
	# For subgroups: return now the pseudo sample in HI.pseudo 
	#                with all columns present also the one(s)
	#                corresponding with extra.output.tables
	#===================================================================
	
	if (!is.null(backtrans.nr))
		if (backtrans.nr == 3)
			# Still to program: clean .Rdata
			return(HI.pseudo)
	
	if (subgroups.ok)
		# Still to program: clean .Rdata
		return(HI.pseudo)
	
	tables2make <- names(HI.pseudo)[-1] # first column is always age
	
	if (!is.null(extra.output.tables)){
		# extra.output.tables is list of original column names
		# deze worden aan 
		if (!is.list(extra.output.tables)){ # not a list == one formula -> vector
			tables2make <- c(tables2make, 
				paste0("HI_", paste(all.vars(extra.output.tables), collapse = "_")))
			HI.pseudo[tables2make[length(tables2make)]] <- 
				rowSums( HI.pseudo[ , paste0("HI_", all.vars(extra.output.tables)) ] )				
		} else {
			for (ii in 1:length(extra.output.tables)){
				tables2make <- c(tables2make, 
					paste0("HI_", paste(all.vars(extra.output.tables[[ii]]), collapse = "_")))
				HI.pseudo[tables2make[length(tables2make)]] <- 
					rowSums( HI.pseudo[ , paste0("HI_", all.vars(extra.output.tables[[ii]])) ])
			}
		}
	}
	
	if (length(tables2make) == 2) # HI & HI_one-compound only HI is needed
		output <- f.spade.pseudo.calc (HI.pseudo[, c("age", "HI")],	dt.name, 
			y.var.name = compound.name,	prb = prb, EAR.names = EAR.names,	
			AI.names = AI.names, UL.names = UL.names, age.classes =	age.classes, 
			output.name = output.name,	write.AI2.ok = TRUE)
	else {	
		output <- list()
		# The AI2.csv file concerns only the HI AI.p = 2 values
		for (nm in names(HI.pseudo)[-1])
			if (nm == names(HI.pseudo)[2]) # This is for HI the total
				output[[nm]] <- f.spade.pseudo.calc (HI.pseudo[, c("age", nm)],	dt.name, 
					y.var.name = compound.name,	prb = prb, EAR.names = EAR.names,	
					AI.names = AI.names, UL.names = UL.names, age.classes =	age.classes, 
					output.name = output.name, write.AI2.ok = TRUE)
			else
				output[[nm]] <- f.spade.pseudo.calc (HI.pseudo[, c("age", nm)],	dt.name, 
					y.var.name = compound.name,	prb = prb, EAR.names = EAR.names,	
					AI.names = AI.names, UL.names = UL.names, age.classes =	age.classes, 
					output.name = output.name, write.AI2.ok = FALSE)
	}
	
	if (AS.ok){
# ADD to output the table of add_then_shrink 
		out.AS <- f.spade.pseudo.calc (HI.pseudo.AS,	dt.name,
			y.var.name = compound.name,	prb = prb, 
			EAR.names=EAR.names, AI.names=AI.names, UL.names=UL.names,
			age.classes =	age.classes, 
			output.name = paste0(output.name, "_AS"), write.AI2.ok = TRUE)
		f.catSink(paste(
				"\n*********************************",
				"\n Back-transformation of ADD then SHRINK",
				"\n*********************************\n"), wh = wh2pr)
		if (!is.null(weights.name.original))
			mean.AS <- weighted.mean(dt.spade[, "total_AS"], 
				w = dt.spade[, weights.name.original])
		else
			mean.AS <- mean(dt.spade["total_AS"])
		f.comparison.means(mean.AS, out.AS[1,1], wh = wh2pr, digits = dgts)
		output[["HI_AS"]] <- out.AS
	}
	
	if (bootstrap.ok || !is.null(boot.dt.name) ){
		rm.exist(c("backtrans.par", "spade.dt", "spade.dt.ia", "spade.dt.if",
				"spade.dt.pred", "dt.boot.dt.su", "dt.boot.dt.nonsu"), pos = 1)
		return(output)
	}	
	
	ncol.pseudo <- ncol(HI.pseudo)
	# ecdf plot to compare 
	# if AS.ok the distributions of HI (SA) and HI_total (AS)
	# if ncol.pseudo > 3 the ecsf of HI and the various compounds
	if (AS.ok || ncol.pseudo > 3){
		clrs <- c("green", "red", "blue", "orange", "violet", "darkgreen")
		for (dev.ii in plot.dev) {
			f.dev.on(dev.ii, spade.output.path, 
				paste0(output.name, "_", part.nr, "_ECDF"))
			sex.age.line <- paste0(sex.label," [", min.age, ",", max.age,"]")
			
			if (AS.ok)
				AS.ecdf <- ecdf(HI.pseudo.AS$HI)
			
			if (ncol.pseudo == 3){
				legend.txt <- "HI"
				clrs.set <- clrs[1]
			} else { 			
				legend.txt <- c("HI", names(HI.pseudo)[-c(1,2)])
				clrs.set <- clrs [c(1, 3:ncol.pseudo)]
			}
			
			plot(mean(HI.pseudo$HI), 0.5,
				main = paste("ECDF TOTAL habitual intake \nfor", compound.name,
					"of dataset", dt.name, sex.age.line), lwd = 1.4, cex.main = 0.75,xlab = 
					compound.name,	ylab = "percentiles",
				xlim = c(0, mean(HI.pseudo$HI) + 4 * sd(HI.pseudo$HI)), 
				ylim=c(0,1), type = "n")
			lines(ecdf(HI.pseudo$HI), lty = 1, lwd = 1.4, col = "green")
			if (ncol(HI.pseudo) > 3){
				for (ii in 3:ncol(HI.pseudo))
					lines(ecdf(HI.pseudo[, ii]), lty = 1, lwd = 1.4, col = clrs[ii])
			} 
			
			if (AS.ok){
				lines(AS.ecdf, lty = 1, lwd = 1.4, col = "red")
				legend.txt <- c(legend.txt, "HI_AS")
				clrs.set <- c(clrs.set, clrs[2])
			}
			
			legend("bottomright",	legend = legend.txt, lwd = 2, col = clrs.set) 
			
			f.ask.return(automatic.ok)
			if (dev.ii == 2 || dev.ii == 3)	dev.off(dev.cur())
		}
		
		# EXTRA DETAIL for MANUAL 
		for (dev.ii in plot.dev) {
			f.dev.on(dev.ii, spade.output.path, 
				paste0(output.name, "_", part.nr, "_ECDFdetail"))
			plot(mean(HI.pseudo$HI), 0.5,
				main = paste("ECDF TOTAL habitual intake \nfor", compound.name,
					"of dataset", dt.name, sex.age.line), lwd = 1.4, cex.main = 0.75,xlab = 
					compound.name,	ylab = "percentiles",
				xlim = c(0, mean(HI.pseudo$HI)), ylim=c(0, 0.05), type = "n")
			lines(ecdf(HI.pseudo$HI), lty = 1, lwd = 1.4, col = "green")
			if (ncol(HI.pseudo) > 3){
				for (ii in 3:ncol(HI.pseudo))
					lines(ecdf(HI.pseudo[, ii]), lty = 1, lwd = 1.4, col = clrs[ii])
			} 
			
			if (AS.ok){
				lines(AS.ecdf, lty = 1, lwd = 1.4, col = "red")
			}
			legend("topright",	legend = legend.txt, lwd = 2, col = clrs.set) 
			
			f.ask.return(automatic.ok)
			if (dev.ii == 2 || dev.ii == 3)	dev.off(dev.cur())
		}
	} # End of ecdf plot
	
	f.catSink("\nf.spade4: output table for first SHRINK then ADD\n", 
		object2print = f.round.table(output, n.pred = length(prb) + 1, 
			dgts.distr = dgts.distr,	dgts.dri = dgts.dri), wh = wh2pr)
	
	if ((!bootstrap.ok & is.null(boot.dt.name))) {
		f.catSink(paste(
				"\nConfidence intervals: check first the plots and logbooks,",
				"\n                      next use f.spade.bootstrap.\n"), wh = wh2pr)
		
		f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
		
		file.name <- substring(table.name,1,nchar(table.name)-6)
		## 20201010 f.write.csv(output,	spade.output.path, file.name ,type="HI")
		f.write.xlsx(output,	spade.output.path, file.name)
		
		if (save.last.spade.ok)
			.Last_spade <<- .Last_spade
		
		assign(model.name, .Last_spade, pos = 1)
		save(list = model.name, file = paste0(spade.output.path, "/", 
				SPADE.FOLDERS[4],	"/", model.name, ".bin"))
		rm.exist(model.name)
		
		assign(table.name, output, pos = 1)
		save(list = table.name, file = paste0(spade.output.path, "/", 
				SPADE.FOLDERS[4], "/",	table.name, ".bin"))
		remove(list = table.name, pos = 1)
		
		if (!save.last.spade.ok)
			rm.exist(".Last_spade")
		
		rm.exist(c(".MESSAGE_FOLDERS", "SPADE.FOLDERS", "DETAILS.flnm", "dt.spade",
				"LOGBOOK.flnm", "backtrans.par", "spade.dt", "dt.user", "spade.dt.ia", 
				"spade.dt.if", "spade.EAR.1", "spade.EAR.2", "spade.AI", "spade.UL.1",
				"spade.UL.2", "spade.dt.pop", "spade_INFO", "spade.dt.pred", 
				ls(pat = "nonsu", pos = 1), ls(pat = "_model", pos = 1), 
				"info_list", "frml_list"))
		# 20241210 This removes res.su, but not res.subgroups!
		tmpRm <- ls(pat = "\\.su", pos = 1)
		tmpRm <- tmpRm[substring(tmpRm, nchar(tmpRm)-2) == ".su"]
		rm.exist(tmpRm)
		
		return(HI.pseudo[, names(HI.pseudo) != "HI"])
		if (plot.dev > 1)
			f.dev.off()
	}
	warn.on()
	return(invisible())
}
