f.spade.multiple <-
	function (frml.ia, frml.if = NULL, compound.name,	data, min.age = NULL, 
		max.age = NULL, sex.label = NULL, seed = NULL,  lambda = NULL, 
		weights.name = NULL, dt.pop = NULL, n.ppa = 100,
		spade.output.path = SPADE.OUTPUT.PATH, output.name = NULL, 
		age.classes = NULL, prb = c(5, 10, 25, 50, 75, 90, 95)/100, 
		EAR.names = NULL, AI.names = NULL, UL.names = NULL, dgts = 3, dgts.distr = 0, 
		dgts.dri = 1, verbose = TRUE, plot.dev = 4, colours.ok = TRUE, 
		outlier.ok = FALSE, automatic.ok = TRUE, backtrans.nr = 2, 
		fun.name = "f.spade.multiple",	subgroups.ok = FALSE, 	bootstrap.ok = FALSE,
		boot3.ok = FALSE, boot.dt.name = NULL, save.last.spade.ok = FALSE, 
		csv.output.path = NULL, ia.method = NULL)
{
#=============================================================================
# f.spade.multiple :
#-------------------
# a wrapper around f.spade which allows the user to
# analyse a (micro)nutrient from several food sources distinctly
#
# e.g. a) micro is a daily micronutrient from fruit, vegetables and rest
#         available in the columns micro.fruit, micro.veg and micro.rest
#      b) and nutri is an episodical nutrient from the same sources
#         available in the columns nutri.fruit, nutri.veg and nutri.rest
# then in case a) the function call is e.g. (otherco-variables are allowed)
# a) f.spade.multi(frml.ia =c(micro.fruit~fp(age),micro.veg~fp(age),
#      micro.rest~fp(age),frml.if="no.if", ...)
# b) f.spade.multi(frml.ia =c(micro.fruit~fp(age),micro.veg~fp(age),
#      micro.rest~fp(age),frml.if=c(micro.fruit~cs(age),micro.veg ~ fp(age)
#      micro.rest~cs(age)), ...)
# NOTE - in case b) that the dependent variables should correspond!
#      - backtrans.nr == 4 fixed automatically
# boo3.ok is used by f.spade.maxfort to avoid writing output to file during
# f.spade.maxfort.bootstrap
#=============================================================================
# Author A.L.M. Dekkers PhD                               RIVM, 30-10-2020
#=============================================================================
	# To save .Last_spade in f.spade4 we create outside R 
	# this file, to keep the memory as much as possible free
	if (save.last.spade.ok){
		saveRDS(list(), "last.spade.multiple.RDS")
	}
	R.ok <- FALSE
	
	lambda.orig <- lambda
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok, bootstrap.ok)[["wh2pr"]]
	
	if (backtrans.nr == 1)
		stop("f.spade.multiple: backtrans.nr should be at least 2")
	if (!exists("SPADE.OUTPUT.PATH", where = 1))
		SPADE.OUTPUT.PATH <<- "0_SPADE_OUTPUT"
	
	if (is.character(data)) {
		dt.name <- data
		dt.spade <- get(data) }
	else {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt.spade <- data
	}
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt.spade), ")")
	
	if (f.is.tibble(dt.spade))
		dt.spade <- as.data.frame(dt.spade)
	
	if (!is.null(dt.pop))
		dt.pop.name <- as.character(substitute(eval(dt.pop)))[2]
	else
		dt.pop.name <- NULL
#
# Check if the given formula's are ok
#
	lme4.summary <- get("summary", asNamespace("lme4"))
	if (substring(fun.name, 1, 2) == "f.")
		fun.name = substring(fun.name, 3)

	if (fun.name == "spade.multiple" & !subgroups.ok & !bootstrap.ok){
		if (is.null(dt.spade))
			stop("f.spade : data.frame data is missing")
		if (backtrans.nr == 1)
			stop("f.spade.neverconsumers: backtrans.nr should be at least 2")
		if (n.ppa > 1000) {
			n.ppa <- 100
			f.catSink(paste0(
					"\n************************************************************",
					"\n   n.ppa set to 100 for pseudo back-transformation",
					"\n   for pseudo sampling n.ppa should be between 100-1001",
					"\n   n.ppa set to 100 for pseudo back-transformation",
					"\n************************************************************\n"), 
				wh = wh2pr)
		}

		weights.name.original <- weights.name
		weights.name <- f.set.weights(weights.name, dt.spade)
		dt.spade <- get("spade__data__with__weights", pos = 1)
		rm("spade__data__with__weights", pos = 1)
		
		spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
			csv = csv.output.path, ia.method = ia.method)
		
		frml_list <- f_check_arguments("spade.multiple", 
			frml.ia = frml.ia, frml.if = frml.if, compound.name = compound.name)
		
		info_list <<- f_check_data(f.spade.multiple, 
			frml_list = frml_list,	data = dt.spade, name.data.orig = dt.name, 
			min.age = min.age, max.age = max.age, 
			sex.label = sex.label,	weights.name = weights.name, fun.name = fun.name,	
			verbose = FALSE, data.comment = data.comment)
		
		# todo_list is needed for special treatment
		# last ... are for all one valued arguments to be set automatically to
		# data.frame
		
		spade_INFO <<- spade_INFO <- f_make_spade_INFO("spade.multiple", 
			main.fun.name = "f.spade.multiple", 
			frml_list = frml_list,
			info_list = info_list, 
			todo_list = list(age.classes = age.classes, seed = seed, percentiles = prb,
				weights.name.original = weights.name.original,	dt.pop.name = dt.pop.name, 
				EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names),
			# extra arguments for ...
			bootstrap.ok = bootstrap.ok, n.boot = NULL, n.ppa = n.ppa, seed = seed, 
			percentiles = prb)
		
		output.name <- f.set.output.name(fun.name = "spade.multiple",
			dt.name = dt.name, y.var.name = compound.name, min.age = min.age, 
			max.age = max.age, sex.label = sex.label, output.name = output.name,
			bootstrap.ok = FALSE)
		
		spade_INFO <<- cbind(get("spade_INFO"), data.frame(output_name = output.name))
		
		model.name <- paste0(output.name, "_model")
		DETAILS.flnm <<- DETAILS.flnm <- paste(output.name, "_details.txt")
		LOGBOOK.flnm <<- LOGBOOK.flnm <- paste0(spade.output.path, "/", 
			SPADE.FOLDERS[2], "/", output.name, "_logbook.txt")
		
		SPADE.version <- packageVersion("SPADE.RIVM")
		SPADE.date <-  packageDate("SPADE.RIVM")
		f.catSink(paste0(
				"\nSPADE.RIVM version : ", SPADE.version," (packaged on ", SPADE.date, ")", 
				"\nData used          : ", dt.name, "  (version ", comment(data), ")\n"), 
			append = FALSE, where2print = wh2pr)
		
		f.catSink("Start f.spade.multiple:\n\n", wh = 2:3)
	}
	
	n.frml.ia <- length(grep("~", frml.ia))
	yvar.names <- info_list$yvar.names[1:n.frml.ia] # only multiple part
	
	covar.names <- info_list$covar.names
	nocovariables <- info_list$nocovariables
	sex.label     <- spade_INFO$sex.label
	sex.label.txt <- spade_INFO$sex.txt
	
	if (!automatic.ok)
		plot.dev <- 1
	if (plot.dev== 4) {
		graphics.off()
		on.exit(graphics.off())
	}
	if (exists(".Last_spade", where = 1, inher = FALSE))
		remove(".Last_spade", pos = 1)
	
	frml.ia.char <- as.character(frml.ia)
	frml.if.char <- as.character(frml.if)
	
	backtrans.par <- matrix(-1,ncol=length(yvar.names),nrow=3)
	dimnames(backtrans.par) <- list(c("lambda","var.between","var.inner"),
		yvar.names)
	
	all.vars <- unique(unlist(c("id", "age", "sex", yvar.names,
				info_list$covar.names, weights.name)))
	if (!is.na(match("cs1", all.vars)))
		all.vars <- all.vars[all.vars != "cs1"]
	
	# There may be NA is all vars so exclude them	
	dt.spade <- dt.spade [, all.vars[!is.na(all.vars)]]
	
#
# Testing that all variables are numeric
#
	for (ii in 1:ncol(dt.spade))
		if (!is.numeric(dt.spade[,ii])){
			dt.spade[,ii] <- as.numeric(as.character(dt.spade[,ii]))
			f.catSink(paste(
					"f.spade.multiple\n",
					"			ATTENTION:",names(dt.spade)[ii],"is set to numeric\n"), wh = wh2pr)
		}
	
	dt.spade <- f.select(data = dt.spade, min.age = spade_INFO$min.age,
		max.age = spade_INFO$max.age, sex.label = sex.label)
	
	clrs <- f.spade.clrs(colours.ok)
#
# if EAR.names, AI.name, UL.names are not null check of compound.name
# is a existend column name.
# if NOT give a warning
#
	if (!is.null(EAR.names)) {
		for (nnn in EAR.names) {
			nms <- names(get(nnn,pos=1))
			if (sum(compound.name==nms)==0)
				f.catSink(paste("\nf.spade.multiple: ATTENTION", compound.name, 
						"is not present in", nnn), wh = wh2pr)
		}
	}
	if (!is.null(AI.names)) {
		nms <- names(get(AI.names,pos=1))
		if (sum(compound.name==nms)==0)
			f.catSink(paste("\nf.spade.multiple: ATTENTION",compound.name, 
					"is not present in", 	AI.names), wh = wh2pr)
	}
	if (!is.null(UL.names)) {
		for (nnn in UL.names) {
			nms <- names(get(nnn,pos=1))
			if (sum(compound.name==nms)==0)
				f.catSink(paste("\nf.spade.multiple: ATTENTION",compound.name, 
						"is not present in", nnn), wh = wh2pr)
		}
	}
	
	f.catSink(paste("\nStart of f.spade.multiple for total habitual intake of\n",
			compound.name, "in", dt.name,"\n"), wh = wh2pr)
	
#---------------------------------------
# Remove missings in dependent variable
#---------------------------------------

	for (ynm in yvar.names) {
		if (sum(is.na(dt.spade[,ynm])) > 0)
			stop("\nf:spade.multiple: remove all individuals with ",
				" missing vaules (NA) in ",ynm,"\n")
	}
#--------------------------------------------------------
# Create dataset with one case per person to predict on
#--------------------------------------------------------
	dt.basic.pseudo <- f.data.one.obs.pp(dt.spade)
	dt.basic.pseudo$spade.times <- f.spade.times(psample = dt.basic.pseudo,
		n.ppa = n.ppa, weights.name = weights.name, dt.pop = dt.pop, 
		min.age = min.age,	max.age = max.age, sex.label = sex.label)
	sex.age.line <- paste0(sex.label.txt, " age ", min.age, "-", max.age)
	
# 20221205 If frml.ia.txt is from two or more models it is a string
#          containing the complete formulas as texts
#          If there is only one model, frml.ia.txt is a vector like
#          [1] "~" , yvar, "fp(age)"
	frml.ia.txt <- gsub(" ", "",
		strsplit(x = spade_INFO[["formula.ia.multi"]], split = "//")[[1]])
	frml.if.txt <- gsub(" ", "", 
		strsplit(x = spade_INFO[["formula.if.multi"]], split = "//")[[1]])
	
	if (length(grep("~", frml.ia.txt)) == 1){
		frml.ia.txt <- paste(yvar.names, "~" , frml.ia.txt[3])
		if (frml.if.txt[1] != "no.if")
			frml.if.txt <- paste(yvar.names, "~" , frml.if.txt[3])
	}
	
	for (ii in 1:length(frml.ia.txt)){
		spade.out.nm <- paste0(output.name, "_", yvar.names[ii])
		if (frml.if.txt[ii] == "no.if") {
			f.spade(as.formula(frml.ia.txt[ii]), frml.if = "no.if", data = dt.spade,
				min.age = min.age, max.age = max.age, sex.label = sex.label,  
				weights.name = weights.name, lambda = lambda.orig, seed = seed,
				prb = prb, n.ppa = n.ppa, backtrans.nr = 4, outlier.ok = outlier.ok, 
				verbose=verbose, EAR.names = EAR.names, 
				AI.names = AI.names, UL.names = UL.names, 
				age.classes = age.classes, dt.pop = dt.pop, automatic.ok = automatic.ok, 
				plot.dev = plot.dev, output.name = spade.out.nm, colours.ok=colours.ok,
				dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, 
				bootstrap.ok=bootstrap.ok, boot3.ok=boot3.ok, fun.name = "spade.multiple",
				save.last.spade.ok = save.last.spade.ok, 
				spade.output.path = spade.output.path)
		} else {
			as.formula(frml.if.txt[ii])
			f.spade(
				frml.ia = as.formula(frml.ia.txt[ii]), 
				frml.if = as.formula(frml.if.txt[ii]), 
				data = dt.spade, 
				min.age = min.age, max.age = max.age, sex.label = sex.label, 
				weights.name = weights.name, lambda = lambda.orig, seed = seed,
				prb = prb, n.ppa = n.ppa, backtrans.nr = 4, outlier.ok = outlier.ok, 
				verbose=verbose, EAR.names = EAR.names, 
				AI.names = AI.names, UL.names = UL.names, 
				age.classes = age.classes, dt.pop = dt.pop, automatic.ok = automatic.ok, 
				plot.dev = plot.dev, output.name = spade.out.nm, colours.ok=colours.ok,
				dgts = dgts, dgts.distr = dgts.distr, dgts.dri = dgts.dri, 
				bootstrap.ok=bootstrap.ok, boot3.ok=boot3.ok, fun.name = "spade.multiple",
				save.last.spade.ok = save.last.spade.ok, 
				spade.output.path = spade.output.path)
		}
		
		# Save .Last_spade if save.last.spade.ok == TRUE
		if (save.last.spade.ok){
			last.spade.multiple <- readRDS("last.spade.multiple.RDS")
			last.spade.multiple[[paste0("multi.", yvar.names[ii])]] <-
				get(".Last_spade", pos = 1)
			saveRDS(last.spade.multiple,  file = "last.spade.multiple.RDS")
			rm.exist(c("last.spade.multiple")) ; gc()
		}
		
		if (plot.dev[1] == 4 & dev.cur()>1) graphics.off()
		if (!bootstrap.ok || !is.null(boot.dt.name))
			last.spade <- get(".Last_spade", pos = 1)
		else
			last.spade <- get(paste0(spade.out.nm,"_model"), pos = 1)
		tmp <- last.spade$pseudo.sample
		backtrans.par[,ii] <- c(last.spade$lambda,
			last.spade$var.between.ia, last.spade$var.inner.ia)
#
# Backtransformation for only amounts
#
  warn.off() 
		if (frml.if.char[ii] == "no.if") {
			if (ii==1)
				dt.basic.pseudo <- merge(dt.basic.pseudo[,c("id","age","sex",
							"spade.times")], tmp[, c("id", "food.fit")],
					by = c("id", "id"),all = FALSE,suffix=c("","z"))
			else
				dt.basic.pseudo <- merge(dt.basic.pseudo,tmp[,c("id","spade.times",
							"food.fit")], by = c("id", "id"),all = FALSE,suffix=c("",".ia"))
			names(dt.basic.pseudo)[ncol(dt.basic.pseudo)] <-
				paste0(yvar.names[ii],".food.fit")
		} else {
#
# Backtransformation for frequencies and amounts (cs)
# check if cs(age) then food.alpha, food.beta and food.fit present
# else food.nu, food.sigma and food.fit present
			if (length(grep("cs",frml.if.char[ii]))>0){
				if (ii==1) # ii == 1 first compound
					dt.basic.pseudo <- merge(dt.basic.pseudo[,c("id","age","sex",
								"spade.times")], tmp[, c("id", "food.alpha","food.beta",
								"food.fit")], by = c("id","id"),all = FALSE,suffix=c("",".if"))
				else
					dt.basic.pseudo <- merge(dt.basic.pseudo,tmp[, c("id", "food.alpha",
								"food.beta", "food.fit")],by = c("id", "id"),	all = FALSE,
						suffix=c("",".z"))
				names(dt.basic.pseudo)[(ncol(dt.basic.pseudo)-2):
						ncol(dt.basic.pseudo)] <- paste0(yvar.names[ii],
						c(".food.alpha", ".food.beta",".food.fit"))
			} else if (length(grep("cs",as.character(frml.if.char[ii])[3]))==0){
				if (ii==1)
					dt.basic.pseudo <- merge(dt.basic.pseudo[,c("id","age","sex",
								"spade.times")], tmp[, c("id","food.nu","food.sigma","food.fit")],
						by = c("id","id"),all = FALSE,suffix=c("",".if"))
				else
					dt.basic.pseudo <- merge(dt.basic.pseudo,tmp[, c("id", "food.nu",
								"food.sigma", "food.fit")],by = c("id", "id"),	all = FALSE,
						suffix=c("",".z"))
				names(dt.basic.pseudo)[(ncol(dt.basic.pseudo)-2):
						ncol(dt.basic.pseudo)] <- paste0(yvar.names[ii],
						c(".food.alpha", ".food.beta",".food.fit"))
			} else stop("f.spade.multiple: no way to merge the pseudo sets")
		}
		warn.on() 
#-------------------------------------------------------
# ii == 1 make dt.pseudo else add a column to dt.pseudo
#-------------------------------------------------------

f.set.seed(seed)
		if (backtrans.nr <= 4){
			if (ii == 1) {
				dt.pseudo <- f.spade.pseudo.sampling(last.spade, prb = prb, 
					multiple.output.name = paste0(output.name, "_", yvar.names[ii], "_final"),
					colours.ok = colours.ok, verbose = verbose, plot.dev = plot.dev,
					bootstrap.ok = bootstrap.ok)[, c("age", "HI")]
			} else {
				dt.pseudo <- cbind(dt.pseudo, 
					f.spade.pseudo.sampling(last.spade, prb = prb,
					multiple.output.name = paste0(output.name, "_", yvar.names[ii], "_final"),
					colours.ok = colours.ok, plot.dev = plot.dev, verbose = verbose,
					bootstrap.ok = bootstrap.ok)[, "HI"])
			}
			names(dt.pseudo)[ncol(dt.pseudo)] <- paste0(yvar.names[ii], "__HI")
		}
	}
 
	HI.names <- paste0(yvar.names, "__HI")
	if (length(yvar.names) > 1){
		HI.total <- data.frame(age = dt.pseudo$age, 
			HI = apply(dt.pseudo[, HI.names], 1, sum), dt.pseudo[, HI.names])
		
	} else {
		HI.total <- data.frame(age = dt.pseudo$age, HI = dt.pseudo[, HI.names],
			dt.pseudo[, HI.names])
	}
	HI.names <- c("HI", HI.names)
	
	if (save.last.spade.ok){
		last.spade.multiple <- readRDS("last.spade.multiple.RDS")
		for (nms in yvar.names){
			last.spade.multiple[[paste0("multi.", nms)]][["spade.HI.AM"]] <-
				mean(dt.pseudo[, paste0(nms, "__HI")])
			last.spade.multiple[[paste0("multi.", nms)]][["spade.HI.AM.page"]] <-
				tapply(dt.pseudo[, paste0(nms, "__HI")], dt.pseudo[,"age"], mean)
		}
		saveRDS(last.spade.multiple, "last.spade.multiple.RDS")
		rm.exist("last.spade.multiple"); gc()
	}
	
# HI.total contains age /  HI / yvar.names__HI /
# e.g. folate // syn_fol gives: age HI folate__HI syn_fol__HI 
#  print(dev.cur())
	if (backtrans.nr == 3) {
		return(dt.pseudo)
	} else if (backtrans.nr == 4){
		assign("backtrans.par", backtrans.par, pos = 1)
		return(dt.basic.pseudo)
	}
	if (plot.dev[1] == 4 & dev.cur()>1) graphics.off()
	
	if (!bootstrap.ok) 	{
		dt.spade$total.intake <- apply(dt.spade[, yvar.names], 1, sum)
	}
	yrs <- sort(unique(dt.pseudo$age))
	n.pred <- length(prb) + 1
	n.yrs <- length(yrs)
	n.class <- length(age.classes) - 1
	
	
#
# Start for final TOTAL results
#
#---------------------------------------------------------------
# GRAPHICS
#---------------------------------------------------------------
	
	dt.spade <- f.select(dt.spade, min.age = min.age, max.age = max.age,
		sex.label = sex.label)
	if (plot.dev[1] > 0) {
		for (dev.ii in plot.dev) {
			rng <- range(dt.pseudo[, -1])
			for (ii in 1:n.frml.ia) {
				if (ii - 4 * trunc(ii/4) == 1) 
					f.dev.on(dev.ii, spade.output.path, output.name)
				MASS::truehist(dt.pseudo[, 1 + ii], main = 
						paste("Habitual intake density\nfor", yvar.names[ii], "of", dt.name, 
							sex.age.line), col=clrs$true,	xlim = rng, prob = TRUE, 
					nbin = 2 * log(nrow(dt.pseudo)), cex.main = 0.75, 
					xlab = yvar.names[ii])
				lines(density(dt.pseudo[, 1 + ii], from = 0), lwd = 2, col = clrs$red)
				if (ii - 4 * trunc(ii/4) == 0) 
					if (dev.ii == 2 || dev.ii == 3) graphics.off()
#
# Check if ages correspond with first age
#
			}
			if (dev.ii == 2 || dev.ii == 3) graphics.off()
		}
	}
	
	if (plot.dev[1] > 0) {
		for (dev.ii in plot.dev) {
			f.dev.on(dev.ii, spade.output.path, output.name)
			MASS::truehist(HI.total$Total__HI,
				main = paste("TOTAL habitual intake density\nfor",
					compound.name, "of dataset", dt.name, sex.age.line),
				prob = TRUE, cex.main = 0.75, xlab = compound.name, col=clrs$true)
			lines(density(HI.total$Total__HI, from = 0), lwd = 2, col = clrs$true)
			if (dev.ii == 2 || dev.ii == 3) graphics.off()
			if (dev.ii <4) f.dev.on(dev.ii, spade.output.path, output.name)
			plot(ecdf(HI.total$Total__HI), main = paste("ECDF TOTAL habitual intake \n", 
					"for", compound.name, "of dataset", dt.name, sex.age.line), 
				col = clrs$red, lwd = 2, cex.main = 0.75, xlab = compound.name, 
				ylab = "emperical cumulative distribution function")
			if (dev.ii == 2 || dev.ii == 3) graphics.off()
		}
	}
	
	if (F){ 		
		# Final graphics should be reviewed  20201030
		###		output bestaat nog niet eerst tabellen wegschrijven en dan figuren maken
#---------------------------------------------------
# Plot 3 final result of convolution
#---------------------------------------------------
#
# Not used at the moment (to be replaced by f.age.distr.plot)
#
		if (plot.dev[1] > 0) {
			# mn.ui is here the sample mean per age
			mn.ui <- tapply(dt.spade$total.intake, dt.spade$age, mean, na.rm = TRUE)
			yrs <- as.numeric(names(mn.ui))
			##        print(mean(mn.ui))
			##        print(output)
			for (dev.ii in plot.dev) {
				f.dev.on(dev.ii, spade.output.path, output.name)
				plot(c(min(yrs), max(yrs) + 5), range(c(as.vector(output), 
							mn.ui), na.rm = TRUE), type = "n", xlab = "age", 
					ylab = "habitual intake", main = paste0("Dataset = ", 
						dt.name, ": compound = ", compound.name, sex.age.line, "\n", 
						n.ppa, " pseudo individuals per age are simulated"), cex.main = 0.75)
				lines(yrs, output[-1, "AM"], lwd = 2)
				for (ii in 2:n.pred) lines(yrs, output[-1, ii], lty = 2)
				points(sort(unique(dt.spade$age)), mn.ui)
				text(rep(max.age + 0.5, n.pred), output[nrow(output)-1, 
					], label = c("AM", paste0("P", 100 * prb)), 
					cex = 0.6, adj = 0)
				if (dev.ii == 1) 
					f.ask.return(automatic.ok)
				if (dev.ii == 2 || dev.ii == 3) 
					graphics.off()
			}
		}  # End of plot 3
#------------------------------------------------------
# Plot 4 if n.class < n.yrs: plot 1 or plot 3 with class mean
#------------------------------------------------------
		output.nc <- output
		if (n.class < n.yrs & !is.null(age.classes)) {
			output <- f.spade.pseudo.calc(HI.total, dt.name, compound.name, prb = prb, 
				EAR.names = EAR.names, AI.names = AI.names, UL.names = UL.names, 
				age.classes = age.classes, output.name = output.name)
			yrs.class <- split(yrs, cut(yrs, age.classes, include = FALSE), 
				drop = TRUE)
			if (plot.dev[1] > 0) {
				for (dev.ii in plot.dev) {
					f.dev.on(dev.ii, spade.output.path, output.name)
					plot(c(min(yrs), max(yrs) + 5), range(c(as.vector(output.nc[, 
										1:n.pred]), as.vector(output[, 1:n.pred]), 
								mn.ui), na.rm = TRUE), type = "n", xlab = "age", 
						ylab = "habitual intake")
					title(main = paste0("Dataset = ", dt.name, cex.main = 0.75, 
							": compound = ", compound.name, sex.age.line, 
							"\n", n.ppa, " pseudo-persons per age are simulated"))
					for (ii in 2:n.pred) lines(yrs, output.nc[-1, ii], 
							lty = 2)
					for (ii in 1:n.class) {
						for (jj in 2:n.pred) lines(yrs.class[[ii]], 
								rep(output[ii, jj], length(yrs.class[[ii]])), 
								lwd = 2, col = clrs$red)
					}
					points(sort(unique(dt.spade$age)), mn.ui)
					text(rep(max.age + 0.5, n.pred), output.nc[nrow(output.nc), 
						], label = c("AM", paste0("P", 100 * prb)), 
						cex = 0.6, adj = 0)
					if (dev.ii == 2 || dev.ii == 3) 
						graphics.off()
				}
			}
		}  # End of plot 4
	}
	
#--------------------------------------------
# Start summary of the final results
#--------------------------------------------
	
# Calculation output tables for each compound and total.intake/HI
	
	yvar.namesTOT <- c("total.intake", yvar.names) # Same order as HI.names!
	n.yvar.names <- length(yvar.namesTOT)
	
	output.list <- list()
# Calcultate the output tables, to start with Total__HI
	for (jj in 1 : n.yvar.names){
		# Only proportions for final results (first step in loop)
		if (jj > 1)
			EAR.names <- AI.names <- UL.names <- NULL
		
		if (n.class == n.yrs)
			output.list[[jj]] <- f.spade.pseudo.calc(HI.total[, c("age", HI.names[jj])], 
				dt.name,		compound.name, prb = prb, EAR.names = EAR.names, 
				AI.names = AI.names, UL.names = UL.names, age.classes = age.classes, 
				output.name = output.name)
		else
			output.list[[jj]] <- f.spade.pseudo.calc(HI.total[, c("age", HI.names[jj])], 
				dt.name, compound.name, prb = prb, EAR.names = EAR.names, 
				AI.names = AI.names, UL.names = UL.names, age.classes = age.classes,
				output.name =		output.name, write.AI2.ok = TRUE)
	}
	if (bootstrap.ok)
		return(output.list)
#
# Continue of not bootstrap
#
	
# calculate table with number of zeroes
	tmp <- dt.spade[, c("id", "total.intake")]
	tmp[tmp[, 2] > 0, 2] <- 1
	nr.zeros <- table(tapply(tmp[, "total.intake"], tmp$id, 
			sum))
	
	f.catSink(paste("\nf.spade.multiple:",
			"\n   Date      =", date(),
			"\n   Version   =", last.spade$version,
			if (R.ok){"\n   Engine    = only R"} 
				else {"\n   Engine    = R and Fortran"},
			"\n   Dataset   =", dt.name,
			"\n   Compound  =", compound.name), wh = 3)
	
	for (yvar in yvar.names) f.catSink("\n             =   ",
			yvar, close = FALSE, wh = 3)
	f.catSink(paste0("\n   Selection = ", sex.label.txt, " age ",
			min.age, "-", max.age,
			"\n\n***** Results for total intake *****\n"), wh = 3)
	
	f.catSink("\nNumber of individuals with resp 0,1,... positive intakes",
		obj = nr.zeros, wh = 3)
	
	for (jj in c(2 : n.yvar.names, 1)){
		# sample and HI mean (sample for total is sum over rows and then 
		# calculate weighted(mean) 
		if (jj == 1)
			comp.name <- "total.intake"
		else 
			comp.name <- yvar.namesTOT[jj]
		
		if (is.null(weights.name.original))
			sample.mean <- mean(dt.spade[, comp.name])
		else
			sample.mean <- 
				weighted.mean(dt.spade[, comp.name], dt.spade[, weights.name])
		
		HI.mean <- mean(HI.total[, HI.names[jj] ])
		
		f.catSink(paste("\nFor the model fits, see the corresponding _details.txt",
				"files in", SPADE.FOLDERS[2], "\n\n"), wh = wh2pr)
		
		f.catSink(txt = paste(
				"\n\n* * *  Statistics of observed and habitual intakes  * * *",
				"\nFinal results for", yvar.namesTOT[jj], "/ ", HI.names[jj],
				"\n                           (weighted) mean intake =",
				round(sample.mean, dgts),
				"\n                             mean habitual intake =", 
				round(HI.mean, dgts),
				"\ndifference of mean HI from (weighted) sample mean =", 
				round(100 * (HI.mean - sample.mean)/sample.mean, dgts), 	"%\n\n"),
			wh = wh2pr)
		f.catSink(paste("Output table for ", HI.names[jj], "\n"), object2print =  
				f.round.table (output.list[[jj]], n.pred, dgts.distr = dgts.distr, 
					dgts.dri = dgts.dri, print.ok = FALSE),	wh = wh2pr)
		f.catSink("\n",	wh = wh2pr)
	}
	names(output.list) <- HI.names
#			f.catSink("\n\nNew spade objects:")
#			f.catSink("\nhabitual intake statistics in - ", paste(output.name, 
#							"_table", sep = ""), "\n")
#			f.catSink("\nspade output table\n")
#			if (iiprint == 1) {
#				assign(paste(output.name, "_table", sep = ""), 
#						output, pos = 1)
#				save(list = paste(output.name, "_table", sep = ""), 
#						file = paste(spade.output.path, "/", SPADE.FOLDERS[4], "/", output.name, 
#								"_table.bin", sep = ""))
#				rm.exist(paste(output.name, "_table", sep = ""), 	pos = 1)
#				options(width = width.old)
	f.catSink(paste("\nAt this moment, no bootstrap is available for",
			"confidence intervals\n"), wh = wh2pr)
	
	
	## 20201010 f.write.csv(output, spade.output.path, output.name,type="HI")
	f.write.xlsx(output.list, spade.output.path, output.name)
	save(HI.total, file = paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/",
			output.name, "_table_bin"))
	if (exists(model.name)) 
		rm.exist(model.name, pos = 1)
	if (plot.dev[1] == 4 & dev.cur()>1) graphics.off()
	rm.exist(c("spade.dt.pred", "spade.dt.ia", "spade.dt.if",
			ls(pat="spade.*.model",pos=1)))
	
	f.catSink("At this moment, no bootstrap is available for confidence intervals\n")
	f.catSink(.MESSAGE_FOLDERS, wh = wh2pr)
	
	if (!save.last.spade.ok)
		rm.exist(".Last_spade")
	rm.exist(c("DETAILS.flnm", "LOGBOOK.flnm", "spade.dt.pop",  "SPADE.FOLDERS",
			"frml_list", "info_list", "spade_INFO", "MESSAGE_FOLDERS"))
	return(invisible())
}
