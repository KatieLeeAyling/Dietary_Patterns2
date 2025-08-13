f.spade.final.stats <-
	function(spadeModelFS, dtIntakeFS, output.name, where2print,
		dgts = 3,	dgts.distr = 0, dgts.dri = 1, R.ok = R.ok, 
		spade.HI.AM = NULL, spade.HI.AM.page = NULL,	spade.AM.amount.page = NULL,	
		spade.AM.freq.page = NULL, dgts.perc = 2, spade3.ok = FALSE, verboseFS = TRUE)
{
#-----------------------------------------------------------------------------
# f.spade.final.stats
# sample.AM         = (weighted)sample mean
# spade.HI.AM       = mean of spade (NA for backtrans=1 in 1-part and 2-part
#                     model weighted for population data
# dgts.perc) = mean of mean per ages weighted to population 
#                  (for backtrans=1 population data should be provided)
#-----------------------------------------------------------------------------
	# Console = 1 / logbook_txt = 2 / _details.txt = 3 / 31 = table part per age 
	# during f.spade
	# 
	if (length(where2print) != 1)
		stop("f.spade.final.stats: where2print should be of length 1")
	if (is.character(dtIntakeFS))
		dtIntakeFS <- get(dtIntakeFS, pos = 1)		
	if (is.null(spade.HI.AM))
		if (is.null(spadeModelFS$spade.HI.AM))
			spade.HI.AM <- NULL
		else
			spade.HI.AM <- spadeModelFS$spade.HI.AM
	if (is.null(spade.HI.AM.page))
		if (is.null(spadeModelFS$spade.HI.AM.page))
			spade.HI.AM.page <- NULL
		else
			spade.HI.AM.page <- spadeModelFS$spade.HI.AM.page
	if (is.null(spade.AM.amount.page))
		if (is.null(spadeModelFS$spade.AM.amount.page))
			spade.AM.amount.page <- NULL
		else
			spade.AM.amount.page <- spadeModelFS$spade.AM.amount.page
	if (is.null(spade.AM.freq.page))
		if (is.null(spadeModelFS$spade.AM.freq.page))
			spade.AM.freq.page <- NULL
		else
			spade.AM.freq.page <- spadeModelFS$spade.AM.freq.page
	##	}
	
	if (where2print == 2) {
		f.catSink(paste("\n",
				"\n========================================",
				"\n=====   Information about SPADE    =====",
				"\n========================================",
				"\nf.spade:",
				"\n   Date              =",date(),
				"\n   Version           =",spadeModelFS$version,
				{
					if (R.ok)
						"\n   Engine            = only R"
					else
						"\n   Engine            = R and Fortran"
				}) , close = FALSE , where2print = where2print)
		f.catSink(paste("\n",
				"\n========================================",
				"\n=====  Information about the data  =====",
				"\n========================================\n",
				"\n   Dataset            =",spadeModelFS$dt.name,
				"\n   Compound           =",spadeModelFS$y.var.name,
				paste0("\n   Selection          = ",spadeModelFS$sex.label.txt," ; age ",
					spadeModelFS$min.age,"-", spadeModelFS$max.age),
				{
					if (!is.null(spadeModelFS$weights.name.orig))
						paste("\n   Weights            =", spadeModelFS$weights.name.orig)
					else 				
						paste("\n   Weights            =","no weights used")
				}), close = FALSE, where2print = where2print)
		if (spadeModelFS$formula.if == "no.if")
			if (spadeModelFS$backtrans.nr == 1)
				f.catSink("\n   Backtransformation is exact", close = FALSE, wh = where2print)
			else
				f.catSink(paste0("\n   Backtransformation by pseudo-sampling,",
						"with per person ",	spadeModelFS$n.ppa, 
						"\n   pseudo persons (before use of weights and/or population data)"),
					close = FALSE, wh = where2print)
		else	if (spadeModelFS$backtrans.nr == 1) {
			f.catSink(paste(
					"\n   Backtransformation by Monte Carlo with n.ppa =", spadeModelFS$n.ppa,
					"\n   (n.ppa = number of persons per age)"), wh = where2print)
		} else
			f.catSink(paste("\n   Backtransformation by pseudo-sampling,",
					"with per person", spadeModelFS$n.ppa, "\n   pseudo persons (before use",
					"of weights and/or population data)"), close = FALSE, wh = where2print)
		
		if (!is.null(spadeModelFS$dt.pop.name)){
			f.catSink(paste("\n",
					"\n   Populaton dataset =",spadeModelFS$dt.pop.name,
					"\n                        used for post-stratification\n"), 
				close = FALSE, wh = where2print)
		} else
			f.catSink(paste("\n",
					"\n   Populaton datatset =","no population data used\n",
					"\nNumber of observations per person\n"), close = FALSE, wh = where2print)
		f.catSink(obj = data.frame(nr_obs = names(spadeModelFS$nr.obs.per.person), 
				nr_persons = as.numeric(spadeModelFS$nr.obs.per.person)), close = FALSE, 
			wh = where2print)
		if (spadeModelFS$nr.of.zeros[1] == 0)
			f.catSink("\nThere are no zeros in the sample",	close = FALSE, wh = where2print)
		else{
			f.catSink("\nNumber of individuals with their number of ZERO intakes\n",
				obj = data.frame(nr_ZERO_intakes = names(spadeModelFS$nr.of.zeros),
					nr_persons=as.numeric(spadeModelFS$nr.of.zeros)), 	
				close = FALSE, wh = where2print)
		}
		
		f.catSink(paste("\nNumber of persons available for estimation of\n",
				"the between and within person variances seems to be", 
				if (sum(spadeModelFS$nr.for.var.estim) >= 50) "O.K." else "too low", ":",
				sum(spadeModelFS$nr.for.var.estim), "\n"),	close = FALSE, wh = where2print)
		
		f.catSink(paste0(
				"\n========================================",
				"\n=====  For extra info about model  =====",
				"\n========================================",
				"\n\nSee file \n   ", output.name, "_details.txt", "\n\n"), wh = where2print)
	} 
	
	if (where2print == 31){
		# Only print to _details.txt
		if (!spade3.ok){
			tmp <- dtIntakeFS[,c("id",spadeModelFS$y.var.name)]
			tmp[tmp[, 2] > 0, 2] <- 1
			nr.pos <- table(tapply(tmp[,spadeModelFS$y.var.name], tmp$id, 
					function(x) return(sum(x > 0))))
			tmp[,2] <- 1
			nr.obs.per.person <- sort(unique(table(tmp$id)))
			tmp.tbl <-	table(dtIntakeFS$age)
			if (!is.null(spadeModelFS$pseudo.sample))
				ps.tbl <- table(spadeModelFS$pseudo.sample[
						rep(1:nrow(spadeModelFS$pseudo.sample), 
							spadeModelFS$pseudo.sample$spade.times),"age"])
			else {
				ps.tbl <- NULL
			}
			f.catSink(paste(
					"\n========================================",
					"\n=====  Extra info about the data   =====",
					"\n========================================\n"), close = FALSE, wh = 3)
			if (is.null(spadeModelFS$data.population)) {
				if (is.null(ps.tbl)) {
					tmp.tbl <-  rbind(tmp.tbl, round(100 * tmp.tbl / sum(tmp.tbl), dgts.perc),
						rep(" ", length(tmp.tbl)))
					dimnames(tmp.tbl)[[1]] <- c("nobs","%","")
					f.catSink(paste("\nNumber of observations per age\n",
							"  ((explanation of first column:\n   ",
							dimnames(tmp.tbl)[[2]][1], " is age\n   ",
							tmp.tbl[1,1],"is number of observations for age",
							dimnames(tmp.tbl)[[2]][1],"in sample\n   ", tmp.tbl[2,1],
							"is proportion(%) for age", dimnames(tmp.tbl)[[2]][1],
							"in sample))\n  "), close = FALSE, where2print = 3)
				} else {
					tmp.tbl <-  rbind(tmp.tbl,round(100*tmp.tbl/sum(tmp.tbl),0),
						round(100*ps.tbl/sum(ps.tbl),dgts.perc),	rep(" ",length(tmp.tbl)))
					dimnames(tmp.tbl)[[1]] <- c("nobs","%","% pseudo sample","")
					f.catSink(paste(
							"\nNumber of observations per age\n",
							"  ((explanation of first column:\n   ",
							dimnames(tmp.tbl)[[2]][1], " is age\n   ",
							tmp.tbl[1,1],"is number of observations for age",
							dimnames(tmp.tbl)[[2]][1],"in sample\n   ", tmp.tbl[2,1],
							"is proportion(%) for age", dimnames(tmp.tbl)[[2]][1],
							"in sample\n   ",tmp.tbl[3,1],
							"is proportion(%) for age", dimnames(tmp.tbl)[[2]][1],
							"in pseudo sample))\n"), close = FALSE, where2print = 3)
				} 
			} else {
				dt.pop <- spadeModelFS$data.population
				dt.pop <- dt.pop[dt.pop$age >= spadeModelFS$min.age,]
				dt.pop <- dt.pop[dt.pop$age <= spadeModelFS$max.age,]
				#-------------------------------------------------------------------
				# Check the ages in the data and remove missing ones from dt.pop
				# in next 2 lines
				#-------------------------------------------------------------------
				yrs.obs <- as.numeric(names(spadeModelFS$sample.AM.page))
				dt.pop <- dt.pop[match(yrs.obs,dt.pop$age),]
				if (spadeModelFS$sex.label == "both")
					dt.pop[,2] <- dt.pop[,2]+dt.pop[,3]
				else if (spadeModelFS$sex.label == "female")
					dt.pop[,2] <- dt.pop[,3]
				dgts.perc <- 2
				##				if (where2print == 3){
				if (is.null(ps.tbl)) {
					tmp.tbl <-  rbind(tmp.tbl,
						round(100 * tmp.tbl / sum(tmp.tbl), dgts.perc),
						round(100 * dt.pop[,2] / sum(dt.pop[,2]), dgts.perc), 
						rep(" ", length(tmp.tbl)))
					dimnames(tmp.tbl)[[1]] <- c("nobs", "% sample","% population","")
					f.catSink(paste(
							"\nNumber of observations per age\n",
							"  ((explanation of first column:\n   ",
							dimnames(tmp.tbl)[[2]][1], " is age\n   ",
							tmp.tbl[1,1],"is number of observations for age",
							dimnames(tmp.tbl)[[2]][1],"in sample\n   ",
							tmp.tbl[2,1],"is proportion(%) of age",
							dimnames(tmp.tbl)[[2]][1],
							"in sample\n   ",	tmp.tbl[3,1],	"is proportion(%) of age",
							dimnames(tmp.tbl)[[2]][1], "in population))\n"), close = FALSE, wh = 3)
				} else {
					tmp.tbl <-  rbind(tmp.tbl,
						round(100 * tmp.tbl / sum(tmp.tbl),dgts.perc),
						round(100 * dt.pop[,2] / sum(dt.pop[,2]),dgts.perc), 
						round(100 * ps.tbl / sum(ps.tbl),dgts.perc),	rep(" ",length(tmp.tbl)))
					dimnames(tmp.tbl)[[1]] <- c("nobs", "% sample", "% population",
						"% pseudo sample", "")
					f.catSink(paste("\nNumber of observations per age\n",
							"  ((explanation of first column:\n   ",
							dimnames(tmp.tbl)[[2]][1], " is age\n   ",
							tmp.tbl[1,1],"is number of observations for age",
							dimnames(tmp.tbl)[[2]][1],"in sample\n   ",
							tmp.tbl[2,1],"is proportion(%) of age",
							dimnames(tmp.tbl)[[2]][1],
							"in sample\n   ",	tmp.tbl[3,1],	"is proportion(%) of age",
							dimnames(tmp.tbl)[[2]][1], "in population\n   ", 
							tmp.tbl[4,1],	"is proportion(%) of age", 
							dimnames(tmp.tbl)[[2]][1], "in pseudo sample))\n"),	
						close = FALSE, wh = 3)
				}
			}
			# Next three lines are needed to print tbl.tbl in the right way
			sink(DETAILS.flnm, append = TRUE)
			print(tmp.tbl, quote = FALSE, justify = "right")
			sink()
			f.catSink(paste(
					"\nIntake amounts are modelled with all positive intakes\n",
					"For 1 - part model:\n   if there are some zeros,\n   these get all",
					"a positive value equal to 0.5 * min(positive values)\n",
					"For 2 - part model:\n   all positive amounts are used\n\n"),
				close = TRUE, wh = 3)
		}
	}
	
#-------------------------------------
# Start description of used models
#-------------------------------------
	
	if (where2print == 2){
		f.catSink(txt = paste("\n",
				"\n==================================================",
				"\n=====             Model results              =====",
				"\n==================================================",
				"\n   Model for intake amount   :",
				paste(as.character(spadeModelFS$formula.ia)[c(2,1,3)], collapse = " ")),
			where2print == where2print)
		if (spadeModelFS$formula.if[1] == "no.if")
			f.catSink("\n   Model for intake frequency: \"no.if\"",		wh = where2print)
		else if (is.null(spadeModelFS$BB.best.formula))
			f.catSink(paste("\n   Model for intake frequency:",
					as.character(spadeModelFS$formula.if)[c(2,1,3)], collapse = " "),
				wh = where2print)
		else
			f.catSink(paste("\n   Model for intake frequency:", 
					spadeModelFS$BB.best.formula[1],    ", sigma.formula =",
					spadeModelFS$BB.best.formula[2]), wh = where2print)
		
		if (is.null(spadeModelFS$weights.name.orig))
			f.catSink("\n   Survey weights            : no weights used", wh = where2print) 
		else {
			f.catSink(paste("\n   Survey weights (in column):",
					spadeModelFS$weights.name.orig,
					"in",	spadeModelFS$dt.name,
					"\n       Scaled survey weights :", spadeModelFS$weights.name.orig,
					"\n                               with sum weights =",
					sum(dtIntakeFS[,spadeModelFS$weights.name.orig])), wh = where2print)
			
			if (!is.null(spadeModelFS$weights.name.orig)) {
				f.catSink(paste("\n   Attention: weights present, the standard errors",
						"of the fitted models are\n",
						"   not valid use e.g. f.spade.bootstrap\n\n"), wh = where2print)
			}
		}
		
		if (spadeModelFS$formula.if[1] != "no.if"){
			f.catSink("\n\n=====   Model results  for frequency   =====\n\n", 
				wh = where2print)
			if (spadeModelFS$model.type=="BCNfpBBcs")
				f.catSink(obj = summary(spadeModelFS$model.fit.BB, robust = TRUE, type = "qr"),
					wh = where2print)
			if (spadeModelFS$model.type=="BCNfpLfp")
				f.catSink(obj = spadeModelFS$resLfp.if, wh = where2print)
		}
		f.catSink("\n\n=====   Model results  for  amounts    =====\n",
			close = FALSE,  wh = where2print)
		if (!is.null(spadeModelFS$lambda))
			f.catSink(paste0("\n   Box Cox transformation with lambda = ",
					round(spadeModelFS$lambda, dgts), "  (",
					as.numeric(spadeModelFS$res.BC[3]),",",	
					as.numeric(spadeModelFS$res.BC[4]),")"), close = FALSE, wh = where2print)
		
		if (!is.null(spadeModelFS$summary.model.ia)){
			spadeModelFS$model.res.ia <- 	spadeModelFS$summary.model.ia
			f.catSink(txt =
					"\n\n   Model fit of mixed effect model for the transformed amounts\n",
				obj = spadeModelFS$model.res.ia[[3]],  close = FALSE, wh = where2print)
		} 
	}
	
#
# Statistics about the overall mean and mean of means per age
#
	if (where2print == 2 || where2print == 3){
		if (!spade3.ok){
			if (spadeModelFS$formula.if != "no.if" & spadeModelFS$backtrans.nr==1) {
				f.catSink("\n\nMonte Carlo simulation statistics", wh = where2print)
				if ( !is.null(spadeModelFS$var.between.if)) {
					f.catSink("\nspade if-model   : mean intake probability",
						round(mean(f.GQlogit.inverse(spadeModelFS$fitted.nu.if,
									sqrt(spadeModelFS$var.between.if))),dgts), wh = where2print)
					f.catSink("\nspade Monte Carlo: mean of means intake probability per age",
						round(mean(as.numeric(spade.AM.freq.page)),dgts), wh = where2print)
					f.catSink("\n\nspade ia-model   : mean of means intake amount per age",
						round(mean(	f.gauss.quad(spadeModelFS$fitted.nu.ia,
									sqrt(spadeModelFS$var.between.ia + spadeModelFS$var.inner.ia),
									spadeModelFS$lambda, R.ok=R.ok),dgts)), wh = where2print)
					f.catSink("\nspade Monte Carlo: mean intake amount",round(mean(
								as.numeric(spade.AM.amount.page)),dgts), wh = where2print)
				}
			}
		}
	}
	
#
# Next part is for all three where2print options
#
	if (where2print < 4){
		if (!is.null(spadeModelFS$var.inner.ia)){
			f.catSink(paste(
					"\n   within-individual variance  =", 
					signif (spadeModelFS$var.inner.ia,dgts),
					"\n   between-individual variance =",
					signif (spadeModelFS$var.between.ia,dgts),
					"\n   ratio var.inner/var.between for intake amounts =",
					signif (spadeModelFS$var.inner.ia/spadeModelFS$var.between.ia, dgts)), 
				wh = where2print)
		} else
			f.catSink(obj = spadeModelFS$res.rpart.tree, wh = where2print)
		
		f.catSink(paste("\n",
				"\n* * *  Statistics of observed and habitual intakes  * * *",
				"\n                             (weighted) sample mean intake =", 
				round(spadeModelFS$sample.AM,dgts),
				"\n                          overall mean of habitual intakes =",
				round(spade.HI.AM, dgts),
				"\n    difference of mean HI mean from (weighted) sample mean =", 
				round(100 * (spade.HI.AM - spadeModelFS$sample.AM)/spadeModelFS$sample.AM, 
					dgts),"%\n"), wh = where2print)
	}
	
# Final table is printed in f.spade.backtrans and f.spade.backtrans2
	return(invisible())
}
