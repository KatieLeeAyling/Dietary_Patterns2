f.spade.tree <- function(frml.ia.supp, data, min.age = NULL, max.age = NULL,
	sex.label = NULL, user.var = NULL, weights.name = NULL, verbose = TRUE,
	supp.only.ok = TRUE, plot.dev = plot.dev, main = NULL, dgts = 3, 
	output.name = NULL, fun.name = "spade.tree",
	bootstrap.ok = bootstrap.ok, spade.output.path = SPADE.OUTPUT.PATH)
{
#---------------------------------------------------------------------------
# f.spade.tree :
#================
# function used in f.spade3 to model the supplement amounts by a regression
# tree and to predict with the fitted model
# the observed zero's of the supplement users
# f.spade.tree uses rpart (library and function)
# The tree-model is based on all positive HI's and the prediction of the
# class is done for the cases with zero's (missing values).
# Survey weights will be taken into account!!
#
# frml.is.supp = formula like s_vitamine ~ multivit_freq_win + multivit_freq_win
#                or s_vitamine ~ 1 (no regression model is used)
# data         = data may be already prepared data in f.spade3 (all remaining
#                variables are NULL, except weights.name)
#                or raw data, but then the next four parameters should be
#                specified!
#	
# Next follows the internal function spade.supp.mean which assings a 
# habitual supplement intake to individuals with at least one positive intake
# supplement users with only zeros get a zero, which will be made positive
# based on the fitted regression tree model, which is based on the HIs and
# the covariables.
#---------------------------------------------------------------------------
	########
	## 
	########
	f.supplement_mean <- function(x, supp.var.name){
		#===============================================
		# Internal function supp.mean for 1 element
		#=============================================== 
		supp.mean.one <- function(y){
			if (length(y) == sum(y == 0))
				y <- 0
			else {
				y[y == 0] <- NA
				y <- mean(y, na.rm = TRUE)
			}
			return(y)
		}
#
# Start main function, split data frame by id, assign to each id his 
# supplement.hi as follows (for one element done by supp.mean.one)
# * only zero supplement intakes 
#       set HI to zero
# * for at least one positive intake, 
#       set zeros to NA and set HI = mean, with na.rm = TRUE
		tmp.split <- split(x[, supp.var.name], x[, "id"])
		
		if (length(tmp.split) == 1)
			supp.HI <- supp.mean.one(tmp.split)
		else
			supp.HI <- as.list(sapply(tmp.split, supp.mean.one))
		
		supp.HI <- do.call(rbind, supp.HI) # named vector
		supp.HI <- 
			data.frame(id = dimnames(supp.HI)[[1]], supp.fit = as.numeric(supp.HI))
		
		return(supp.HI) 
	}
	#======================== END DEFINITION INTERNAL FUNCTION ===================
	
	dt.name <- as.character(substitute(eval(data)))[2]
	
	if (verbose) {
		w2print <- c(1, 3)  # print with f.catSink to Console and _details.txt
	} else {
		w2print <- 3       # print with f.catSink only to _details.txt
	}
	
	if (fun.name == "spade.tree"){
		if (!is.null(min.age))
			data <-f.select(data, min.age = min.age, max.age = max.age, 
				sex.label = sex.label)
		if (!is.null(user.var))
			data <- data[data[,user.var] == 1,]
		supp.var.name <- as.character(frml.ia.supp)[2]
		frml.dependent.part <- as.character(frml.ia.supp)[3]
	}
	
	supp.var.name <- as.character(frml.ia.supp)[2]
	frml.dependent.part <- as.character(frml.ia.supp)[3]
	if (fun.name == "spade.supplement")
		model.name <- "tree_model"        ### this is used in f.spade.supplement ###
	else if ((fun.name == "spade3"))
		model.name <- paste0(output.name, "_model") ### this is used in f.spade3 ###
	#
	# Next statement adds a column "supp.fit" to spade.dt.pred and is saved in yyy
	#
	yyy <- merge(spade.dt.pred, f.supplement_mean(data, supp.var.name), by = "id")
	yyy.pos <- yyy[yyy$supp.fit > 0, ]
	yyy.pos[, supp.var.name] <- yyy.pos$supp.fit
	yyy.zero <- yyy[yyy$supp.fit == 0, ]
	nrow.yyy.pos <- nrow(yyy.pos)
	nrow.yyy.zero <- nrow(yyy.zero)
#
# With the next scaling of the weights the weights are used
# in the fit as well as in the prediction on yyy.zero
# 
	wghts.rpart <<- yyy.pos[, weights.name]
	assign("yyy.pos", yyy.pos, pos = 1) # for use in function rpart

	if (frml.dependent.part != "1") {
		res.rpart <- rpart(frml.ia.supp, data = yyy.pos,	weights = wghts.rpart)
		rm("wghts.rpart", pos = 1)
#summary(res.rpart)
		f.catSink(txt = paste0(
				"\n * * * Regression tree model for amounts :\n",
				"model : ", paste(as.character(frml.ia.supp)[c(2,1,3)], collapse = ""),
				"\n\n"),	obj = res.rpart, where2print = w2print)
		
# rpart.plot made by rpart.plot from library rpart.plot
		if (plot.dev[1] > 0) {
			if (is.null(main))
				plot.title <- paste0("Regression tree for  ",supp.var.name,"  of  ",
					dt.name,"\n",.Last_spade$sex.label.txt,"  ;  age ",min.age,"-",max.age)
			else 
				plot.title <- main
			for (dev.ii in plot.dev) {
	#			if (dev.ii != 4) misschien wegdoen
					f.dev.on (dev.ii, spade.output.path, output.name)
				rpart.plot(res.rpart, type = 2, extra = 1, digits = dgts, main = plot.title)
				if (dev.ii == 2 || dev.ii == 3) graphics.off() # if plot.dev==4 don't close
				# Close pdf-file only outside spade.supplement
				if (dev.ii == 4 & fun.name != "spade.supplement") graphics.off()
			}
		}	
		## Next two lines is to identify (supp.pred) the leaves by their mean value
		## calculated by predict(res.rpart)
		yyy.pos$supp.pred <- unlist(predict(res.rpart))
		yyy.zero$supp.pred <- predict(res.rpart,yyy.zero)
		leaf.means <- unique(yyy.pos$supp.pred)
		# for each leaf : take the persons with supp.pred == jjfit
		for (jjfit in leaf.means){
			lst.yyy.zero <- yyy.zero$supp.pred == jjfit
			lst.yyy.pos <- yyy.pos$supp.pred == jjfit
			n.new <- sum(lst.yyy.zero) # only the zeros get a new value
			yyysample <- yyy.pos[lst.yyy.pos,]
			if (is.null(weights.name))
				sample.mat <- matrix(sample(yyysample$supp.fit, n.new,
						replace = TRUE), ncol = 1)
			else
				sample.mat <- matrix(sample(yyysample$supp.fit, n.new,
						replace = TRUE, prob = yyysample[, weights.name]), ncol = 1)
			
			yyy.zero[lst.yyy.zero, "supp.fit"] <- sample.mat[,1]
			
			if (!is.null(weights.name)){
				f.catSink(paste0(
						"\n* * *   leaf with mean = ", round(jjfit, dgts), "  * * *",
						"\n        weighted mean all obs of yyy.pos in leaf  = ",
						round(weighted.mean(yyysample$supp.fit,yyysample[,weights.name]), dgts),
						" (",nrow(yyysample)," obs)",
						"\n  weighted mean predictions in yyy.zerol in leaf  = ",
						round(weighted.mean(yyy.zero$supp.fit[lst.yyy.zero],
								yyy.zero[lst.yyy.zero, weights.name]),	dgts), 
						" (",sum(lst.yyy.zero)," obs)\n"), wh = 3)
			} else {
				f.catSink(paste0("\n= = =               leaf  with mean = ",jjfit,
						"\n          mean all obs of yyy.pos in leaf  = ",
						round(mean(yyy.pos$supp.fit[yyy.pos$supp.pred==jjfit]), dgts),
						" (",nrow(yyysample)," obs)",
						"\n  mean of predictions in yyy.zerol in leaf  = ",
						round(mean(yyy.zero$supp.fit[lst.yyy.zero]), dgts),
						" (",sum(lst.yyy.zero)," obs)\n"), wh = 3)
			}
			
		}
		
		if (!bootstrap.ok) {
			if (!is.null(weights.name)){
				all.supp.mean <- 
					round(weighted.mean(yyy$supp.fit,      yyy[,weights.name]), dgts)
				
				nul.supp.mean <- 
					round(weighted.mean(yyy.zero$supp.fit,  yyy.zero[,weights.name]), dgts)
				pos.supp.mean <- 
					round(weighted.mean(yyy.pos$supp.fit,  yyy.pos[,weights.name]), dgts)
				
				nul.pred.mean <- 
					round(weighted.mean(yyy.zero$supp.pred, yyy.zero[,weights.name]), dgts)
				pos.pred.mean <- 
					round(weighted.mean(yyy.pos$supp.pred, yyy.pos[,weights.name]), dgts)
			} else {
				all.supp.mean <- round(mean(yyy$supp.fit), dgts)
				
				nul.supp.mean <- round(mean(yyy.zero$supp.fit), dgts)
				pos.supp.mean <- round(mean(yyy.pos$supp.pred), dgts)
				
				nul.pred.mean <- round(mean(yyy.zero$supp.pred), dgts)
				pos.pred.mean <- round(mean(yyy.pos$supp.fit), dgts)
			}
		}
	} else { # frml.dependent.part == "1"
		res.rpart <- NULL
		yyy.zero$supp.pred <- rep(NA,nrow(yyy.zero))
		yyy.pos$supp.pred <- rep(NA,nrow(yyy.pos))
		if (!is.null (weights.name)) {
			yyy.new <- matrix(sample(yyy.pos$supp.fit, nrow(yyy.zero),
					replace = TRUE, prob = wghts.rpart), ncol = 1)
			yyy.zero$supp.fit <- as.numeric(rowMeans(yyy.new))
			yyy.zero[, "supp.fit"] <- yyy.new[,1]
			if (!bootstrap.ok){
				all.supp.mean <- 
					round(weighted.mean(yyy$supp.fit,      yyy[,weights.name]), dgts)
				nul.supp.mean <- 
					round(weighted.mean(yyy.zero$supp.fit,  yyy.zero[,weights.name]), dgts)
				pos.supp.mean <- 
					round(weighted.mean(yyy.pos$supp.fit,  yyy.pos[,weights.name]), dgts)
				
				nul.pred.mean <- 
					round(weighted.mean(yyy.zero$supp.pred, yyy.zero[,weights.name]), dgts)
				pos.pred.mean <- 
					round(weighted.mean(yyy.pos$supp.pred, yyy.pos[,weights.name]), dgts)
			}
		} else {
			yyy.new <- matrix(sample(yyy.pos$supp.fit, nrow(yyy.zero),	replace = TRUE),
				ncol = 1)
			
			yyy.zero[, "supp.fit"] <- yyy.new[,1]
			
			if (!bootstrap.ok){
				all.supp.mean <- round(mean(yyy$supp.fit), dgts)
				nul.supp.mean <- round(mean(yyy.zero$supp.fit), dgts)
				pos.supp.mean <- round(mean(yyy.pos$supp.fit), dgts)
				
				nul.pred.mean <- round(mean(yyy.zero$supp.pred), dgts)
				pos.pred.mean <- round(mean(yyy.pos$supp.pred), dgts)
			}
		}
	}
	if (!bootstrap.ok)
		if (!is.null(weights.name)) {
			f.catSink(paste0(
					"\n     weighted mean all observed supplements = ", all.supp.mean, "\n",
					"\nweighted mean observed positive supplements = ", pos.supp.mean,
					"\n    weighted mean predicted pos supplements = ", pos.pred.mean," (",
					round(100*(pos.pred.mean-pos.supp.mean)/pos.supp.mean, dgts),"%)",
					"\n   weighted mean predicted zero supplements = ", nul.pred.mean,
					"\n   weighted mean simulated zero supplements = ", nul.supp.mean,
					" (",round(100*(nul.supp.mean-nul.pred.mean)/nul.pred.mean, dgts),
					"%)\n"), where2print = 3)
		} else {
			f.catSink(paste0("\n     mean all observed supplements = ", all.supp.mean, 
					"\n",
					"\nmean observed positive supplements = ", pos.supp.mean,
					"\n    mean predicted pos supplements = ", pos.pred.mean," (",
					round(100*(pos.pred.mean-pos.supp.mean)/pos.supp.mean,3),"%)",
					"\n   mean predicted zero supplements = ", nul.pred.mean,
					"\n   mean simulated zero supplements = ", nul.supp.mean,"(",
					round(100*(nul.supp.mean-nul.pred.mean)/nul.pred.mean,3),"%)") ,
				wh = 3)
		}
	yyy[yyy[,"supp.fit"] == 0, "supp.fit" ] <- yyy.zero[,"supp.fit"]
	if (!bootstrap.ok)
		assign(model.name, list(
				frml.ia.supp      = frml.ia.supp,	   weights.name      = weights.name, 
				res.rpart.tree    = res.rpart,	      nrow.yyy.pos      = nrow.yyy.pos, 
				nrow.yyy.zero     = nrow.yyy.zero,   yyy.pos.supp.mean = pos.supp.mean, 
				yyy.zero.pred.mean = nul.pred.mean,	yyy.zero.supp.mean = nul.supp.mean), 
			pos = 1)
	else 
		assign(model.name, list(
				frml.ia.supp      = frml.ia.supp,	 weights.name      = weights.name, 
				res.rpart.tree    = res.rpart), pos = 1)
	
	if (frml.dependent.part != "1")
		rm.exist(c("yyy.pos", "wghts.rpart"))
	##
	## 20210126: Note that yyy$s_vitamine == yyy$supp.fit if the person's mean 
	##           positive intakes is equal to his first intake. 
	##           If not, the may differ!
	##           
	return(yyy[, c("id","supp.fit")])
}