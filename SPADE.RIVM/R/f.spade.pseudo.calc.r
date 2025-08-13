f.spade.pseudo.calc <-
	function(HI.pseudo, dt.name = NULL, y.var.name = NULL, prb = NULL,	
		EAR.names = NULL,	AI.names = NULL, UL.names = NULL, age.classes = NULL,	
		output.name = output.name, write.AI2.ok = TRUE, 
		spade.output.path = SPADE.OUTPUT.PATH, bootstrap.ok = FALSE)
{
#-----------------------------------------------------------------------------
# f.spade.pseudo.calc:
# function to calculate the final tables for HI's, amounts or frequencies
#
#	HI.pseudo = a data.frame with two columns first = "age" a mandatory name 
#             and the second one with one of the outcome variables: 
#             HI, amount or freq. Their names are NOT USED, but they
#             should be in the SECOND column
# 
# Initiation objects for norm: EAR / AI / UL
# NEXT 2 lines are implemented but NOT used
# Initiation res.ear3 = estimated by simulation and fixed norm EAR.names[1]
# Initiation res.ear4 = estimated by simulation and probabilistic norm
#-----------------------------------------------------------------------------
# write.AI2.ok is a BOOLEAN to indicate in case AI2=2 for a class
# file if file output.name_AI2.csv should be written
# This is only the case in f.spade3 with HI.total
# or when f.spade.pseudo.calc is needed in f.spade
# The default is therefor write.AI2.ok = TRUE
# and in f.spade3 the variable is set to FALSE where needed
#-----------------------------------------------------------------------------
# 2021_02_10: f.spade.pseudo.calc is generalized:
#             now age = 0 is allowed by working with match-function to link 
#             the persons age at the corresponding dri["age", dri] value
#=============================================================================
	f.spc <- function(HI.pseudo, dt.name, y.var.name, prb = NULL,
		EAR.names = NULL, AI.names = NULL, UL.names = NULL,	
		age.classes = NULL, output.name = output.name,	write.AI2.ok = TRUE)
	{
		#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
		# f.spc is the working heart of this function and it is called twice
		#       1) for the overall class and 2) for the defined age classes
		#- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - 
		yrs <- sort(unique(HI.pseudo$age))
		min.age <- min(yrs)
		max.age <- max(yrs)
		n.yrs <- length(yrs)
		
		if (!is.null(age.classes)){
			if (length(age.classes) - 1 > n.yrs){
				age.classes.yrs <- sort(intersect(age.classes[-1], yrs))
				age.classes <- c(age.classes[1], age.classes.yrs)
			}
		} else {
			age.classes <- c(yrs-1, yrs)
		}
		n.class <- length(age.classes) - 1
		
		no.norms <- is.null(EAR.names) & is.null(AI.names) & is.null(UL.names)
		nn.ear <- nn.ai <- nn.ul <- 0
		if (!no.norms){
			res.ear1 <- res.ear2 <- res.ai <- res.ul1 <- res.ul2 <- NULL
			#--------------------------------------------------------------------------
			# EAR                      internally use "spade.EAR.1" and "spade.EAR.2"
		 #                          this is used in f.calc.EAR.or.UL with type + nr
			#--------------------------------------------------------------------------
			if (!is.null(EAR.names)){
				nn.ear <- length(EAR.names)
				if (nn.ear > 2)
					stop("f.spade.pseudo.calc: maximum 2 EAR norms allowed")
				# use f.calc.EAR.or.UL and save immediately in res.ear1 (+ res.ear2)
				for (ii in 1:length(EAR.names))
					assign(paste0("res.ear", ii), f.calc.EAR.or.UL(HIps = HI.pseudo, 
							y.var.name = y.var.name,	age.classes = age.classes,	type = "EAR", 
							nr = ii) )
			}
			#--------------------------------------------------------------------------
			# UL                          internally use "spade.UL.1" and "spade.UL.2"
			#--------------------------------------------------------------------------
			if (!is.null(UL.names)){
				nn.ul <- length(UL.names)
				if (nn.ul>2)
					stop("f.spade.pseudo.calc: maximum 2 UL norms allowed")
				# use f.calc.EAR.or.UL and save immediately in res.ul1 (+ res.ul2)
				for (ii in 1:length(UL.names))
					assign(paste0("res.ul", ii), f.calc.EAR.or.UL(HIps = HI.pseudo,
							y.var.name = y.var.name, age.classes = age.classes,	type = "UL", 
							nr = ii) )
			}
			#--------------------------------------------------------------------------
			# AI                                             internally use "spade.AI" 
			#--------------------------------------------------------------------------
			norm.table.AI <- norm.2 <- NULL 
			norm2.start <- TRUE # variable is needed to print to external csv file
			if (!is.null(AI.names)){
				nn.ai <- length(AI.names)
				if (nn.ai > 1)
					stop("f.spade.pseudo.calc: maximum 1 AI norm allowed")
				if (exists(AI.names))
					norm.table.AI <- get("spade.AI", pos = 1)
				
			}
			
#-------------------------------
# Make age.classes for AI
#-------------------------------
			res.ai <- data.frame (AI=rep(NA,n.class),AI.p=rep(NA,n.class))
			if (sum(names(norm.table.AI)==y.var.name) > 0){
				nrm.2 <- norm.table.AI[, c("age", y.var.name)]
				nrm.2[,2] <- as.numeric(as.character(nrm.2[,2]))
				norm.2 <- split(nrm.2[,2], cut(nrm.2[,1], age.classes, include = FALSE),
					drop = TRUE)
			}
		}
		if (is.null(prb))
			prb <- c(0.05, 0.25, 0.5, 0.75, 0.95)
		n.prb <- length(prb)
		n.pred <- n.prb+1
#------------------------------------------------------------------------
# Calculation of mean and percentiles per age class based on
# pseudo sampling densities in HI.pseudo with age in  HI.pseudo$age
# Habitual Intakes  frequencies or habitual amounts in HI.pseudo[,2]
#--------------------------------------------------------------------------
		
#-----------------------------------------------
# Split HI.pseudo[,2] in age classes
#-----------------------------------------------
		HI.class <- split(HI.pseudo, cut(HI.pseudo$age,	age.classes, include = FALSE),	
			drop = TRUE)
		yrs.class <- split(yrs,cut(yrs,age.classes,include = FALSE), drop = TRUE)
		n.class <- length(HI.class)
# Start in case R.ok = TRUE for classes

		res.AM.class <- rep(-999, n.class)
		res.quant.class <- 
			data.frame(matrix(rep(-999, n.class * n.prb), nrow = n.class))		
		for (ii in 1:n.class) {
#
# NOTE: f.spade.pseudo.calc can be used for 3 results: hi, freq or amount
#       therefor HI.pseudo may contain only two columns 
#       the first one is age and the second one is one of the 3
#
			res.AM.class[ii] <- mean(HI.class[[ii]][, 2])
			res.quant.class[ii,] <- quantile(HI.class[[ii]][, 2], prb)
			median.yrs <- tapply(HI.class[[ii]][, 2],HI.class[[ii]]$age, median)
#------------------------------------------------------------------------------
# sapply can not be used since there exists classes in which the norm changes.
#------------------------------------------------------------------------------
			if (!no.norms){
#---------------------------------------------------------------
# Calculation of AI per age.class ii ((only one AI is allowed))
# norm.2 means AI norm
#---------------------------------------------------------------
				if (!is.null(norm.2)) {
					if (sum(is.na(norm.2[[ii]])) == 0) {
						if (length(norm.2[[ii]]) == length(median.yrs))
							tmpres.ai <- median.yrs >= norm.2[[ii]]
						else{
#        	print(norm.2[[ii]])
#        	print(yrs.class[[ii]])
#        	print(median.yrs)
							myrs <- sort(as.numeric(names(median.yrs)))
							tmpres.ai <- 
								data.frame(age = myrs, nrm = myrs-myrs, res.ai = myrs - 2 * myrs)
							for (kk in myrs){
#								print(yrs.class[[ii]][yrs.class[[ii]]==kk])
#								print(norm.2[[ii]][yrs.class[[ii]]==kk])
								norm.kk <- norm.2[[ii]][yrs.class[[ii]] == kk][1]
								tmpres.ai[tmpres.ai$age == kk, 2] <- norm.kk              
								tmpres.ai[tmpres.ai$age == kk, 3] <- 
									median.yrs[yrs.class[[ii]] == kk] > norm.kk
							}
#							print(tmpres.ai)
							norm.2[[ii]] <- tmpres.ai[,2]
							tmpres.ai <- tmpres.ai[,3]
							yrs.class[[ii]] <- myrs
#							print(tmpres.ai)
						} 
						
						
						if (sum(tmpres.ai == 1, na.rm = TRUE) == length(tmpres.ai))
							res.ai[ii,] <- c(norm.2[[ii]][1], 1)
						else if (sum(tmpres.ai == 1, na.rm = TRUE) == 0)
							res.ai[ii,] <- c(norm.2[[ii]][1], 0)
						else {
							res.ai[ii,] <- c(norm.2[[ii]][1], 2)
							
#------------------------------------------
# Make csv file with detailed AI results
#------------------------------------------
							if (!bootstrap.ok){
								resAI2 <- data.frame(yrs=yrs.class[[ii]],
									dri.AI = norm.2[[ii]], P50 = median.yrs,
									res.AI = as.numeric(tmpres.ai))
#							print(resAI2)
								if (write.AI2.ok){
									if (norm2.start) {
										AI2fln <- paste0(spade.output.path, "/", SPADE.FOLDERS[3], "/",
											output.name, "_AI2.csv")
										if (file.exists(AI2fln))	file.remove(AI2fln)
										write("sep=;", AI2fln)
										write(c("age", "AI", "Median", "AI.p"), AI2fln, append = TRUE, 
											sep = ";", ncol = 4)
										norm2.start <- FALSE
									} 
									write.table(resAI2, AI2fln,	na=".", append = TRUE, row.names = FALSE,
										sep = ";", col.names = FALSE)
								}
							}
						}
					} else
						res.ai[ii,] <- c(NA,NA)
				} 
#------------------
# End of AI part
#------------------
			}  # End of !no.norms
		} # End of for-loop ii in 1:n.class
		
		output <- as.matrix(cbind(res.AM.class,res.quant.class),
			nrow=length(yrs.class))
		dimnames(output)[[2]] <- c("AM",paste0("P", 100 * prb))
		if (nn.ear==1) output <- cbind(output, res.ear1)
		if (nn.ear==2)	output <- cbind(output, res.ear1, res.ear2)
		if (nn.ai==1) 	output <- cbind(output, res.ai)
		if (nn.ul==1) 	output <- cbind(output,	res.ul1)
		if (nn.ul==2)  output <- cbind(output, res.ul1, res.ul2)
		output <- data.frame(output, row.names = names(yrs.class))
		return(output)
	}
#=== ENd f.spc   =============================================================
#
# First estimate the distribution and percentages for all ages together as
# one class
#
# Note age.classes may be NULL
	if (is.null(age.classes)) {
		age.classes <- c((min(HI.pseudo$age)-1), sort(unique(HI.pseudo$age)))
	}
	output.all <- f.spc (HI.pseudo = HI.pseudo, dt.name = dt.name, 
		y.var.name = y.var.name, prb = prb, EAR.names = EAR.names, 
		AI.names = AI.names, UL.names = UL.names,	
		age.classes = c(min(age.classes), max(age.classes)),
		output.name=output.name,	write.AI2.ok=write.AI2.ok)
	if (length(age.classes) == 2) 
		return(output.all)	
	output <- f.spc (HI.pseudo  =  HI.pseudo, dt.name  =  dt.name, 
		y.var.name  = 	y.var.name, prb  =  prb, EAR.names = EAR.names, 
		AI.names = AI.names, UL.names = UL.names,	age.classes  =  age.classes,
		output.name = output.name, write.AI2.ok = write.AI2.ok)
	return(rbind(output.all, output))
}
