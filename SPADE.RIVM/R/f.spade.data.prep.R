#' Data preparation for SPADE, generates spade.dt.ia and spade.dt.if
#' 
#' This function prepares the data for the various f.spade.xyz functions
#' (e.g. f.spade,f.spade3.f.spade4,f.spade.neverconsumers) and
#' delivers all necessary data sets in the working directory 
#' spade.dt.ia, for the amounts part, 
#'              if 1-part, model.type ="BCNfp", all intakes, where zeros are 
#'                         shifted by + 0.5 * min(positive intakes)
#'              if 2-part, model.type ="BCNfpBBcs" or "BCNfpLfp"
#'                         all positive intakes, zeros are removed
#' spade.dt.if, for the frequency part, gamlss approach, which is also needed
#'              for glmer with weights, i.e. one row per id
#'              For BCNfpLfp age should be scaled inspade.dt.if and spade.dt.pred
#'              age100 <- age/100
#' spade.dt.pred to predict on one row per id
#' spade.dt.pop  the population data, which can be NULL
#' norms.ok      boolean, (for call in f.spade3 and f.spade4) if norm should
#'              be considered. This should be done only in last call to f.spade
#' spade.EAR.1
#' spade.EAR.2
#' spade.AI
#' spade.UL.1
#' spade.UL.2  
#' If these objects are not specified in the call, they will be set NULL.
#' For the 1-part model, spade.dt.if will also be set to NULL 
#' fun.name is "spade","spade3", "spade4"

#' @param data data, e.g. as used in f.spade(...,data=intakeData,...)
#' @param y.var.name name of the intake variable to be studied
#' @param min.age the minimum age in the analysis, default is NULL (bootstrap)
#' @param max.age the maximum age in the analysis, default is NULL (bootstrap)
#' @param sex	string indicating the gender to be selected 
#'        ("men"/"male","women"/"female","both")
#' @param weights.name name of the column in data with the weights, default=NULL
#' @param model.type indicates which model is used 
#'        ("BCNfp", "BCNfpBBcs", "BCNfpLfp")
#' @param backtrans.nr the number of the backtransformation
#' @param verbose default is TRUE, which means print all feedback
#' @param fun.name is "spade","spade3", "spade4"
#' @param bootstrap.ok boolean indicating wether f.spade is called by 
#'        f.spade.bootstrap (T) or not (F)
#'
#' @return assigns to working directory: spade.dt.ia (amounts) spade.dt.if (frequencies)
#'  and spade.dt.pred 
#' @examples 
#' function call
#' @export
f.spade.data.prep <- function(data, min.age = NULL, max.age = NULL,	
	sex.label = NULL, y.var.name, covarNames = NULL, weights.name = NULL, 
	model.type, dt.name = NULL, backtrans.nr, verbose = TRUE,	data.pop = NULL, 
	norms.ok = TRUE, EARnames = NULL, 	AInames = NULL, ULnames = NULL, 
	fun.name = "spade", bootstrap.ok = FALSE, boot.dt.name = NULL)
{
#========================================================================
# Constructs spade.dt.ia for use in glmer en gamlss
# Constructs spade.dt.if.gamlss for use in gamlss
# spade.dt.if is data with extra column 
#		 consump which is 1 for positive intake, otherwise 0 
# Contructs spade.dt.pred for the predictions = one row per person
#========================================================================
	if (verbose)
		wh2pr <- 1:3   #Print to Console, _logbook and _details.txt
	else
		wh2pr <- 3        #Print only to _details.txt
	if (is.null(dt.name) || !bootstrap.ok){
		# Test model.type
		if (match(model.type, c("BCNfp","BCNfpBBcs","BCNfpLfp", "treeBBcs"), 
			nomatch = -1) == -1){
			cat("\n--> f.spadePrepData: please, correct your call to SPADE")
			cat("\n-->    for modelling a constant in the frequency part")
			cat("\n-->    use: frml.if = compound ~ cs1\n\n")
			stop("\nf.spadePrepData: correct your call to f.spade")
		}
		counts.ids <- table(data$id)
		ids <- as.numeric(names(counts.ids))
		n.ids <- length(ids) # number of unique persons in data
		nmsData <- names(data)
		data <- cbind(id = data[,"id"],
			recDay = as.vector(unlist(lapply(counts.ids, seq ,from = 1, by = 1))),
			data[,nmsData != "id"])
		# check if weights are normalized
		if (!is.null(weights.name) & fun.name == "spade" ){
			if (round(sum(data[,weights.name]),0) != nrow(data))
				stop("weights should be normalized, i.e. weigh <- weigh/mean(weigh)")
		}
# Select the data needed in the model and omit other variables
# Note min.age = max.age = NULL is allowed
		data <- f.select(data, min.age = min.age, max.age = max.age, 
			sex.label = sex.label)
		
#-------------------------------------------------
# Describe:
# - number of individuals with their number of (non)-zero intakes in data
#----------------------------------------------------------------------------
		names2select <- 
			unique( c("id","age", "sex", y.var.name, covarNames, weights.name) )
		if (!is.na(match("cs1", names2select)))
			names2select <- names2select[names2select != "cs1"]
		if (!is.null(min.age) && !is.null(max.age))
			dt.tmp <- data[, names2select]
		else {
			if ( sum(covarNames == "age") > 0)
				covarNames <- covarNames[covarNames != "age"]
			dt.tmp <- data[, c("id", "sex", y.var.name,  covarNames, weights.name)]
		}
		dt.tmp$freq <- dt.tmp[, y.var.name]
		dt.tmp[dt.tmp[,"freq"] > 0, "freq"] <- 1
		if (fun.name == "spade" || (!bootstrap.ok & !is.null(boot.dt.name))){
			nr.obs <- table(table(dt.tmp$id)) # save this in .Last_spade (for manual)
			f.catSink("Number of observations per person\n", 
				object2print = data.frame(nr_obs = names(nr.obs), 
					nr_persons = as.numeric(nr.obs)), where2print= wh2pr)
			if ( sum(dt.tmp[, y.var.name] == 0) > 0){
				nr.zero <- table(tapply(dt.tmp[, y.var.name], dt.tmp$id,
						function(x) sum(x == 0)))
				f.catSink("\nNumber of individuals with their number of ZERO intakes\n",
					object2print = data.frame(nr_ZERO_intakes = names(nr.zero),
						nr_persons=as.numeric(nr.zero)), where2print = wh2pr)
			} else {
				f.catSink("\nThere are no zeros in the sample\n", where2print = wh2pr)
				nr.zero <- 0
			}
			tmp2 <- table(table(data[data[, y.var.name] > 0, "id"]))
			if (match("1", names(tmp2), nomatch = 0) > 0)
				tmp2 <- tmp2[names(tmp2) != "1"]
			f.catSink(paste("\nNumber of persons available for estimation of\n",
					"the between and within person variances seems to be", 
					if (sum(tmp2) >= 50) "O.K." else "too low", ":",
					sum(tmp2), "\n\n"), where2print = wh2pr)
			.Last_spade <- get(".Last_spade", pos = 1)
			.Last_spade$nr.obs.per.person <- nr.obs
			.Last_spade$nr.of.zeros <- nr.zero
			.Last_spade$nr.for.var.estim = sum(tmp2)
			assign(".Last_spade", .Last_spade, pos = 1)
			rm(tmp2)
		}
		col2select <- unique(
			c("id","recDay","age","sex",	y.var.name, covarNames, weights.name))
		ndx <- match(names(data), col2select)
		data <- data[,col2select[ndx[!is.na(ndx)]]]
		
#		cat("data frame before removing missings")
#		print(dim(data))
#		data <- na.omit(data)
#		cat("data frame  after removing missings")
#		print(dim(data))
	}
#------------------------------------------------------------------------
# model.type is 1-part model                                      ("BCNfp")
#------------------------------------------------------------------------
	nr.zeros <- sum(data[,y.var.name] == 0)
	if (model.type == "BCNfp"){
		if (nr.zeros > 0.10 * nrow(data))
			stop("Use a 2-part model, since there are ", nr.zeros, 
				" (",round(100*nr.zeros/nrow(data),1), "%) zeros in your data.")
		else if (nr.zeros > 0.05 * nrow(data))
			warning (paste0("Consider using a 2-part model, since there are ", nr.zeros, 
					" (",round(100 * nr.zeros/nrow(data),1), "%) zeros in your data."))
		# Substitue few zeros in the 1-part model be half the positive minimum
		if (nr.zeros > 0 & max(data[, y.var.name]) > 0)
			data[data[,y.var.name] == 0, y.var.name] <-	
				0.5 * min(	data[data[,y.var.name] > 0, y.var.name])
		spade.dt.ia <- data
		spade.dt.if <- NULL
	} else {
#------------------------------------------------------------------------
# model.type is 2-part Beta-Binomial model                  ("BCNfpBBcs")
# model.type is 2-part logistic model                       ("BCNfpLfp")
#------------------------------------------------------------------------
		if (nr.zeros == 0){
			message("\nf.spade:           ATTENTION")
			message("\n        ", y.var.name," contains only positive intakes")
			message("\n        ","use a 1-part model with frml.if=\"no.if\"\n")
			stop("Please: read message and use a 1-part model") 
		} else if (nr.zeros < 0.05 * nrow(data)) {
			warning("\n f.spade: very few zeroes (< 5%), try a 1-part model\n",
				"   especially when there is no convergence in glim.fit.",immediate. = TRUE)
			f.catSink(paste0("\n f.spade: very few zeroes (< 5%), try a 1-part model\n",
					"   especially when there is no convergence in glim.fit.\n"), 
				where2print = c(2,3))
		}
		#------------------------------------------------------------------------
		# Prepare spade.dt.if
		#------------------------------------------------------------------------
		tmp <- split(1:nrow(data), as.factor(data$id))
		spade.dt.if <- 
			data[as.vector(unlist(sapply(tmp, min))), names(data) != y.var.name]
		tmp <- data.frame(id = data$id, consump = data[, y.var.name])
		tmp$consump[tmp$consump > 0] <- 1
		spade.dt.if$consump <- tapply(tmp$consump,tmp$id,mean)
		spade.dt.if$yyy <- as.matrix(data.frame(
				yy.c  = as.vector(tapply(tmp$consump,tmp$id, sum)),
				yy.noc= as.vector(table(tmp$id) - tapply(tmp$consump, tmp$id, sum))))
		names(spade.dt.if)[ncol(spade.dt.if)] <- y.var.name
		spade.dt.ia <- data[data[,y.var.name] > 0 ,]
	}
	
	spade.dt.pred <- f.data.one.obs.pp(data)
	
	if (model.type=="BCNfpLfp") {		
		ageScale <- sd(data$age)
		spade.dt.pred$ageScaled <- spade.dt.pred$age/ageScale
		spade.dt.if$ageScaled <- spade.dt.if$age/ageScale
	}
	assign("spade.dt.ia",   spade.dt.ia,   pos = 1)
	assign("spade.dt.pred", spade.dt.pred, pos = 1)
	assign("spade.dt.if",   spade.dt.if,   pos = 1)
	if (!is.null(data.pop))
		assign("spade.dt.pop", data.pop, pos = 1)
	else
		assign("spade.dt.pop", NULL, pos = 1)
	
	# Handle the norms for norms.ok = TRUE
	if (norms.ok){
#-----
# EAR
#-----
		
		if (!is.null(EARnames)){
			assign("spade.EAR.1", get(EARnames[1], pos = 1),	pos = 1)
			if (is.na( match(y.var.name, names(spade.EAR.1)) )){
				tmp.df <- data.frame(age = 0:100, comp = NA)
				names(tmp.df)[2] <- y.var.name
				assign("spade.EAR.1", data.frame(age = 0:100, comp = NA), pos = 1)
			}
			#
			# EAR2
			#
			if (length(EARnames)==2){
				assign("spade.EAR.2", get(EARnames[2], pos = 1), pos = 1)
				if (is.na(match(y.var.name, names(spade.EAR.2)))){
					tmp.df <- data.frame(age = 0:100, comp = NA)
					names(tmp.df)[2] <- y.var.name
					assign("spade.EAR.2", data.frame(age = 0:100, comp = NA), pos = 1)
				}
			}
		}
#-----
# AI
#-----
		if (!is.null(AInames)){
			assign("spade.AI", get(AInames[1], pos = 1), pos = 1)
			if (is.na(match(y.var.name,names(spade.AI)))){
				tmp.df <- data.frame(age = 0:100, comp = NA)
				names(tmp.df)[2] <- y.var.name
				assign("spade.AI", data.frame(age = 0:100, comp = NA), pos = 1)
			}
		}
#-----
# UL
#-----
		if (!is.null(ULnames)){
			assign("spade.UL.1", get(ULnames[1], pos = 1),	pos = 1)
			if (is.na(match(y.var.name,names(spade.UL.1)))){
				tmp.df <- data.frame(age = 0:100, comp = NA)
				names(tmp.df)[2] <- y.var.name
				assign("spade.UL.1", data.frame(age = 0:100, comp = NA), pos = 1)
			}
			#
			# UL2
			#
			if (length(ULnames)==2){
				assign("spade.UL.2", get(ULnames[2], pos = 1),	pos = 1)
				if (is.na(match(y.var.name,names(spade.UL.2)))){
					tmp.df <- data.frame(age = 0:100, comp = NA)
					names(tmp.df)[2] <- y.var.name
					assign("spade.UL.2", data.frame(age = 0:100, comp = NA), pos = 1)
				}
			}
		}
	}
	return(data)
}