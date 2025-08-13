f.spade.sample.stats <- function(dt.spade, dt.spade.name, frml.if, y.var.name, 
	sex.label = NULL, weights.name.original, weights.name, dt.pop = NULL)
{
	### delivers six means 
	### 6 values sample.AM / sample.AM.pos / sample.AM.freq
	###          sample.AM.page / sample.AM.pos.page / sample.AM.freq.page
	###
	### From now on, we assume that the survey weights contain age
	### so here dt.pop is not used anymore.
#-------------------------------------------------------------------------
# Calculation of overall sample mean and sample means per age
#-------------------------------------------------------
# For the overall statistics there are the  following possibilities (20200529)
# where ..pos and .. freq only if frml.if != "no.of             (sam = sample)
# 1.  no weights / no dt.pop : nw.wght <- rep(1, nrow(dt.spade)        
# 2.  weights                : nw.wght <- dt.spade[, weights.name]
# 3.  no weights / pop.dt    : nw.wght <- dt.spade[, pop.weight]
	
#-----------------------------------------------------------------------------
#-------------------------------------------------------
# Start first overall statistics and then per age (pa)
#-------------------------------------------------------
	sample.AM <- sample.AM.pos <- sample.AM.freq <- NULL
	sample.AM.page <- sample.AM.pos.page <- sample.AM.freq.page <- NULL
	
	# check dt.pop if is.null(sex.label)
	if (!is.null(weights.name.original))
		if (weights.name.original == "no survey weights used")
			weights.name.original <- NULL
	if (!is.null(dt.pop) & is.null(weights.name.original)){
		# Prepare only in this case the population data for the weighing
		if (is.null(sex.label)){
			if (ncol(dt.pop) != 2)
				stop("f.spade.sample.stats: define sex.label, please")
		} else	if (sex.label == "both"){
			dt.pop[, 2] <- dt.pop[, "pop.male"] + dt.pop[, "pop.female"]
		} 	else if (sex.label == "female" | sex.label == "women"){
			dt.pop[, 2] <- dt.pop[, "pop.female"]
		}	
		dt.pop <- dt.pop[, -3]
		# Prepare dt.pop for this data set
		nobs.age <- table(dt.spade$age)
		nobs.age <- data.frame(
			age  = as.numeric(names(nobs.age)),
			nobs = as.numeric(nobs.age))
		lst <- match(nobs.age[, "age"], dt.pop[, "age"], nomatch = -1)
		lst <- lst[lst > -1]
		if (length(lst) == 0)
			stop("dt.pop does not contain any age present in the data")
		dt.pop <- dt.pop[lst,]
		
		sum.sample <- sum(nobs.age[,2])
		sum.dt.pop <- mean(dt.pop[,2])
		dt.pop[, 2] <- dt.pop[, 2] / sum.dt.pop
		dt.spade$pop.weight <- -1
		for (ii in 1:nrow(dt.pop)){
			p.age <- dt.pop[ii, "age"]
			dt.spade$pop.weight[dt.spade[, "age"] == p.age] <- 
				sum.sample * dt.pop[ii, 2] / (nobs.age[nobs.age[, 1] == p.age, 2] * sum.dt.pop)
		}
		if (sum(dt.spade$pop.weight < 0) > 0)
			stop("f.spade.sample.stats: there are negative pop.weights in data")
		dt.spade$pop.weight <- dt.spade$pop.weight / mean(dt.spade$pop.weight)
	}
	if (is.null(weights.name.original)) {
		if (is.null(dt.pop)) 
			dt.spade$nw.wght <- rep(1, nrow(dt.spade))
		else  
			dt.spade$nw.wght <- dt.spade[, "pop.weight"]
	} else # assuming weights include age !!
		dt.spade$nw.wght <- dt.spade[, weights.name]
	
	
	dt.spade <- dt.spade[order(dt.spade$age, dt.spade$id), ]
	
	sample.AM <- weighted.mean(dt.spade[, y.var.name], w = dt.spade[, "nw.wght"])
	if (frml.if != "no.if"){
		dt.freq <- dt.spade[,c("id","age", y.var.name, "nw.wght")]
		dt.freq[dt.freq[,y.var.name] > 0, y.var.name] <- 1
		dt.pos <- dt.spade[dt.spade[, y.var.name] > 0,]
		sample.AM.pos <- 
			weighted.mean(dt.pos[, y.var.name], w = dt.pos[, "nw.wght"])
		sample.AM.freq <- 
			weighted.mean(dt.freq[, y.var.name], w = dt.freq[, "nw.wght"])
	}
	
#---------------------------------------
# Start per age
#---------------------------------------
	
# Drop missing any years
	intake.class <- split(dt.spade[, y.var.name], dt.spade$age, drop = TRUE)
	w.class <-split(dt.spade[, "nw.wght"], dt.spade$age,	drop = TRUE)
	for (ii in 1:length(w.class))
		sample.AM.page[ii] <- weighted.mean(intake.class[[ii]], w.class[[ii]])
	names(sample.AM.page) <- unique(dt.spade$age)
	if (frml.if != "no.if") {
# weighted positive intakes
		dt.pos <- dt.pos[order(dt.pos$age),]
		intake.class <- split(dt.pos[, y.var.name], dt.pos$age, drop = TRUE)
		w.class <-split(dt.pos[, "nw.wght"], dt.pos$age, drop = TRUE)
		for (ii in 1:length(w.class))
			sample.AM.pos.page[ii] <- weighted.mean(intake.class[[ii]], w.class[[ii]])
		names(sample.AM.pos.page) <- as.character(unique(dt.pos$age))
# weighted freq
		f.class <- split(dt.freq[, y.var.name], dt.freq$age, drop = TRUE)
		w.class <- split(dt.freq[, "nw.wght"], dt.freq$age, drop = TRUE)
		for (ii in 1:length(w.class))
			sample.AM.freq.page[ii] <- weighted.mean(f.class[[ii]], w.class[[ii]])
		names(sample.AM.freq.page) <- as.character(unique(dt.freq$age))
	}
	
	return(list(
			sample.AM           = sample.AM, 
			sample.AM.pos       = sample.AM.pos, 
			sample.AM.freq      =	sample.AM.freq, 
			sample.AM.page      = sample.AM.page, 
			sample.AM.pos.page  = sample.AM.pos.page, 
			sample.AM.freq.page =	sample.AM.freq.page)
	)
}