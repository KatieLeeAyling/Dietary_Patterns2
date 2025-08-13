f.spade.times <- function(psample, n.ppa, weights.name = NULL, dt.pop = NULL,
	min.age = NULL, max.age = NULL, sex.label = NULL)
{
#-----------------------------------------------------------------------
# function for backtrans.nr >= 2
# to make the right spade.times for back-transformation of the
# model results with the data by pseudo sampling (Tooze et al. (2006))
# to a sample which represents as good as possible the population
# according to
# a) survey weights (if not present every one has weight 1
# b) population numbers per age unit e.g. years
#    to garantee that the number of subjects per age in the pseudo sample
#    corresponds with the numer of subjects per age in the population
#
#-----------------------------------------------------------------------
# Newest version tested 17-01-2013  (version 2.23) A.L.M. Dekkers
#-----------------------------------------------------------------------
#	
# Check if there are observations for al ages in min.age:max.age
# if not: use (slow) for-loop to handle the number of object per age correctly
	nobs.age <- table(psample$age)
	nobs.age <- data.frame(age=as.numeric(names(nobs.age)),
		nobs=as.numeric(nobs.age))
	###	if (length(nobs.age) == max.age-min.age+1)
	###		nobs.age <- data.frame(age=min.age:max.age,nobs=as.numeric(nobs.age))
	###	else {
	###		nobs.age <- data.frame(age=min.age:max.age,nobs=0*(min.age:max.age))		
	###		for (ii in 1:nrow(nobs.age))
	###			nobs.age[ii,"nobs"] <- sum(psample$age==nobs.age[ii,"age"])
	###	}
#
#	print(nobs.age)
# No weights present: set all weights to 1
#
	if (is.null(weights.name)) {
		weights.name <- "spade.weights"
		psample$spade.weights <- rep(1,nrow(psample))
# 20150903: next three lines are omitted since they are wrong
#           this effects only the case of no use of weights !!!
#           these three lines should not be here, since we assume that 
#           without weights and without population data, the sample, i.e.
#           the number of persons per age reflects the population
		for (ii in 1:nrow(nobs.age))
			psample$spade.weights[psample$age==nobs.age[ii,"age"]] <-
				mean(nobs.age$nobs)/nobs.age[ii,"nobs"]
	}
		
	#
# No population data present: 
# do nothing since we assume that the sample (with nobs per age)
# represents the population (numbers)
#
	if (!is.null(dt.pop)) {
		f.catSink("f.spade.times: population data are provided and used\n")
		if (sex.label == "both")
			dt.pop[,2] <- dt.pop$pop.male+dt.pop$pop.female
		else if (sex.label == "female" | sex.label == "women")
			dt.pop[,2] <- dt.pop[,"pop.female"]
		else
			dt.pop[,2] <- dt.pop[,"pop.male"]
		dt.pop <- dt.pop[dt.pop$age >= min.age,]
		dt.pop <- dt.pop[dt.pop$age <= max.age,]
	} 
#
# Correct the number of objects per age in the sample into the number of
# persons per age in the population
#
	sum.sample <- sum(nobs.age[,2])
#	cat("\n\n f.spade.times dt.pop is equal to (backtrans.nr==2\n\n")
	if (!is.null(dt.pop) && sum(is.na(dt.pop[,2])) == 0) {
		for (ii in 1:nrow(dt.pop)) {
			lst.sample <- psample$age == dt.pop$age[ii] 
			if (sum(lst.sample)>0)
				psample[lst.sample, weights.name] <-	psample[lst.sample,weights.name] *
					sum.sample*dt.pop[ii,2]/
					nobs.age[nobs.age[,1]==dt.pop$age[ii],2]/sum(dt.pop[,2])
		}
	}
#
# Now construct pseudo.times weighted according to the survey weights which
# are adapted to the population numbers (if given)
#
# CHANGE 0230905 If you model only children you don.t get since they are
#                oversampled a very small size of pseudo persons
#                so next line is changed into the line which makes
#                that effective n.ppa * nrow(psample) is sampled
#
# OLD	psample$pseudo.times <- ceiling(n.ppa * psample[, weights.name])
		psample$pseudo.times <- 
			ceiling(n.ppa * nrow(psample) * psample[, weights.name]/
			sum(psample[, weights.name]))
	
#
	if (F){
		cat("========== f.spade.times ==========\n")	
		cat("sample\n")
		res.sum <- table(psample$age)
		print(res.sum)
		print(round(100*res.sum/sum(res.sum),1))
		cat("PSEUDO sample\n")
		tmp <- table(psample[rep(1:nrow(psample),psample$pseudo.times),"age"])
		print(round(100*tmp/sum(tmp),1) )
		cat("population\n")
		tmp <- data.frame(t(round(100*dt.pop[,2]/sum(dt.pop[,2]),1)))
		names(tmp) <- as.character(dt.pop[,1])
		print(tmp)
		cat("========== f.spade.times ==========\n")
	}
	return(psample$pseudo.times)
}