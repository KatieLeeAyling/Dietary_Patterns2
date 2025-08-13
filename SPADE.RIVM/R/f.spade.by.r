#' What the function does (one line)
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spade.by <-
	function (frml.ia, frml.if=NULL, data, min.age = NULL, max.age = NULL,
		sex.label = "both", weights.name = NULL,
		lambda = NULL,	prb = c(5,  10, 25, 50, 75, 90, 95)/100, n.ppa = 250,
		ia.method="one.pos", outlier.ok = FALSE, R.ok = FALSE,
		eps.prob = 0.0001, eps.norm = 0.0001,  verbose = TRUE,
		EAR.names.male = NULL, 	AI.names.male = NULL, UL.names.male = NULL, 
		EAR.names.female = NULL, AI.names.female = NULL, UL.names.female = NULL, 
		age.classes = NULL, dt.pop = NULL, automatic.ok = TRUE, 
		plot.dev = 4, output.name = NULL,	dgts = 3, dgts.distr = 0, dgts.dri = 1, 
		spade.output.path=SPADE.OUTPUT.PATH, csv.output.path=NULL,
		bootstrap.ok = FALSE,boot3.ok = FALSE,by.formula=NULL)
{
#------------------------------------------------------------------------
# f.spade.by
# ==========
# a wrapper for f.spade with a new option by.names
# f.spade will be executed for all levels of the factor.name
# a column of data which is a factor.
#
# Attention: only    backtrans.nr = 2 is allowed, since  **
#            option  backtrans.nr = 1 causes an error **
#=================================================================	
# new option
# by.formula = formula e.g. ~sex + region + SES + season
#--------------------
# A T T E N T I O N :  with the use of e.g. season: 
#--------------------
#	at the moment SPADE needs two observations per person and
# f.spade.by eliminates all persons in a group with only one observation
# e.g. a person with two observations in two different seasons
#
# Comparison with the EAR, AI and UL is possible:
# for only male: use EAR.names.male, AI.names.male and UL.names.male
# for only female: use EAR.names.female, AI.names.female and UL.names.female	
# for > both < use:  EAR.names.male, AI.names.male and UL.names.male
#----------------------------------------------------------------------------
	
	lambda.orig <- lambda
	if (length(ls(pat="HIpseudo",pos=1))>0)
		rm(list=ls(pat="HIpseudo",pos=1),pos=1)
	y.var.name <- all.vars(frml.ia)[1]
	# get the names of the group variable from the formula in by.names
	by.names <- all.vars(by.formula) 
	n.by <- length(by.names)
	if (is.null(by.names))
		stop("f.spade.by\n   define argument by.names or use f.spade")
	spade.output.path <- f.set.paths(spade.output.path = spade.output.path,
		csv = csv.output.path, ia.method = ia.method)
		if (is.character(data)) {
		dt.name <- data
		dt <- get(data,pos=1) }
	else {
		dt.name <- as.character(substitute(eval(data)))[2]
		dt <- data
	}
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(dt), ")")
	
	if (f.is.tibble(dt))
		dt <- as.data.frame(dt)
	
	indx <- 1:nrow(dt)
	# Next if statement puts sex on first place, if sex is present!
	if (sum(by.names=="sex")==1)
		by.names <- c("sex",by.names[by.names!="sex"])
	##print(by.names)
	on.exit(if (sink.number()>0) sink(),add = TRUE)
	overview.file.name <- paste0(spade.output.path,"/", SPADE.FOLDERS[2], 
		"/spade.by.overview.", dt.name,".",y.var.name,".txt")
# check if xlsx is available to make one Excel file with
# info (Sheet 1)
# the SPADE output table for each level of each group (Sheet ...)
	if (sum(match(.packages(T),"xlsx",0)==1))
		write.excel.ok <- TRUE
	else
		write.excel.ok <- FALSE
	if (write.excel.ok){
		wb <- createWorkbook()
		addWorksheet(wb, sheetName="General Info")
		writeData(wb,sheet=1, matrix(c(dt.name,y.var.name,sex.label,min.age,
					max.age),ncol=1,dimnames=list(c("Data", "Compound", "Gender","minimum.age",
						"maximum.age"),"General Info")),rowNames = TRUE,colNames = TRUE)
	}
# Start analysis and write overview information to overview.file.name by
	for (ii in 1:n.by){
		sheet.number <- 2
		if (ii==1)
			sink(overview.file.name)
		else
			sink(overview.file.name,append = TRUE)
		assign("dt.split.lst",split(indx,dt[,by.names[ii]],drop = TRUE),pos=1)
		nms.lvls <- names(dt.split.lst)
		n.lvls <- length(dt.split.lst)
		cat ("==========\nf.spade.by\n==========\n")
		cat("\nDate       :",date())
		cat("\ndata.frame :",dt.name)
		cat("\nfactors and their levels")
		if (by.names[ii]=="sex"){
			cat("\n if factor \"sex\" is present, \"sex\" is put first")
			cat("\n sex = 1 = male // sex = 2 = female")
		}
		cat("\n",c(by.names[ii],levels(dt[,by.names[ii]])))
		sink()
		for (jj in 1:n.lvls) {
			if (by.names[ii] == "sex"){
				if (substring (nms.lvls[jj],1,1)=="1")
					nw.sex.label <- "male"
				else if (substring(nms.lvls[jj],1,1)=="2")
					nw.sex.label <- "female"
				lvl.nm <- paste0("sex_",nw.sex.label)
				if (is.null(output.name))
					dt.level.name <- paste0(dt.name,".",y.var.name,".sex_",nw.sex.label)
				else
					dt.level.name <- paste0(output.name,"_",nw.sex.label)
			} else {
				nw.sex.label <- sex.label
				lvl.nm <- paste0(by.names[ii],"_",nms.lvls[jj])
				if (is.null(output.name))
					dt.level.name <-	paste0(dt.name,".",y.var.name,".",lvl.nm)
				else 
					dt.level.name <-	paste0(output.name,lvl.nm)
			}
			sink(overview.file.name,append = TRUE)
			cat("\nf.spade.by: using data.frame",dt.level.name)
			cat("\nNumber of observations",length(dt.split.lst[[jj]]),"\n")
			sink()
			assign (dt.level.name,dt[dt.split.lst[[jj]],],pos=1)
			on.exit({if (exists(dt.level.name,where=1,inher = FALSE))
						rm(list=dt.level.name,pos=1)},	add = TRUE)
			if (by.names[1]=="sex" || nw.sex.label=="both") {
				if (nw.sex.label=="male" || nw.sex.label=="both"){
					EAR.names <- EAR.names.male
					AI.names <- AI.names.male
					UL.names <- UL.names.male
				}	else if (nw.sex.label=="female"){
					EAR.names <- EAR.names.female
					AI.names <- AI.names.female
					UL.names <- UL.names.female
				}	else 
					stop ("f.spade.by: something wrong with levels in sex")														
			} else {
				nw.sex.label <- "both" # other grouping is made
				if (nw.sex.label=="male" || nw.sex.label=="both"){
					EAR.names <- EAR.names.male
					AI.names <- AI.names.male
					UL.names <- UL.names.male
				}	else if (nw.sex.label=="female"){
					EAR.names <- EAR.names.female
					AI.names <- AI.names.female
					UL.names <- UL.names.female
				}
			}
#--------------------------------------------------------------
# set with min.group.age and max.group.age 
# the minimum and maximum age of the group for use in f.spade
#
# remove (if needed) persons with only one intake
#--------------------------------------------------------------
			dt.tmp <- get(dt.level.name,pos=1)
# take first dt. tmp for min.age <= age <= max.age
# next, check for the min.group and max.group in the new dt.tmp
			dt.tmp <- dt.tmp[dt.tmp$age >= min.age,]
			dt.tmp <- dt.tmp[dt.tmp$age <= max.age,]
			min.group.age <- max(c(min.age,min(dt.tmp$age)))
			max.group.age <- min(c(max.age,max(dt.tmp$age)))
# adapt also the age classes if presFent
			if (is.null(age.classes))
				nw.age.cl <- NULL
			else {
				nac <- length(age.classes)
# Set minimum of age.classes is min.group.age-1 
# excluding first all ages in age.classes < min.group.age
				lst <- age.classes > min.group.age
				nw.age.cl <- c(min.group.age-1,age.classes[age.classes > min.group.age])
# Continu with nw.age.cl and select ages < max.group.age
				nw.age.cl <- c(nw.age.cl[nw.age.cl < max.group.age],max.group.age)
			}
			# remove ids with one observation
			nobs.id <- table(dt.tmp$id)
			if (sum(nobs.id == 1) > 0){
				rm.ids <- names(nobs.id[nobs.id == 1])
				sink(overview.file.name,append = TRUE)
				cat(dt.level.name,"\n ***** persons with one observation removed",
					"\nThe personal ids are\n")
				print(rm.ids)
				for (idid in rm.ids)
					dt.tmp <- dt.tmp[dt.tmp$id != idid,]
				sink()
# save new dt.tmp and use this in f.spade
				assign(dt.level.name,dt.tmp,pos=1)
			}
			rm(dt.tmp)
# start f.spade for the actual group called dt.level.name
			f.spade (frml.ia = frml.ia, frml.if=frml.if, data = dt.level.name,
				min.age = min.group.age, max.age = max.group.age, sex.label = nw.sex.label, 
				weights.name=	weights.name,	lambda = lambda.orig, prb = prb, n.ppa = n.ppa,
				ia.method =	ia.method, backtrans.nr = 2, outlier.ok =
					outlier.ok, eps.prob = eps.prob, eps.norm = eps.norm,
				verbose = verbose, 
				EAR.names = EAR.names, AI.names = 	AI.names, UL.names = UL.names,
				age.classes = nw.age.cl, dt.pop = dt.pop, automatic.ok = automatic.ok,
				plot.dev = plot.dev, output.name = dt.level.name,	dgts = dgts,
				dgts.distr = dgts.distr, dgts.dri = dgts.dri, spade.output.path =
					spade.output.path, bootstrap.ok=bootstrap.ok,boot3.ok=boot3.ok)
			if (write.excel.ok) {
# Write new table in a new sheet in Excel file
				cat("f.spade.by: writing Excel output")
				addWorksheet(wb ,
					sheetName=paste0(lvl.nm,".",min.group.age,".",max.group.age))
				writeData(wb, sheet=sheet.number,
					get(paste0(dt.level.name,"_table"),pos=1),colNames = TRUE,	rowNames = TRUE)
				sheet.number <- sheet.number + 1
			}
			if (exists(paste0(dt.level.name,"_table"),where=1,inherit = FALSE)){
				rm(list=paste0(dt.level.name,"_table"),pos=1)
			}
			rm(min.group.age,max.group.age,nw.age.cl)
			if (plot.dev > 1) f.dev.off()
		} # end of jj loop
	} # end of ii loop
#
# Calculate endpoints for total sample from the intermediate results
#
	nms.list <- ls(pat="HIpseudo",pos=1)
	tmp.list <- lapply(nms.list,get)
	assign("totalHI",do.call(rbind,tmp.list),pos=1)
	totalTable <- f.spade.pseudo.calc(HI.pseudo=totalHI,dt.name=dt.name, y.var.name=
			y.var.name, prb=prb,	EAR.names=EAR.names, AI.names=AI.names, 
		UL.names=UL.names, age.classes = age.classes)
	cat("f.spade.by: writing totalTable to Excel output")
	addWorksheet(wb ,	sheetName="Total habitual intake")
	writeData(wb, sheet=sheet.number,	totalTable,colNames = TRUE,rowNames = TRUE)
#
# Add total result to Excel workbook
#
	if (write.excel.ok){
		if (is.null(output.name))
			xlsx.name <- paste0("spadeby.", dt.name,".",	y.var.name,".",min.age,".",
				max.age,".xlsx")
		else
			xlsx.name <- paste0(output.name,".xlsx")
		saveWorkbook(wb,
			paste0(spade.output.path, SPADE.FOLDERS[3], xlsx.name),	overwrite = TRUE)
	}
	if (is.null(output.name))
		rm(list=ls(pat=paste0(dt.name,".",y.var.name),pos=1),pos=1)
	else 
		rm(list=ls(pat=output.name),pos=1)
	cat(.MESSAGE_FOLDERS)
	return(invisible())
}