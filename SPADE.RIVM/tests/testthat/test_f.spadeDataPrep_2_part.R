#' Test f.spadeDataPrep 2-part model.type = "BCNfpBBcs"
#' 
#'
f.rmSpadeData() 
pkg1 <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/spade.rivm"
pthTestData <- paste0(pkg1,"/tests/testthat/testthatData/")
DNFCS50 <- read.csv(paste0(pthTestData,"test_f.spadeDataPrep.csv"),
	header=T,dec=".",sep=";",stringsAsFactors=F)
yvarName <- "syn_fol"
tab.2 <- table(DNFCS50$age,DNFCS50$sex)
assign("tab.2",tab.2,pos=1)
pthextdata <- paste0(pkg1,"/inst/extdata/")
# ages 22 and 28 are missing

context("*** ** * f.spadeDataPrep * ** ***")
context("Right errors")
test_that("f.spadeDataPrep throws the right errors",{
		expect_error(f.spadeDataPrep(syn_fol~fp(age),"no.if",DNFCS50,20,29,"both"),
			"argument \"model.type\" is missing, with no default")
		expect_error(f.spadeDataPrep(syn_fol~fp(age),"no.if",DNFCS50,20,29,"both",
				model.type="BCNfpBBcs"),"unused argument")
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",model.type="BCNfpBBcs"),
			"argument \"yvarName\" is missing, with no default")
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",model.type="BCNfpBBcs",
				EAR.names=	"EAR.men"),"unused argument") # EAR.names should be EARnames
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="syn_fol",
				model.type="BCNfpBBcs",
				verbose=F,EARnames="EAR.men",AInames="AI.men",ULnames="UL.men",
				dt.pop=population),"unused argument") # 
	})

#############################################################################
#
# model.type="BCNfpBBcs
#
#############################################################################

context("Right objects  both / BCNfpBBcs / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="syn_fol",
			model.type="BCNfpBBcs",
			verbose=F) # test on min.age and max.age in f.spade
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol),0)
		expect_equal(table(res$age,res$sex),tab.2)
		expect_equal(nrow(spade.dt.ia) ,length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(dim(spade.dt.if),c(25,6))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex","consump",
				"syn_fol"))
		expect_null(spade.dt.pop)
		expect_error(spade.EAR.1,"object 'spade.EAR.1' not found")
		expect_error(spade.EAR.2,"object 'spade.EAR.2' not found")
		expect_error(spade.AI,"object 'spade.AI' not found")
		expect_error(spade.UL.1,"object 'spade.UL.1' not found")
		expect_error(spade.UL.2,"object 'spade.UL.2' not found")
	})

test_that("f.spadeDataPrep saves the right files and content",{
		
		res <- f.spadeDataPrep(DNFCS50,20,29,"both",yvarName="syn_fol",
			model.type="BCNfpBBcs",	verbose=F)
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol),0)
		expect_equal(table(res$age,res$sex),tab.2)
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(dim(spade.dt.if),c(50/2,6))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex","consump",
				"syn_fol"))
		expect_null(spade.dt.pop)
	})

context("Right objects  men  / BCNfpBBcs / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for men",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"men",yvarName="syn_fol",
			model.type="BCNfpBBcs",			verbose=F)
		
		expect_equal(nrow(res),sum(DNFCS50$sex==1))
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==1]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==1]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==1]),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol[DNFCS50$sex==1]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.2[tab.2[,1]>0,1]))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),length(unique(DNFCS50$id[DNFCS50$sex==1])))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex","consump",
				"syn_fol"))
		expect_null(spade.dt.pop)
	})

context("Right objects women / BCNfpBBcs / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for women",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"women",yvarName="syn_fol",
			model.type="BCNfpBBcs",	verbose=F)
		expect_equal(nrow(res),sum(DNFCS50$sex==2))
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==2]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==2]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==3]),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol[DNFCS50$sex==2]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.2[tab.2[,2]>0,2]))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),length(unique(DNFCS50$id[DNFCS50$sex==2])))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex","consump",
				"syn_fol"))
		expect_null(spade.dt.pop)
	})

##### #####                                                       ##### #####
#################   population data and one EAR, AI and UL  #################
##### #####                                                       ##### #####
pkg1 <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/spade.rivm"
pthextdata <- paste0(pkg1,"/inst/extdata/")

population2008 <- read.csv(paste0(pthextdata,"population2008.csv"),
	header=T,sep=";")

AI.men <- read.csv(paste0(pthextdata,"AI_men.csv"),header=T,sep=";")
AI.women <- read.csv(paste0(pthextdata,"AI_women.csv"),header=T,sep=";")
EAR.men <- read.csv(paste0(pthextdata,"EAR_men.csv"),header=T,sep=";")
EAR.women <- read.csv(paste0(pthextdata,"EAR_women.csv"),header=T,sep=";")
UL.men <- openxlsx::read.xlsx(paste0(pthextdata,"UL_men.xlsx"))
UL.women <- openxlsx::read.xlsx(paste0(pthextdata,"UL_women.xlsx"))

context(paste("Right content both / BCNfpBBcs / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="syn_fol",
			model.type="BCNfpBBcs",
			verbose=F,EARnames="EAR.men",AInames="AI.men",ULnames="UL.men",
			data.pop=population2008)
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol),0)
		expect_equal(table(res$age,res$sex),tab.2)
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),length(unique(DNFCS50$id)))
		if(is.null(spade.EAR.1))
			expect_true(sum(names(EAR.men)==yvarName)==0)
		if (!is.null(spade.EAR.1))
			expect_equal(nrow(spade.EAR.1),length(unique(res$age)))
		if(is.null(spade.AI))
			expect_true(sum(names(AI.men)==yvarName)==0)
		if(!is.null(names(spade.AI)))
			expect_equal(nrow(spade.AI),length(unique(res$age)))
		if(is.null(spade.UL.1))
			expect_true(sum(names(UL.men)==yvarName)==0)
		if(!is.null(names(spade.UL.1)))
			expect_equal(nrow(spade.UL.1),length(unique(res$age)))
		if(exists("spade.EAR.2"))
			expect_null(spade.EAR.2)
		if(!exists("spade.EAR.2"))
		expect_error(nrow(spade.EAR.2),"object")
	if(exists("spade.UL.2"))
		expect_null(spade.UL.2)
	if(!exists("spade.UL.2"))
		expect_error(nrow(spade.UL.2),"object")
	})

test_that("f.spadeDataPrep saves the right files and content",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="syn_fol",
			model.type="BCNfpBBcs",
			verbose=F,EARnames=c("EAR.men","UL.men"),AInames="AI.men",
			ULnames=c("UL.men","EAR.men"),	data.pop=population2008)
		
		nBoth <- length(unique(DNFCS50$age))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),length(unique(DNFCS50$id)))
		if(!is.null(names(spade.EAR.1)))
			expect_equal(nrow(spade.EAR.1),nrow(re))
		if(!is.null(names(spade.AI)))
			expect_equal(nrow(spade.AI),nBoth)
		if(!is.null(names(spade.UL.1)))
			expect_equal(nrow(spade.UL.1),nBoth)	
		if(!is.null(names(spade.EAR.2)))
			expect_equal(nrow(spade.EAR.2),nBoth)
		if(!is.null(names(spade.UL.2)))
			expect_equal(nrow(spade.UL.2),nBoth)
		rm(nBoth)
	})

context(paste("Right content men / BCNfpBBcs / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content for men",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"men",yvarName="syn_fol",
			model.type="BCNfpBBcs",	verbose=F,EARnames=c("EAR.men","UL.men"),
			AInames="AI.men",	ULnames=c("UL.men","EAR.men"),	data.pop=population2008)
		
		expect_equal(nrow(res),sum(DNFCS50$sex==1))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),length(unique(DNFCS50$id[DNFCS50$sex==1])))
		
		nMen <- length(unique(DNFCS50$age[DNFCS50$sex==1]))
		if(!is.null(names(spade.EAR.1)))
			expect_equal(nrow(spade.EAR.1),nMen)
		if(!is.null(names(spade.AI)))
			expect_equal(nrow(spade.AI),nMen)
		if(!is.null(names(spade.UL.1)))
			expect_equal(nrow(spade.UL.1),nMen)	
		if(!is.null(names(spade.EAR.2)))
			expect_equal(nrow(spade.EAR.2),nMen)
		if(!is.null(names(spade.UL.2)))
			expect_equal(nrow(spade.UL.2),nMen)
		rm(nMen)
	})

context(paste("Right content women / BCNfpBBcs / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content for women",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"women",yvarName="syn_fol",
			model.type="BCNfpBBcs",
			verbose=F,EARnames=c("EAR.women","UL.women"),AInames="AI.women",
			ULnames=c("UL.women","EAR.women"),	data.pop=population2008)
		
		nWomen <- length(unique(res$age))
		if(!is.null(names(spade.EAR.1)))
			expect_equal(nrow(spade.EAR.1),nWomen)
		if(!is.null(names(spade.AI)))
			expect_equal(nrow(spade.AI),nWomen)
		if(!is.null(names(spade.UL.1)))
			expect_equal(nrow(spade.UL.1),nWomen)	
		if(!is.null(names(spade.EAR.2)))
			expect_equal(nrow(spade.EAR.2),nWomen)
		if(!is.null(names(spade.UL.2)))
			expect_equal(nrow(spade.UL.2),nWomen)
		rm(nWomen)
	})


#############################################################################
#
# model.type="BCNfpLfp"
#
#############################################################################

context("Right objects  both / BCNfpLfp / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="syn_fol",
			model.type="BCNfpLfp",		verbose=F) # test on min.age and max.age in f.spade
		
		expect_equal(nrow(res),nrow(DNFCS50))
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol),0)
		expect_equal(table(res$age,res$sex),tab.2)
		expect_equal(nrow(spade.dt.ia) ,length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(dim(spade.dt.if),c(nrow(DNFCS50),6))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex",	"syn_fol",
				"consump"))
		expect_null(spade.dt.pop)
		expect_error(spade.EAR.1,"object 'spade.EAR.1' not found")
		expect_error(spade.EAR.2,"object 'spade.EAR.2' not found")
		expect_error(spade.AI,"object 'spade.AI' not found")
		expect_error(spade.UL.1,"object 'spade.UL.1' not found")
		expect_error(spade.UL.2,"object 'spade.UL.2' not found")
	})

test_that("f.spadeDataPrep saves the right files and content",{
		
		res <- f.spadeDataPrep(DNFCS50,20,29,"both",yvarName="syn_fol",
			model.type="BCNfpLfp",	verbose=F)
		
		expect_equal(nrow(res),nrow(DNFCS50))
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol),0)
		expect_equal(table(res$age,res$sex),tab.2)
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(dim(spade.dt.if),c(nrow(DNFCS50),6))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex",
				"syn_fol","consump"))
		expect_null(spade.dt.pop)
	})

context("Right objects  men  / BCNfpLfp / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for men",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"men",yvarName="syn_fol",
			model.type="BCNfpLfp",			verbose=F)
		
		expect_equal(nrow(res),sum(DNFCS50$sex==1))
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==1]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==1]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==1]),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol[DNFCS50$sex==1]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.2[tab.2[,1]>0,1]))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),sum(DNFCS50$sex==1))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex",
				"syn_fol","consump"))
		expect_null(spade.dt.pop)
	})

context("Right objects women / BCNfpLfp/ no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for women",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"women",yvarName="syn_fol",
			model.type="BCNfpLfp",	verbose=F)
		expect_equal(nrow(res),sum(DNFCS50$sex==2))
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==2]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==2]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==3]),0)
		expect_equal(sum(res$syn_fol-DNFCS50$syn_fol[DNFCS50$sex==2]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.2[tab.2[,2]>0,2]))
		expect_equal(nrow(spade.dt.ia),length(spade.dt.ia[,yvarName]>0))
		expect_equal(nrow(res),nrow(spade.dt.pred))
		expect_equal(nrow(spade.dt.if),sum(DNFCS50$sex==2))
		expect_identical(names(spade.dt.if),c("id","recDay","age","sex",
				"syn_fol","consump"))
		expect_null(spade.dt.pop)
	})

