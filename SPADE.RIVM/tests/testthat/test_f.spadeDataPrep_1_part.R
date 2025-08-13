#' Test f.spadeDataPrep
#' 
#'
f.rmSpadeData() 
pkg1 <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/spade.rivm"
pthTestData <- paste0(pkg1,"/tests/testthat/testthatData/")
DNFCS50 <- read.csv(paste0(pthTestData,"test_f.spadeDataPrep.csv"),
	header=T,dec=".",sep=";",stringsAsFactors=F)
tab.1 <- table(DNFCS50$age,DNFCS50$sex)
assign("tab.1",tab.1,pos=1)
# ages 22 and 28 are missing

context("*** ** * f.spadeDataPrep * ** ***")
context("Right errors")
test_that("f.spadeDataPrep throws the right errors",{
		expect_error(f.spadeDataPrep(folate~fp(age),"no.if",DNFCS50,20,29,"both"),
			"argument \"model.type\" is missing, with no default")
		expect_error(f.spadeDataPrep(folate~fp(age),"no.if",DNFCS50,20,29,"both",
				model.type="BCNfp"),"unused argument")
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",model.type="BCNfp"),
			"argument \"yvarName\" is missing, with no default")
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",model.type="BCNfp",EAR.names=
					"EAR.men"),"unused argument") # EAR.names should be EARnames
		expect_error(f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="folate",
				model.type="BCNfp",	verbose=F,EARnames="EAR.men",AInames="AI.men",
				ULnames="UL.men",	dt.pop=population),"unused argument") # 
	})

context("Right objects  both / BCNfp / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="folate",model.type="BCNfp",
			verbose=F) # test on min.age and max.age in f.spade
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$folate-DNFCS50$folate),0)
		expect_equal(table(res$age,res$sex),tab.1)
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_null(spade.dt.pop)
		expect_error(spade.EAR.1,"object 'spade.EAR.1' not found")
		expect_error(spade.EAR.2,"object 'spade.EAR.2' not found")
		expect_error(spade.AI,"object 'spade.AI' not found")
		expect_error(spade.UL.1,"object 'spade.UL.1' not found")
		expect_error(spade.UL.2,"object 'spade.UL.2' not found")
	})

test_that("f.spadeDataPrep saves the right files and content",{
		
		res <- f.spadeDataPrep(DNFCS50,20,29,"both",yvarName="folate",model.type="BCNfp",
			verbose=F)
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$folate-DNFCS50$folate),0)
		expect_equal(table(res$age,res$sex),tab.1)
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_null(spade.dt.pop)
	})

context("Right objects  men  / BCNfp / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for men",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"men",yvarName="folate",model.type="BCNfp",
			verbose=F)
		expect_equal(nrow(res),24)
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==1]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==1]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==1]),0)
		expect_equal(sum(res$folate-DNFCS50$folate[DNFCS50$sex==1]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.1[tab.1[,1]>0,1]))
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_null(spade.dt.pop)
	})

context("Right objects women / BCNfp / no population data or DRI's")
test_that("f.spadeDataPrep saves the right files and content for women",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"women",yvarName="folate",
			model.type="BCNfp",	verbose=F)
		expect_equal(nrow(res),26)
		expect_equal(sum(res$id-DNFCS50$id[DNFCS50$sex==2]),0)
		expect_equal(sum(res$age-DNFCS50$age[DNFCS50$sex==2]),0)
		expect_equal(sum(res$sex-DNFCS50$sex[DNFCS50$sex==3]),0)
		expect_equal(sum(res$folate-DNFCS50$folate[DNFCS50$sex==2]),0)
		expect_equal(as.numeric(table(res$age,res$sex)),
			as.numeric(tab.1[tab.1[,2]>0,2]))
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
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

context(paste("Right content both / BCNfp / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content",{
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="folate",model.type="BCNfp",
			verbose=F,EARnames="EAR.men",AInames="AI.men",ULnames="UL.men",
			data.pop=population2008)
		
		expect_equal(nrow(res),50)
		expect_equal(sum(res$id-DNFCS50$id),0)
		expect_equal(sum(res$age-DNFCS50$age),0)
		expect_equal(sum(res$sex-DNFCS50$sex),0)
		expect_equal(sum(res$folate-DNFCS50$folate),0)
		expect_equal(table(res$age,res$sex),tab.1)
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_equal(nrow(spade.dt.pop),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.EAR.1),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.AI),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.1),length(unique(spade.dt.ia$age)))
		expect_error(nrow(spade.EAR.2),"object")
		expect_error(nrow(spade.UL.2),"object")
	})

test_that("f.spadeDataPrep saves the right files and content",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,18,35,"both",yvarName="folate",model.type="BCNfp",
			verbose=F,EARnames=c("EAR.men","UL.men"),AInames="AI.men",
			ULnames=c("UL.men","EAR.men"),	data.pop=population2008)
		
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_equal(nrow(spade.EAR.1),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.AI),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.1),length(unique(spade.dt.ia$age)))		
		expect_equal(nrow(spade.EAR.2),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.2),length(unique(spade.dt.ia$age)))
	})

context(paste("Right content men / BCNfp / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content for men",{

		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"men",yvarName="folate",model.type="BCNfp",
			verbose=F,EARnames=c("EAR.men","UL.men"),AInames="AI.men",
			ULnames=c("UL.men","EAR.men"),	data.pop=population2008)
		
		expect_equal(nrow(res),24)
		expect_equal(res,spade.dt.ia)
		expect_equal(res,spade.dt.pred)
		expect_null(spade.dt.if)
		expect_equal(nrow(spade.AI),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.1),length(unique(spade.dt.ia$age)))		
		expect_equal(nrow(spade.EAR.2),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.2),length(unique(spade.dt.ia$age)))
	})

context(paste("Right content women / BCNfp / pop data and 1 EAR", 
		"AI and UL"))
test_that("f.spadeDataPrep saves the right files and content for women",{
		
		f.rmSpadeData()
		res <- f.spadeDataPrep(DNFCS50,20,29,"women",yvarName="folate",model.type="BCNfp",
			verbose=F,EARnames=c("EAR.women","UL.women"),AInames="AI.women",
			ULnames=c("UL.women","EAR.women"),	data.pop=population2008)
		
		expect_equal(nrow(spade.dt.pop),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.EAR.1),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.AI),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.1),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.AI),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.1),length(unique(spade.dt.ia$age)))		
		expect_equal(nrow(spade.EAR.2),length(unique(spade.dt.ia$age)))
		expect_equal(nrow(spade.UL.2),length(unique(spade.dt.ia$age)))
	})