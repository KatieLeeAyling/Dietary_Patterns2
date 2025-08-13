#
# Test the one part model from the manual page 57
#
rm(list=ls(a=T)[ls(a=T)!= "pkg"])
#cat("\n\nStart test_1part_man_p57 with clean workdirectory \n\n")
##print(ls(a=T))
##cat("\n\n")
save.image()

SPADE4pth <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/"
testthat.path <- paste0(SPADE4pth,"SPADE.RIVM/tests/testthat/")
SPADE.OUTPUT.PATH <- paste0(SPADE4pth,"0_SPADEtestsOUTPUT")


source(paste0(testthat.path,"f.GoldenSt.R"))

## Put the outpout outside the pacakge directory SPADE.RIVM (no SVN)  


outName <- paste0("test_",c("man_3.1_p057","man_3.1_p057_01","man_3.1_p057_02",
		"man_3.1_p057_03","man_3.1_p057_04"))

if(F){
	library(SPADE.RIVM)
	data(package="SPADE.RIVM")
	data(DNFCS)
	data(population2008)
	data(AI.men,package="SPADE.RIVM")
	data(AI.women)
	data(EAR.men)
	data(EAR.women)
	data(UL.men)
	data(UL.women)
	
	for (ii in 1:length(outName))
		switch(ii,
			# 1-part: no age.classes, no dt.pop, no weights
			f.spade(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, min.age=7, 
				max.age=69, sex.label="women",output=outName[ii],verbose=F,
				spade.output.path=SPADE.OUTPUT.PATH)
			,
			# 1-part: with age.classes and dt.pop , no weights
			f.spade(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, min.age=7, 
				max.age=69, sex.label="women",output=outName[ii],verbose=F,
				age.classes=c(6,9,13,19,30,69),dt.pop=population2008,
				spade.output.path=SPADE.OUTPUT.PATH)
			,
			# 1-part: with age.classes, dt.pop and weights
			f.spade(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, min.age=7, 
				max.age=69, sex.label="women",output=outName[ii],verbose=F,
				age.classes=c(6,9,13,19,30,69),dt.pop=population2008,
				weights.name="w_demoseas_comb_nas",
				spade.output.path=SPADE.OUTPUT.PATH),
			# 1-part: with age.classes, dt.pop, weights amd DRI's (EAR,AI and UL)
			f.spade(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, min.age=7, 
				max.age=69, sex.label="women",output=outName[ii],verbose=F,
				EAR.names=c("EAR.women","UL.women"),
				UL.names=c("EAR.women","UL.women"),
				AI.names="AI.women",	age.classes=c(6,9,13,19,30,69),
				dt.pop=population2008,	weights.name="w_demoseas_comb_nas",
				spade.output.path=SPADE.OUTPUT.PATH),
# Bootstrap with weights	/ classes / EAR / AI and UL
			f.spade.bootstrap(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, 
				min.age=7,	max.age=69, sex.label="women",output.name=outName[ii],
				age.classes=c(6,9,13,19,30,69),dt.pop=population2008,
				EAR.names=c("EAR.women","UL.women"),
				UL.names=c("EAR.women","UL.women"),
				AI.names="AI.women",	weights.name="w_demoseas_comb_nas",n.boot=25,
				spade.output.path=SPADE.OUTPUT.PATH)
		)
} else {
	cat("\n  NO RUNS WITH NEW AND OLD version of SPADE\n")
	cat("\n  To run NEW version: change if (F) into if(T) above in this script")
	cat("\n  To run OLD version: Go to SPADE-TESTTHAT and run")
	cat("   manual_p57_1part_options.R\n\n")
	cat("\nStart unit tests\n\n")
}

testthat::test_that("SPADE.RIVM test 1-part model manual p57",{
		
		SPADE4pth <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/"
		SPADE.OUTPUT.PATH <- paste0(SPADE4pth,"0_SPADEtestsOUTPUT")
		outName <- paste0("test_",c("man_3.1_p057","man_3.1_p057_01",
				"man_3.1_p057_02",	"man_3.1_p057_03","man_3.1_p057_04"))
		
		for(ii in 1:4){ # ii= 5 (bootstrap) is not in this loop
			load(paste0(SPADE.OUTPUT.PATH,"/4_R_binaries/",outName[ii],
					".table.bin"))
			testthat::expect_equal(
				get(paste0(outName[ii],".table")),	f.GoldenSt(outName[ii]),tol=0.01)
		}
		
		load(paste0(SPADE.OUTPUT.PATH,"/4_R_binaries/",outName[5],
				".boot.table.bin"))
		boot.res <- get(paste0(outName[5],".boot.table"))
		GS.boot.res <- f.GoldenSt(paste0(outName[5],".boot"))
		testthat::expect_equal(boot.res,GS.boot.res	)
		
  load(paste0(SPADE.OUTPUT.PATH,"/4_R_binaries/",outName[5],".boot.model.bin"))
		boot.model <- get(paste0(outName[5],".boot.model"))
		GSpath <- paste0("R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE-TESTTHAT/",
			"bin_GOLDEN_STANDARD/")
		load(paste0(GSpath,outName[5],".boot.model.bin"))
		GSboot.model <- get(paste0(outName[5],".boot.model"))
		testthat::expect_equivalent(names(boot.model$boot.res),
			names(GSboot.model.res$boot.res))
		testthat::expect_equal(boot.model$boot.res$LB,GSboot.model$boot.res$LB)
		testthat::expect_equal(boot.model$boot.res$UB,GSboot.model$boot.res$UB)
		cat("\n\nNew model version: ",boot.model$version)
		cat("\nOld model version: ",GSboot.model$version,"\n")
	}
)
