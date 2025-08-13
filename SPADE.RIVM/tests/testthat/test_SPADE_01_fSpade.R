#
# Test all options of f.spade for 1-part models
#
f.diff <- function(t1Name,t2Name,pth=pth2) {
	t1 <- f.csv(t1Name)
	t2 <- f.csv(t2Name)
	cat("\nDifferences between",t1Name,"and ",t2Name)
	cat("\nabs max difference = ",round(max(abs(t1[,-1]-t2[,-1]),na.rm=T),2),
		"\nrel max difference = ",round(100*max(abs(t1[,-1]-t2[,-1]),na.rm=T)/
				max(rbind(t1[,-1],t2[,-1]),na.rm=T),0),"%\n")
}

f.csv <- function(nm,pth=pth2) read.csv(paste0(pth,nm,".csv"),
		skip=1,header=T,sep=";")

pth <- "R:/IVO/Afd SIM/SIMHOME/Dekkersa/Eclipse/SPADE4/spade.rivm"
pth2 <-"R:/IVO/Afd SIM/SIMHOME/Dekkersa/Eclipse/SPADE4/00SPADEtemp/2_Tables/"

if(F){
	cat("\n\n************** Start calculations 01_TEST_SCRIPTS_fSpade.R\n\n")
	source(paste0(pth,"/tests/testthat/01_TEST_SCRIPTS_fSpade.R"))
}

for(ii in 1:6)
	f.diff(paste0("test1p",ii,"_b1_HI"),paste0("test1p",ii,"_b2_HI"))

cat("\n\n************** Start tests **************\n\n")


#=====================================================================
#  1. Tests on functionality (error messages)
#=====================================================================
context("SPADE.RIVM test ERRORs f.spade")
DNFCS2 <- DNFCS
DNFCS2$w_demoseas_comb_nas <- DNFCS2$w_demoseas_comb_nas+1
test_that("f.spade stops at right faults",{
		expect_error(f.spade(fp~1,"no.if",DNFCS,5,69,"male"),
			regexp="f.spade: DNFCS does not contain variable called fp")
		expect_error(f.spade(folate~1,"no.if",DNFCS,5,69,"male"),
			regexp="f.spade: min.age should be not lower than 7")
		expect_error(f.spade(folate~1,"no.if",DNFCS,7,100,"male"),
			regexp="f.spade: max.age should be not higher than 69")
		expect_error(f.spade(folate~1,"no.if",DNFCS,7,69,"fault"),
			regexp="sex.label is not correct")
		expect_error(f.spade(folate~1+SEX,fp~cs1+pp,DNFCS,7,69,"male"),
			regexp="f.spade: DNFCS does not contain variable called SEX fp pp")
		expect_error(f.spade(folate~1,folate~cs(1)+ fault,DNFCS,7,69,"fault"),
			regexp="sex.label is not correct")
		expect_error(f.spade(folate~1+sex+cs1+fp,"no.if",DNFCS,7,69,"male"),
			regexp="f.spade: DNFCS does not contain variable called fp")
	}
)

#===========================================================================
#  2. Tests on functionality which has maybe to be changed (error messages)
#===========================================================================
context("SPADE.RIVM test ERROR for outlier detection (to be done?)")
test_that("f.spade stops on ouetlier detection",{
		expect_error(f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",outlier.ok=T,
				verbose=F),regexp="object 'dt.2pos' not found")
		sink("tijdelijkOpvang.txt")
		expect_error(f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",outlier.ok=T,
				backtr=2,verbose=F), regexp="object 'dt.2pos' not found")
		sink()
	}
)

#========================================================================
#  3. Comparisons backtrans.nr=1 and backtrans.nr=2 without age.classes
#========================================================================

context("SPADE.RIVM functionality f.spade b1 and b2")
TOL=0.5
test_that("f.spade 1-part comparing backtrans.nr= 1 with 2",
	{
		expect_equal(f.csv("test1p1_b1_HI"),f.csv("test1p1_b2_HI"),tol=TOL)
		expect_equal(f.csv("test1p2_b1_HI"),f.csv("test1p2_b2_HI"),tol=TOL)
		expect_equal(f.csv("test1p3_b1_HI"),f.csv("test1p3_b2_HI"),tol=TOL)
		expect_equal(f.csv("test1p4_b1_HI"),f.csv("test1p4_b2_HI"),tol=TOL)
		expect_equal(f.csv("test1p5_b1_HI"),f.csv("test1p5_b2_HI"),tol=TOL)
		expect_equal(f.csv("test1p4_b1_HI")[3:4,-1],
			f.csv("test1p5_b1_HI")[2:3,-1],tol=TOL)
		expect_equal(f.csv("test1p6_b1_HI"),	f.csv("test1p6_b2_HI"),tol=TOL)
	}
)		


