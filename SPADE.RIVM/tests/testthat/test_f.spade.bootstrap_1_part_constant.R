# Next testthat:: lines are to run the script
#
# testthat::test_file(paste0(pkg,"/tests/testthat/",
#   "test_f.spade.bootstrap_1_part.R"))
#------------------------------------------------------------------------------

# ATTENTION: USE ALWAYS COMPLETE PATHs in testing
SPOP  <- paste0("R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/",
	"SPADE4/0_TestOutput/")
SPADE.OUTPUT.PATH <- paste0(SPOP,"3_Logbooks/")
# Fault in f.spade.bootstrap SPADE.RIVM 3.1 next setting does not work!!
CSV.OUTPUT.PATH <- paste0("R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/",
	"SPADE4/1_CSVresults/")

devtools::load_all(paste0("R:/VPZ/sim/simhome/dekkersa/eclipse/",
  "spade4/SPADE.RIVM"))
data(DNFCS)
data(population2008)

if(!file.exists(SPOP))
	dir.create(SPOP)
if(!file.exists(paste0(SPOP,"1_Plots")))
	dir.create(paste0(SPOP,"1_Plots"))
if(!file.exists(paste0(SPOP,"2_Tables")))
	dir.create(paste0(SPOP,"2_Tables"))
if(!file.exists(SPADE.OUTPUT.PATH))
	dir.create(SPADE.OUTPUT.PATH)
if(!file.exists(paste0(SPOP,"4_R_Binaries")))
	dir.create(paste0(SPOP,"4_R_Binaries"))

if(!file.exists(CSV.OUTPUT.PATH))
	dir.create(CSV.OUTPUT.PATH)
if(!file.exists(paste0(SPOP,"5_Tests")))
	dir.create(paste0(SPOP,"5_Tests"))
testOutputPath <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE4/"
testOutputPath <- paste0(testOutputPath,"0_TestOutput/5_Tests/")

nBootTest <- 10

#=========================================================================
#             >>> >>> >>>  SPADE.RIVM  <<< <<< <<<
# Test f.spade.bootstrap 1-part with DNFCS female 7-69 (backtrans.nr=1)
#=========================================================================
sysTime <- system.time({
		set.seed(20170418)
		SPADE.RIVM::f.spade.bootstrap(
			frml.ia=folate ~ 1,frml.if="no.if",data=DNFCS,
			min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
			dt.pop=population2008,n.boot=nBootTest,
			output.name="SP4_boot_1pb1constant",
			spade.output.path=SPOP)
	}
)
sink(paste0(testOutputPath,"SP4_bootstrap_1p.txt"))
on.exit(sink())
cat("SPADE.RIVM, 1-part backtrans.nr=1, n.boot = ",nBootTest,"\n")
print(sysTime)
sink()

#=========================================================================
#             >>> >>> >>>  SPADE.RIVM 3.1  <<< <<< <<<
# Test f.spade.bootstrap 1-part with DNFCS female 7-69 (backtrans.nr=1)
#=========================================================================
sysTime <- system.time({
		set.seed(20170418)
		SPADE.RIVM::f.spade.bootstrap(
			frml.ia=folate ~ 1,frml.if="no.if",data=DNFCS,
			min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
			dt.pop=population2008,n.boot=nBootTest,output.name="SP_boot_1pb1constant",
			spade.output.path=SPADE.OUTPUT.PATH,	csv.output.path=CSV.OUTPUT.PATH)
	}
)
sink(paste0(testOutputPath,"SP4_bootstrap_1p.txt"),a=T)
on.exit(sink())
cat("SPADE.RIVM 3.1, 1-part backtrans.nr=1, n.boot = ",nBootTest,"\n")
print(sysTime)
#f.spade.boot.summary("SP_bootstrap_1p.boot.model")
sink()


#=========================================================================
#             >>> >>> >>>  SPADE.RIVM  <<< <<< <<<
# Test f.spade.bootstrap 1-part with DNFCS female 7-69 (backtrans.nr = 2)
#=========================================================================
	sysTime <- system.time({
			set.seed(20170418)
			SPADE.RIVM::f.spade.bootstrap(
				frml.ia=folate~ 1,frml.if="no.if",data=DNFCS,
				min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
				dt.pop=population2008,n.boot=nBootTest,output.name="SP4_boot_1pb2constant",
				spade.output.path=SPOP,backtrans.nr=2)
		}
	)
	sink(paste0(testOutputPath,"SP4_bootstrap_1p.txt"),a=T)
	on.exit(sink())
	cat("SPADE.RIVM, 1-part backtrans.nr=2, n.boot = ",nBootTest,"\n")
	print(sysTime)
	sink()
	
#=========================================================================
#             >>> >>> >>>  SPADE.RIVM 3.1  <<< <<< <<<
# Test f.spade.bootstrap 1-part with DNFCS female 7-69 (backtrans.nr = 2)
#=========================================================================
	sysTime <- system.time({
			set.seed(20170418)
			SPADE.RIVM::f.spade.bootstrap(
				frml.ia=folate~ 1,frml.if="no.if",data=DNFCS,
				min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
				dt.pop=population2008,n.boot=nBootTest,output.name="SP_boot_1pb2constant",
				backtrans.nr=2)
		}
	)
	sink(paste0(testOutputPath,"SP4_bootstrap_1p.txt"),a=T)
	on.exit(sink())
	cat("SPADE.RIVM 3.1, 1-part backtrans.nr=2, n.boot = ",nBootTest,"\n")
	print(sysTime)
#f.spade.boot.summary("SP_bootstrap_1p.boot.model")
	sink()
#
##################  put the output on the right place   ##################
#
print(list.files("1_CSVresults"))
print(list.files(CSV.OUTPUT.PATH))
print(list.files("bin_results"))
for(nm in list.files(CSV.OUTPUT.PATH)) {
	file.copy(from=paste0(CSV.OUTPUT.PATH,nm),to=paste0(SPOP,"2_Tables/",nm))
	file.remove(paste0(CSV.OUTPUT.PATH,nm))
}

for(nm in list.files(SPOP,patt="pdf")) {
	file.copy(from=paste0(SPOP,nm),to=paste0(SPOP,"/1_Plots/",nm))
	file.remove(paste0(SPOP,nm))
}

for(nm in list.files(SPOP,patt="txt")) {
	file.copy(from=paste0(SPOP,nm),to=paste0(SPOP,"/3_Logbooks/",nm))
	file.remove(paste0(SPOP,nm))
}

for(nm in list.files("bin_results")) {
	file.copy(from=paste0("bin_results/",nm),	
		to=paste0(SPOP,"4_R_Binaries/",nm))
}
