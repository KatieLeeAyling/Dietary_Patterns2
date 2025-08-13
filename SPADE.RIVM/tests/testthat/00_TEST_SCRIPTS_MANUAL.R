# Test of new SPADE.RIVM version w.r.t. previous version

# The test is carried out by running all the scripts in the manual
# Next the output .txt files are compared with a small comparing
# function
#========================================
#=== Run first ONLY the  next 5 lines ===
#========================================
remove(list=ls())
VRSN <- "4.0.018"    # First under R-3.4.1
DATE <- "20170720"
logbook.nm <- paste0("logbook-",VRSN,".text")
#
library(SPADE.RIVM) #,lib.loc=paste0("N:/Data/Rlib_SPADE",VRSN))
print(.spade.rivm.version)

for (ii in 1:100) cat("\n")
cat("\n\n **************** C H E C K  SPADE version and date ************\n\n")
SPADE.RIVM:::.onAttach()

#=====================================
#=== Start run of SPADE for manual ===
#=====================================

start.moment <- date()

on.exit(sink())
sink(logbook.nm)
### Run all commands
pth2SPADE_test <- "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE test/"
SPADE.OUTPUT.PATH <- paste0(pth2SPADE_test,"00_SPADE.OUTPUT_v",VRSN,"_",DATE)

#---------------------------------------------------------------------
# Chapter 4 1-part model
#---------------------------------------------------------------------
data(DNFCS)
library(sas7bdat)
DNFCS.sas <- 
	read.sas7bdat("N:/DATA/R_library/SPADE.RIVM/extdata/DNFCS.sas7bdat")
max(abs(DNFCS$folate-DNFCS.sas$folate))
data(population2008)
data(AI.men)                  
data(AI.women)                
data(EAR.men)                 
data(EAR.women)               
data(UL.men)                  
data(UL.women)

# manual page 57
f.spade(frml.ia=folate~fp(age), frml.if="no.if", data=DNFCS, min.age=7, 
	max.age=69, sex.label="female",output=paste0("man_",VRSN,"_p057"))

# manual page 70
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS,min.age=7,
	max.age=69,sex.label="female", age.classes= c(6,8,13,18,30,50,69),
	dt.pop=population2008,output=paste0("man_",VRSN,"_p070"))

# manual page 72
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS,
	min.age=7, max.age=69, sex.label="female", age.classes=c(6,8,13,18,30,50,69), 
	dt.pop= population2008, weights.name="w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p072"))

# manual page 73
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS, 
	min.age=7, max.age=69, sex.label="female", 
	age.classes=c(6,8,13,18,30,50,69), dt.pop= population2008, 
	weights.name="w_demoseas_comb_nas",EAR.names=
		"EAR.women", UL.names="UL.women", AI.names="AI.women",
	output=paste0("man_",VRSN,"_p073"))

# manual page 74
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS,
	min.age=7,max.age=69,sex.label="female",age.classes= c(6,8,13,18,30,50,69), 
	dt.pop=population2008, weights.name=
		"w_demoseas_comb_nas", EAR.names=c("EAR.women",
		"UL.women"), UL.names=c("EAR.women","UL.women"),
	output=paste0("man_",VRSN,"_p074"))

# manual page 75                          
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS,
	min.age=7,max.age=69,sex.label="female",age.classes= c(18,30,50), 
	dt.pop=population2008, weights.name="w_demoseas_comb_nas", 
	EAR.names="EAR.women", UL.names="UL.women",dgts.distr=1,dgts.dri=3,output=
	paste0("man_",VRSN,"_p075"))

#-------------------------------------------------------------------------
# Chapter 5 2- part model
#-------------------------------------------------------------------------
# manual page 78
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
f.spade(frml.ia=syn_fol~fp(age),frml.if=syn_fol~cs(age),data=DNFCS,
	min.age=7,max.age=69,sex.label="female",
	output=paste0("man_",VRSN,"_p078"))

# manual page 92

if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(20140424)
f.spade.neverconsumers(
	frml.ia = alcohol~fp(age),
	frml.if = alcohol~cs(age),
	data = DNFCS,
	min.age=18, 
	max.age=69,
	sex.label="female", 
	prb=c(seq(0.25,by=0.05,to=0.50),.90,.95,.99), 
	dgts.distr=1, 
	age.classes=c(17,19,30,50,69), 
	dt.pop=population2008, 
	neveruser.name="user_alcohol",
	neveruser.index=0,
	output=paste0("man_",VRSN,"_p092"))

#-------------------------------------------------------------------------
# Chapter 6 SPADE for supplements
#-------------------------------------------------------------------------
# manual page 98
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(20140325)
f.spade.supplement (
	frml.ia.supp = s_syn_fol~age, 
	frml.if.supp = s_syn_fol~cs(age), 
	supp.user.name = "user", 
	data = DNFCS, 
	min.age = 7, 
	max.age = 69, 
	sex.label = "female", 
	dt.pop = population2008, 
	age.classes = c(6,9,13,19,30,50,69),
	output=paste0("man_",VRSN,"_p098"))

# manual page 101
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(20140325)
f.spade.supplement (
	frml.ia.supp=s_syn_fol ~ vitb_freq_win + fol_freq_win + 
		mult_freq_win + multmin_freq_win + vitb_freq_rest + 
		fol_freq_rest + mult_freq_rest + multmin_freq_rest, 
	frml.if.supp= s_syn_fol ~ cs(age), 
	supp.user.name = "user", 
	data=DNFCS, 
	min.age = 7, 
	max.age = 69, 
	sex.label = "female", 
	dt.pop = population2008, 
	age.classes = c(6,9,13,19,30,50,69), 
	weights.name = "w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p101"))

#-------------------------------------------------------------------------
# Chapter 7 3-part model
#-------------------------------------------------------------------------

# manual page 121 
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(20140325)
f.spade3 (
	frml.ia.nonsu = syn_fol ~ fp(age), 
	frml.if.nonsu = syn_fol ~ cs(age),
	frml.ia.su = syn_fol ~ fp(age), 
	frml.if.su = syn_fol ~ cs(age), 
	frml.ia.supp = s_syn_fol ~ age + vitb_freq_win + fol_freq_win +
		mult_freq_win + multmin_freq_win + vitb_freq_rest + 
		fol_freq_rest + mult_freq_rest,
	frml.if.supp = s_syn_fol ~ cs(age), 
	supp.user.name = "user", 
	data = DNFCS, 
	min.age = 7, 
	max.age = 69, 
	sex.label = "female", 
	age.classes = c(6,13,30,69), 
	weights.name = "w_demoseas_comb_nas", 
	dt.pop = population2008,
	output=paste0("man_",VRSN,"_p121"))

#-------------------------------------------------------------------------
# Chapter 8 multi-part model
#-------------------------------------------------------------------------
# Manual page p145
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed (20140416)
f.spade4(
	frml.ia.multi=c(folate~fp(age),syn_fol_eq~fp(age)),
	frml.if.multi=c("no.if",syn_fol_eq~cs(age)),
	frml.ia.supp=s_foleq ~ vitb_freq_win + fol_freq_win +
		mult_freq_win + multmin_freq_win + vitb_freq_rest + 
		fol_freq_rest +  mult_freq_rest,
	frml.if.supp = s_foleq ~ cs(age),	
	supp.user.name = "user", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex="female",
	age.classes=c(6,9,13,19,30,50,69),
	dt.pop=population2008,
	compound.name="foleq.total",
	output=paste0("man_",VRSN,"_p145"))

#-------------------------------------------------------------------------
# Chapter 9 bootstrap
#-------------------------------------------------------------------------
# Manual page p158
set.seed(20150917)
f.spade.bootstrap(frml.ia=folate~fp(age),frml.if="no.if",data=DNFCS,
	min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
	dt.pop=population2008,n.boot=250,
	output=paste0("man_",VRSN,"_p158"))

#-------------------------------------------------------------------------
# Chapter 11 excersises
#-------------------------------------------------------------------------
# Manual page p173
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age), 
	frml.if="no.if", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="male",
	weights.name="w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p173"))

# Manual page p173 b
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~1, 
	frml.if="no.if", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="male",
	weights.name="w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p173b"))

# Manual page p174
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age), 
	frml.if="no.if", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="male",
	age.classes=c(29,40),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	EAR.names="EAR.men",
	output=paste0("man_",VRSN,"_p174"))

# Manual page p175
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia=folate~fp(age), 
	frml.if="no.if", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="female",
	age.classes=c(9,15),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	AI.names="AI.men",
	prb=c(0.10,0.90),
	output=paste0("man_",VRSN,"_p175"))

# Manual page p175-b
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed=(10)
f.spade(frml.ia=syn_fol~fp(age), 
	frml.if=syn_fol~cs(age), 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="female",
	weights.name="w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p175b"))

# Manual page p176
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed=(10)
f.spade(frml.ia=syn_fol~fp(age), 
	frml.if=syn_fol~cs(age), 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="female",
	age.classes=c(29,40),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	UL.names="UL.women",
	output=paste0("man_",VRSN,"_p176"))

# Manual page p177
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed=(10)
f.spade(frml.ia=syn_fol~fp(age), 
	frml.if=syn_fol~cs(age), 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="male",
	age.classes=c(9,18),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	UL.names="UL.men",
	prb=c(0.05,0.10, 0.50, 0.75, 0.90),
	output=paste0("man_",VRSN,"_p177"))

# Manual page p177-b
if (sink.number()==0 )
	sink(logbook.nm,append=T)
f.spade(frml.ia = alcohol ~ fp(age), 
	frml.if=alcohol ~ cs(age),
	data=DNFCS, 
	min.age=7, 
	max.age=69,
	sex.label="female", 
	age.classes=c(16,19,30,50,69),
	dt.pop=population2008, 
	backtrans.nr=2,
	dgts.distr=1,
	prb=c(0.3,0.35,0.4,0.45,0.5,0.9,0.95,0.99),
	output=paste0("man_",VRSN,"_p177b"))

# Manual page p178-179
if (sink.number()==0 )
	sink(logbook.nm,append=T)

# Now redo the analysis for dt.fem, women 18-69 yr. 
# R script to do the analysis of exercise d)
# Select first all women in age 18-69 yr.
#------------
dt.fem <- f.select (DNFCS, min.age=18,max.age=69,sex="female")
#------------
# Make table of the number of non-users and users of alcohol 
# for women 18-69 yr.
#------------
table(dt.fem$user_alcohol)   
#------------
# Make a list of the ids of all women which are non-users but have
# at least one positive intake 
#------------
ids <- unique(dt.fem$id[dt.fem$user_alcohol==0 & dt.fem$alcohol > 0])
for (idid in ids) dt.fem$user_alcohol[dt.fem$id == idid] <- 1
#------------
# new code
f.spade.neverconsumers(frml.ia = alcohol~fp(age), 
	frml.if=alcohol~cs(age), neveruser.name="user_alcohol",
	neveruser.index=0, data=dt.fem, min.age=18, max.age=69,
	sex.label="female",age.classes=c(16,19,30,50,69),
	dt.pop=population2008,prb=c(0.3,0.35,0.4,0.45,0.5,0.9,0.95,0.99),
	backtrans.nr=2, dgts.distr=1,
	output=paste0("man_",VRSN,"_p178"))

# Manual page 181
if (sink.number()==0 )
	sink(logbook.nm,append=T)
dt.fem <- f.select(data=DNFCS,min.age=13,max.age=69,sex="female")
min(dt.fem$alcohol[dt.fem$alcohol>0])
lst.id <- dt.fem$id[dt.fem$alcohol > 0 & dt.fem$alcohol <= 1]
dt.fem.pos1 <- dt.fem
length(unique(lst.id))
for ( idid in lst.id){
	dt.fem.pos1 <- dt.fem.pos1[dt.fem.pos1$id != idid,]
}
f.spade.neverconsumers(frml.ia = alcohol~fp(age), 
	frml.if=alcohol~cs(age), neveruser.name="user_alcohol",
	neveruser.index=0, data=dt.fem.pos1, min.age=18, max.age=69,
	sex.label="female",age.classes=c(16,19,30,50,69),dgts.distr=1,
	dt.pop=population2008,prb=c(0.3,0.35,0.4,0.45,0.5,0.9,0.95,0.99),
	output=paste0("man_",VRSN,"_p181"))

# Manual page 182
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
f.spade.supplement(
	frml.ia.supp = s_syn_fol~age + vitb_freq_win  + vitb_freq_rest +
		fol_freq_win + fol_freq_rest + mult_freq_win+ 	mult_freq_rest + 
		multmin_freq_win + multmin_freq_rest,
	frml.if.supp = s_syn_fol~cs(age) +vitb_freq_win + vitb_freq_rest +
		fol_freq_win + fol_freq_rest + mult_freq_win+ mult_freq_rest + 
		multmin_freq_win +  multmin_freq_rest,
	supp.user.name="user", 
	data=DNFCS,
	min.age = 7,
	max.age = 69,
	sex.label = "female",
	age.classes = c(6,9,14,19,30,50,69),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	output=paste0("man_",VRSN,"_p182"))

# Manual page 184
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
f.spade3(frml.ia.nonsu = syn_fol~fp(age),
	frml.if.nonsu=syn_fol~cs(age),
	frml.ia.su=syn_fol~fp(age),
	frml.if.su=syn_fol~cs(age),
	frml.ia.supp=syn_fol~age, 
	frml.if.supp=syn_fol~cs(age),
	supp.user.name="user",
	data=DNFCS,
	min.age=7,
	max.age=69,
	sex="female",
	output=paste0("man_",VRSN,"_p184"))

# Manual page 186
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
# Select all women 7-69 from DNFCS 
# and construct DNFCS.nonsu and DNFCS.su by the following statements
DNFCS.fem <- f.select (DNFCS,min.age=7,max.age=69,sex.label="female")
DNFCS.nonsu <- subset (DNFCS.fem,user==0)
DNFCS.su <- subset(DNFCS.fem,user==1)
# Now use SPADE to estimate the habitual intake distributions
f.spade(frml.ia = syn_fol~fp(age), frml.if = syn_fol~cs(age),
	data=DNFCS.nonsu,min.age=7, max.age=69,sex="female", 
	age.class=c(6,9,13,19,30), dt.pop=population2008,
	output=paste0("man_",VRSN,"_p186"))
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
f.spade(frml.ia = syn_fol~fp(age), 
	frml.if = syn_fol~cs(age),
	data=DNFCS.su,
	min.age=7, 
	max.age=69,
	sex="female", 
	age.class =  c(6,9,13,19,30),
	dt.pop=population2008,
	output=paste0("man_",VRSN,"_p186b"))

# Manual page 189
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
if (sink.number()==0 )
	sink(logbook.nm,append=T)
set.seed(10)
f.spade.bootstrap(frml.ia=folate~fp(age), 
	frml.if="no.if", 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="female",
	age.classes=c(9,15),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	AI.names="AI.men",
	prb=c(0.10,0.90),
	n.boot=25,
	output=paste0("man_",VRSN,"_p189")) 

# Manual page 190
set.seed=(10)
DNFCS$syn_fol <- round(DNFCS$syn_fol,5)
f.spade.bootstrap(frml.ia=syn_fol~fp(age), 
	frml.if=syn_fol~cs(age), 
	data=DNFCS, 
	min.age=7, 
	max.age=69, 
	sex.label="male",
	age.classes=c(9,18),
	dt.pop=population2008,
	weights.name="w_demoseas_comb_nas",
	UL.names="UL.men",
	prb=c(0.05,0.10, 0.50, 0.75, 0.90),
	n.boot=100,
	output=paste0("man_",VRSN,"_p190")) 
sink()

###
### RUN NEXT code for zeros in 1-part model
###

f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male", age.classes=c(6,19,30,50,69),
	dt.pop=population2008,
	output.name=paste0("Z_EXTRA_zeros1part_v",VRSN,"_",DATE))

end.moment <- date()
print(start.moment)
print(end.moment)

