f_00_RUN_scripts_manual_NO_age <- function(version_number=NULL, spade_date=NULL,
	test_path="R:/IVO/Afd SIM/SIMHOME/Dekkersa/Eclipse/SPADE TEST"){
#===================================================================	
# The test is carried out by running all the scripts in the manual
#===================================================================	
	library(SPADE.RIVM)
	library(testthat)
	#
	# For R >= 3.6.0 to compare the results from sample which earlier results
	# we use the next line
	#
	RNGkind(sample.kind = "Rounding")
#========================================
#=== Run first ONLY the  next 5 lines ===
#========================================
	remove(list=ls(pos=1),pos=1)
	if(is.null(version_number))
		version_number <- readline(paste0("\nPlease, give version number",
				"(\"3.1\" or \"3.2.nn\"),\n"))
	if(is.null(spade_date))
		spade_date <- readline(paste0("\nPlease, give date of version",
				"(\"20150906\" or \"2017mmdd\"),\n"))
	#
	#some checks
	#
	if(as.numeric(substring(spade_date,1,4)) < 2017 & spade_date != "20150916" )
			stop("The date is wrong, should be either 2017mmdd or 20150916")
	if(as.numeric(substring(version_number,1,3)) < 3.2 & version_number != "3.1")
		stop("The version number is wrong, should be either 3.2.xx or 3.1")
	assign("SPADE.OUTPUT.PATH",
		paste0(test_path,"/00_SPADE.OUTPUT_v",version_number,"_",spade_date),pos=1)
	assign("CSV.OUTPUT.PATH",
		paste0(test_path,"/01_CSV.OUTPUT_v",version_number,"_",spade_date),pos=1)
	assign("VRSN",paste0("NO_age_",version_number),pos=1)
	logbook.nm <- paste0(test_path,"logbook_NO-age_",VRSN,".txt")
	assign("logbook.nm",logbook.nm,pos=1)
#
# load the right library, print the output paths and ask for confirmation	
#	
	if(version_number == "3.1"){
		if(match("package:SPADE.RIVM",search(),nomatch=0) > 0)
			detach(pos=match("package:SPADE.RIVM",search(),nomatch=0),unload=T)
		library(SPADE.RIVM,
			lib.loc="R:\\VPZ\\SIM\\SIMHOME\\DekkersA\\Eclipse\\SPADE test\\R_library")
	} else {
		if(match("package:SPADE.RIVM",search(),nomatch=0) > 0)
			detach(pos=match("package:SPADE.RIVM",search(),nomatch=0),unload=T)
		library(SPADE.RIVM)
	}
	for (ii in 1:100) cat("\n")
	cat("f_00_RUN_scripts_manual\n\n")
	cat("\n\n**************** C H E C K  version and date ************\n\n")
	cat("SPADE.OUTPUT.PATH = ",SPADE.OUTPUT.PATH,"\n")
	cat("  CSV.OUTPUT.PATH = ",CSV.OUTPUT.PATH,"\n")
	.spade.rivm.version <-   sessionInfo()[["otherPkgs"]]$SPADE.RIVM$Version
	cat(".spade.rivm.version =",.spade.rivm.version,"\n")
	cat("Date of the package =",packageDescription("SPADE.RIVM",fields="Date"),
		"\n")
		if(packageVersion("SPADE.RIVM") != version_number)
		stop("version numbers do not agree")
	else
   ans <- menu(c("Yes, start SPADE","No, stop"),,"Are the output paths ok?")		
	if(ans==2)
		stop("No calculations are carried out")
#=====================================
#=== Start run of SPADE for manual ===
#=====================================
	
#---------------------------------------------------------------------
# load the data
#---------------------------------------------------------------------
	data(DNFCS)
	DNFCS.sas <- sas7bdat::read.sas7bdat(
		system.file("extdata","DNFCS.sas7bdat",package="SPADE.RIVM"))
	data(population2008)
	data(AI.men)                  
	data(AI.women)                
	data(EAR.men)                 
	data(EAR.women)               
	data(UL.men)                  
	data(UL.women)
	
	on.exit(sink())
	sink(logbook.nm)
	start.moment <- date()

#---------------------------------------------------------------------
# Chapter 4 1-part model
#---------------------------------------------------------------------

# manual page 57
	f.spade(frml.ia=folate~1, frml.if="no.if", data=DNFCS, min.age=7, 
		max.age=69, sex.label="female",output=paste0("man_",VRSN,"_p057"))
	
# manual page 70
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1,frml.if="no.if",data=DNFCS,min.age=7,
		max.age=69,sex.label="female", age.classes= c(6,8,13,18,30,50,69),
		dt.pop=population2008,output=paste0("man_",VRSN,"_p070"))
	
# manual page 72
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1,frml.if="no.if",data=DNFCS,
		min.age=7, max.age=69, sex.label="female", age.classes=c(6,8,13,18,30,50,69), 
		dt.pop= population2008, weights.name="w_demoseas_comb_nas",
		output=paste0("man_",VRSN,"_p072"))
	
# manual page 73
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1,frml.if="no.if",data=DNFCS, 
		min.age=7, max.age=69, sex.label="female", 
		age.classes=c(6,8,13,18,30,50,69), dt.pop= population2008, 
		weights.name="w_demoseas_comb_nas",EAR.names=
			"EAR.women", UL.names="UL.women", AI.names="AI.women",
		output=paste0("man_",VRSN,"_p073"))
	
# manual page 74
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1,frml.if="no.if",data=DNFCS,
		min.age=7,max.age=69,sex.label="female",age.classes= c(6,8,13,18,30,50,69), 
		dt.pop=population2008, weights.name=
			"w_demoseas_comb_nas", EAR.names=c("EAR.women",
			"UL.women"), UL.names=c("EAR.women","UL.women"),
		output=paste0("man_",VRSN,"_p074"))

# manual page 75
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1,frml.if="no.if",data=DNFCS,
		min.age=7,max.age=69,sex.label="female",age.classes= c(18,30,50), 
		dt.pop=population2008, weights.name="w_demoseas_comb_nas", 
		EAR.names="EAR.women", UL.names="UL.women",dgts.distr=1,dgts.dri=3,
		output=paste0("man_",VRSN,"_p075"))
	
#-------------------------------------------------------------------------
# Chapter 5 2- part model
#-------------------------------------------------------------------------
# manual page 78
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	set.seed(10)
	f.spade(frml.ia=syn_fol~1,frml.if=syn_fol~cs1,data=DNFCS,
		min.age=7,max.age=69,sex.label="female",
		output=paste0("man_",VRSN,"_p078"))
	
# manual page 92
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	set.seed(20140424)
	f.spade.neverconsumers(
		frml.ia = alcohol~1,
		frml.if = alcohol~cs1,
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
		frml.if.supp = s_syn_fol~cs1, 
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
		frml.if.supp= s_syn_fol ~ cs1, 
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
		frml.ia.nonsu = syn_fol ~ 1, 
		frml.if.nonsu = syn_fol ~ cs1,
		frml.ia.su = syn_fol ~ 1, 
		frml.if.su = syn_fol ~ cs1, 
		frml.ia.supp = s_syn_fol ~ age + vitb_freq_win + fol_freq_win +
			mult_freq_win + multmin_freq_win + vitb_freq_rest + 
			fol_freq_rest + mult_freq_rest,
		frml.if.supp = s_syn_fol ~ cs1, 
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
		frml.ia.multi=c(folate~1,syn_fol_eq~1),
		frml.if.multi=c("no.if",syn_fol_eq~cs1),
		frml.ia.supp=s_foleq ~ vitb_freq_win + fol_freq_win +
			mult_freq_win + multmin_freq_win + vitb_freq_rest + 
			fol_freq_rest +  mult_freq_rest,
		frml.if.supp = s_foleq ~ cs1,	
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
	f.spade.bootstrap(frml.ia=folate~1,frml.if="no.if",data=DNFCS,
		min.age=7, max.age=69,sex.label="female", age.classes=c(8,12,19,30),
		dt.pop=population2008,n.boot=250,
		output=paste0("man_",VRSN,"_p158"))
	
#-------------------------------------------------------------------------
# Chapter 11 excersises
#-------------------------------------------------------------------------
# Manual page p173
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	f.spade(frml.ia=folate~1, 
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
	f.spade(frml.ia=folate~1, 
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
	f.spade(frml.ia=folate~1, 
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
	f.spade(frml.ia=syn_fol~1, 
		frml.if=syn_fol~cs1, 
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
	f.spade(frml.ia=syn_fol~1, 
		frml.if=syn_fol~cs1, 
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
	f.spade(frml.ia=syn_fol~1, 
		frml.if=syn_fol~cs1, 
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
	f.spade(frml.ia = alcohol ~ 1, 
		frml.if=alcohol ~ cs1,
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
	f.spade.neverconsumers(frml.ia = alcohol~1, 
		frml.if=alcohol~cs1, neveruser.name="user_alcohol",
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
	f.spade.neverconsumers(frml.ia = alcohol~1, 
		frml.if=alcohol~cs1, neveruser.name="user_alcohol",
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
		frml.if.supp = s_syn_fol~cs1 +vitb_freq_win + vitb_freq_rest +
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
	f.spade3(frml.ia.nonsu = syn_fol~1,
		frml.if.nonsu=syn_fol~cs1,
		frml.ia.su=syn_fol~1,
		frml.if.su=syn_fol~cs1,
		frml.ia.supp=syn_fol~age, 
		frml.if.supp=syn_fol~cs1,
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
	assign("DNFCS.fem", f.select (DNFCS,min.age=7,max.age=69,sex.label="female"),
		pos=1)
	assign("DNFCS.nonsu", subset (DNFCS.fem,user==0), pos=1)
	assign("DNFCS.su", subset(DNFCS.fem,user==1), pos=1)
# Now use SPADE to estimate the habitual intake distributions
	f.spade(frml.ia = syn_fol~1, frml.if = syn_fol~cs1,
		data=DNFCS.nonsu,min.age=7, max.age=69,sex="female", 
		age.class=c(6,9,13,19,30), dt.pop=population2008,
		output=paste0("man_",VRSN,"_p186"))
	if (sink.number()==0 )
		sink(logbook.nm,append=T)
	
	assign("DNFCS.su", subset(DNFCS.fem,user==1), pos=1)
	set.seed(10)
	f.spade(frml.ia = syn_fol~1, 
		frml.if = syn_fol~cs1,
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
	f.spade.bootstrap(frml.ia=folate~1, 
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
	assign("DNFCS",DNFCS,pos=1)
	f.spade.bootstrap(frml.ia=syn_fol~1, 
		frml.if=syn_fol~cs1, 
		data=DNFCS, 
		min.age=7, 
		max.age=69, 
		sex.label="male",
		age.classes=c(9,18),
		dt.pop=population2008,
		weights.name="w_demoseas_comb_nas",
		UL.names="UL.men",
		prb=c(0.05,0.10, 0.50, 0.75, 0.90),
		n.boot=25,
		output=paste0("man_",VRSN,"_p190")) 
	
	###
	### extra (since SPADE.RIVM 3.2) extra zeros test for 1-part model
	###
	
	f.spade(folate~1,"no.if",DNFCS,7,69,"male", age.classes=c(6,19,30,50,69),
		dt.pop=population2008,output.name=paste0("Z_EXTRA_zeros1part_v3.2"),
		spade.output.path=SPADE.OUTPUT.PATH,csv.output.pat=CSV.OUTPUT.PATH)
	
	end.moment <- date()
	print(start.moment)
	print(end.moment)
	sink()
}