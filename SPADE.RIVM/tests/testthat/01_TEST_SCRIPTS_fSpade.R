#
#  Test sscript f.spade  compare backtrans.nr=1 and 2 
# under various options for 
# - survey weights (weights.name) and 
# - population data (dt.pop)
#
#library(SPADE.RIVM)
devtools::load_all(paste0("R:/VPZ/sim/simhome/dekkersa/eclipse/",
		"spade4/SPADE.RIVM"))
data(DNFCS)
data(population2008)
SPADE.OUTPUT.PATH <- "R:/IVO/Afd SIM/SIMHOME/Dekkersa/Eclipse/SPADE4/00SPADEtemp"
popAllEqual <- data.frame(age=1:100,pop.male=rep(10,100),pop.female=rep(10,100))
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p1_b1",
	verbose=F,backtrans.nr=1)
set.seed(20170530)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p1_b2",
	verbose=F,backtrans.nr=2)
#f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p1_b3",
#	verbose=F,backtrans.nr=2,dt.pop=popAllEqual)

# With population data all ages
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p2_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008)
set.seed(20170530)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p2_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008)

# With age.classes
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p3_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.classes=c(6,19,30,50,69))
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p3_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.classes=c(6,19,30,50,69))

# With age.classes and weights
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p4_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.classes=c(6,19,30,50,69),
	weights.name="w_demoseas_comb_nas")
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p4_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.classes=c(6,19,30,50,69),
	weights.name="w_demoseas_comb_nas")

# With age.classes and weights  and age.classes in between of min.age / max.age
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p5_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.classes=c(19,30,50),
	weights.name="w_demoseas_comb_nas")
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p5_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.classes=c(19,30,50),
	weights.name="w_demoseas_comb_nas")

data(AI.men);data(AI.women)
data(EAR.men);data(EAR.women)
data(UL.men);data(UL.women)
# With age.classes and weights  and age.classes in between of min.age / max.age
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p6_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p6_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1)

##################  EXTRA's  ##################
### Outlier detection does not work
#f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p6_b1",
#	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
#	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
#	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
#	outlier.ok=T)
#f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p6_b2",
#	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
#	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
#	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
#	outlier.ok=T)

# options for plot.dev = 0
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p7_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=0)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p7_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=0)
# options for plot.dev = 1 (on screen)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=1)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=1)
# options for plot.dev = 2
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=2)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=2)
# options for plot.dev = 3
try(f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=3))
try(f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p8_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	plot.dev=3))
graphics.off()

# options for colours.ok=F and plot.dev=1
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p9_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	colours.ok=F,plot.dev=1)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p9_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	colours.ok=F,plot.dev=1)
# options for colours.ok=F and plot.dev=4
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p9_b1",
	verbose=F,backtrans.nr=1,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	colours.ok=F)
f.spade(folate~fp(age),"no.if",DNFCS,7,69,"male",output="test1p9_b2",
	verbose=F,backtrans.nr=2,dt.pop=population2008,age.c=c(7,9,13,18,30,50,69),
	weights.name="w_demoseas_comb_nas",EAR.names=c("EAR.men","UL.men"),
	AI.names="AI.men",	UL.names=c("UL.men","EAR.men"),dgts.distr=0,dgts.dri=1,
	colours.ok=F)