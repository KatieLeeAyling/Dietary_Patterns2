#
# Test glmer voor fp met 0/1 voor consump of aanpak met y.var.name zoals GAMLSS 
# 

data(DNFCS)
f.spadeDataPrep(data=DNFCS,7,35,"female","syn_fol",model.type="BCNfpBBcs",
	weightsName="w_demoseas_comb_nas")
print(dim(spade.dt.if))

#
# Model 1 : syn_fol ~constant
#
glmer(syn_fol~1+(1|id),spade.dt.if,family="binomial")
#Generalized linear mixed model fit by maximum likelihood (Laplace
#		Approximation) [glmerMod]
#Family: binomial  ( logit )
#Formula: syn_fol ~ 1 + (1 | id)
#Data: spade.dt.if
#AIC       BIC    logLik  deviance  df.resid 
#2068.102  2078.425 -1032.051  2064.102      1287 
#Random effects:
#	Groups Name        Std.Dev.
#id     (Intercept) 6.55    
#Number of obs: 1289, groups:  id, 1289
#Fixed Effects:
#	(Intercept)  
#-5.909  

#
# Model 2 : syn~fol ~ age
#

glmer(syn_fol~age+(1|id),spade.dt.if,family="binomial")
#Generalized linear mixed model fit by maximum likelihood (Laplace
#		Approximation) [glmerMod]
#Family: binomial  ( logit )
#Formula: syn_fol ~ fp(age) + (1 | id)
#Data: spade.dt.if
#AIC       BIC    logLik  deviance  df.resid 
#2068.902  2084.387 -1031.451  2062.902      1286 
#Random effects:
#	Groups Name        Std.Dev.
#id     (Intercept) 6.483   
#Number of obs: 1289, groups:  id, 1289
#Fixed Effects:
#	(Intercept)      fp(age)  
#-6.2339       0.0211  

#
# Model 3 : syn~fol ~ age with weights
#
glmer(syn_fol~age+(1|id),spade.dt.if,family="binomial",weights=
		spade.dt.if[,"w_demoseas_comb_nas"])
#Generalized linear mixed model fit by maximum likelihood (Laplace
#  Approximation) [glmerMod]
# Family: binomial  ( logit )
#Formula: syn_fol ~ age + (1 | id)
#   Data: spade.dt.if
#Weights: spade.dt.if[, "w_demoseas_comb_nas"]
#      AIC       BIC    logLik  deviance  df.resid 
# 2056.951  2072.436 -1025.476  2050.951      1286 
#Random effects:
# Groups Name        Std.Dev.
# id     (Intercept) 2.968   
#Number of obs: 1289, groups:  id, 1289
#Fixed Effects:
#(Intercept)          age  
#   -3.56667      0.02556 

########### Now with consumption
#
# Model 1 : syn_fol ~constant
#
f.spadeDataPrep(data=DNFCS,7,35,"female","syn_fol",model.type="BCNfpLfp")
spade.dt.if <- f.select(DNFCS,,7,35,"female")
spade.dt.if$consump <- spade.dt.if$syn_fol
spade.dt.if$consump[spade.dt.if$consump>0] <- 1
ls()
glmer(consump~1+(1|id),spade.dt.if,family="binomial")
#Generalized linear mixed model fit by maximum likelihood (Laplace
#		Approximation) [glmerMod]
#Family: binomial  ( logit )
#Formula: consump ~ 1 + (1 | id)
#Data: spade.dt.if
#AIC       BIC    logLik  deviance  df.resid 
#2424.379  2436.089 -1210.190  2420.379      2576 
#Random effects:
#	Groups Name        Std.Dev.
#id     (Intercept) 6.55    
#Number of obs: 2578, groups:  id, 1289
#Fixed Effects:
#	(Intercept)  
#-5.909 

#
# Model 2 : consump ~ age without weights
#
glmer(consump~age+(1|id),spade.dt.if,family="binomial")
#Generalized linear mixed model fit by maximum likelihood (Laplace
#		Approximation) [glmerMod]
#Family: binomial  ( logit )
#Formula: consump ~ fp(age) + (1 | id)
#Data: spade.dt.if
#AIC       BIC    logLik  deviance  df.resid 
#2425.180  2442.744 -1209.590  2419.180      2575 
#Random effects:
#	Groups Name        Std.Dev.
#id     (Intercept) 6.483   
#Number of obs: 2578, groups:  id, 1289
#Fixed Effects:
#	(Intercept)      fp(age)  
#-6.2339       0.0211 

#
# Model 3 : syn_fol ~ age with weights
#
glmer(consump~age+(1|id),spade.dt.if,family="binomial",weights=
		spade.dt.if$w_demo)
#Generalized linear mixed model fit by maximum likelihood (Laplace
#		Approximation) [glmerMod]
#Family: binomial  ( logit )
#Formula: consump ~ age + (1 | id)
#Data: spade.dt.if
#Weights: spade.dt.if$w_demo
#AIC       BIC    logLik  deviance  df.resid 
#2404.865  2422.429 -1199.432  2398.865      2575 
#Random effects:
#	Groups Name        Std.Dev.
#id     (Intercept) 2.615   
#Number of obs: 2578, groups:  id, 1289
#Fixed Effects:
#	(Intercept)          age  
#-3.2445       0.0244  
#Warning message:
#	In eval(expr, envir, enclos) : non-integer #successes in a binomial glm!