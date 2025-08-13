f.spade.boot.summary <-
	function(spade.model,	data.name=NULL,spade.output.path = SPADE.OUTPUT.PATH,  
		dgts=2, dgts.distr=0, dgts.dri=1,	plot.dev=4,to.plot=1,print.txt.ok = TRUE,
		smooth.ok = FALSE ,colours.ok = TRUE,boot.dt.name=NULL,add2model.name=NULL)
{
#-------------------------------------------------------------------------
# to.plot == 0 plot anything
#					    == 1 plot qqplots
#         == 2 model curves (AM, quantiles) with bootstrap intervals
#         == 3 model curves (AM + quantiles) + all bootstrap AM+quantiles
#         == 4 model AM + all bootstrap AM's
#         == 5 histograms of bootstrap sample characteristics
# boot.dt.name == dt.name or any string used in f.spade.maxfort.boot.summary
# add2model.name == extension of model name, e.g. COMP ENERGY MAXSUPP,
#                   used in f.spade.maxfort.boot.summary
#-------------------------------------------------------------------------
#	
#==================================================
#=== Definition internal function f.print.table ===
#==================================================	
	f.print.table <- function(tmp,table.nms,n.pred,dgts.distr,dgts.dri,n.class,
		orig.ok = FALSE){
		tmp[,1:n.pred] <- round(tmp[,1:n.pred],dgts.distr)
# Next for loop is needed since round does not work for a list with NA's
		if (ncol(tmp) > n.pred)
			for (ii in (n.pred+1):ncol(tmp))
				tmp[,ii] <- round(tmp[,ii],dgts.dri)	
		if (!orig.ok){
			if (sum(dimnames(tmp)[[2]]=="AI.p")>0)
				if (n.class==1)
					tmp[dimnames(tmp)[[2]]=="AI.p"] <- NA
				else
					tmp[,"AI.p"] <- NA
			dimnames(tmp) <- table.nms
		}
		print(tmp)
		return(invisible())
	}
#=========================================================
#=== End of definition internal function f.print.table ===
#=========================================================	
	if (is.character(spade.model)){
		model.name <- spade.model
		if (!exists(model.name,where=1,inher = FALSE))
			load(paste0(spade.output.path, "/", SPADE.FOLDERS[4], "/",
					model.name,".bin"), .GlobalEnv)
		spade.model <- get(model.name,pos=1)
	} else
		model.name <- spade.model$model.name
	if (!is.null(add2model.name))
		model.name <- paste0(model.name,add2model.name)
	if (is.null(spade.model$HI))
		stop(paste(">>",model.name, "<< is not a bootstrap model"))
	if (to.plot > 1 & !is.null(spade.model$dep.var.names)){
		to.plot <- 1
		cat("\n\n\nf.spade.boot.summary: only QQ-plots can be plotted for",
			"f.spade4.bootstrap\nNO OTHER PLOTS ARE GIVEN for f.spade4.bootstrap\n")
	}
	clrs <- f.spade.clrs(colours.ok)
	if (is.null(data.name))
		data.dt <- get(spade.model$dt.name,pos=1)
	else 
		data.dt <- get(data.name)
	
	# If data has a comment (i.e. the date of the file which is imported) this
	# will appear in the INFO sheet of the output (Excel file)
	data.comment <- paste0("(", comment(data.dt), ")")
	
	if (f.is.tibble(data.dt))
		data.dt <- as.data.frame(data.dt)

	if (is.null(boot.dt.name))
		txt.dt.name <- spade.model$dt.name
	else
		txt.dt.name <- boot.dt.name
	data.dt <- f.select(data.dt,spade.model)
	y.var.name <- spade.model$y.var.name
#-------------------------------------------------
# f.spade3.bootstrap	   da completare ancora
# not used for f.spade4.bootstrap
#-------------------------------------------------
	if (is.null(spade.model$dep.var.names)) {
		if (!is.null(spade.model$supp.var.name))
			supp.var.name <- spade.model$supp.var.name
		lst <- unique(data.dt$id[is.na(data.dt[,y.var.name])])
		NAs <- length(lst)
		if (NAs>0) {
			for (ii in lst)
				data.dt <- data.dt[data.dt$id != ii,]
		}
	}
#------------------------
# f.spade4.bootstrap	   da completare ancora
#------------------------
	yrs <- spade.model$min.age:spade.model$max.age
	n.yrs <- length(yrs)
	n.prb <- length(spade.model$prb)
	n.pred <- n.prb + 1
	n.class <- length(spade.model$age.classes) - 1
#----------------------------------------------------------------------
# remove always first row with overall results
#----------------------------------------------------------------------
	res.QUANTs <- as.data.frame(spade.model$output.years[-1,1:n.pred])
	if (smooth.ok & to.plot == 2& n.yrs>3) {
		res.QUANTs <- f.smooth(res.QUANTs,yrs)
	}
	if (n.class > 1) {
		res.HI <- spade.model$res.boot.HI[-1,1:n.pred]
		res.LB <- spade.model$LB[-1,1:n.pred]
		res.UB <- spade.model$UB[-1,1:n.pred]
	} else {
		res.HI <- spade.model$HI[1:n.pred]
		res.LB <- spade.model$LB[1:n.pred]
		res.UB <- spade.model$UB[1:n.pred]  
	}
	table.nms <- dimnames(spade.model$orig.output.table)
	n.boot <- dim(spade.model$res.boot)[3]-1
	n.print <- 1
	if (print.txt.ok)  {
		if (!is.null(spade.model$txt.output.file)) 
			n.print <- 2
		for (ii.sink in 1:n.print) {
			if (ii.sink == 2){
				sink(spade.model$txt.output.file,append = TRUE)
			}
# calculate bias.boot with eliminating first table of res.boot
			bias.boot <- sweep(spade.model$res.boot[,,-1],c(1,2),	STATS=
					spade.model$res.boot[,,1],FUN="-")
			c.nms <- table.nms[[2]]
			if (n.class == 1) {
				mean.boot.table <- apply(spade.model$res.boot[,,-1],1,"mean")
				sd.boot.table <- apply(spade.model$res.boot[,,-1],1,"sd")
				bias.boot.table <- apply(bias.boot,1,mean,na.rm = TRUE)
				perc.table <-round(100*bias.boot.table/spade.model$res.boot[,,1],0)
				## Put back in sd.boot.table and bias.boot.table the values of the normes
				## from object mean.boot.table
				if (sum(c.nms=="EAR1")==1){
					sd.boot.table["EAR1"] <- mean.boot.table["EAR1"]
					bias.boot.table["EAR1"] <- mean.boot.table["EAR1"]
					perc.table["EAR1"] <- mean.boot.table["EAR1"]
				}
				if (sum(c.nms=="EAR2")==1){
					sd.boot.table["EAR2"] <- mean.boot.table["EAR2"]
					bias.boot.table["EAR2"] <- mean.boot.table["EAR2"]
					perc.table["EAR2"] <- mean.boot.table["EAR2"]
				}
				if (sum(c.nms=="AI")==1){
					sd.boot.table["AI"] <- mean.boot.table["AI"]
					bias.boot.table["AI"] <- mean.boot.table["AI"]
					perc.table["AI"] <- mean.boot.table["AI"]
				}
				if (sum(c.nms=="UL1")==1){
					sd.boot.table["UL1"] <- mean.boot.table["UL1"]
					bias.boot.table["UL1"] <- mean.boot.table["UL1"]
					perc.table["UL1"] <- mean.boot.table["UL1"]
				}
				if (sum(c.nms=="UL2")==1){
					sd.boot.table["UL2"] <- mean.boot.table["UL2"]
					bias.boot.table["UL2"] <- mean.boot.table["UL2"]
					perc.table["UL2"] <- mean.boot.table["UL2"]
				}
				mean.boot.table <- matrix(mean.boot.table,nrow=1,dimnames=table.nms)
				sd.boot.table <- matrix(sd.boot.table,nrow=1,dimnames=table.nms)
				bias.boot.table <- matrix(bias.boot.table,nrow=1,dimnames=table.nms)
				perc.table <- matrix(perc.table,nrow=1,dimnames=table.nms)
			} else {
				mean.boot.table <- apply(spade.model$res.boot[,,-1],c(1,2),mean,na.rm = TRUE)
				dimnames(mean.boot.table) <- table.nms
				sd.boot.table <- apply(spade.model$res.boot[,,-1],c(1,2),sd,na.rm = TRUE)
				dimnames(sd.boot.table) <-table.nms
				bias.boot.table <- apply(bias.boot,c(1,2),mean,na.rm = TRUE)
				dimnames(bias.boot.table) <- table.nms
				perc.table <-round(100*bias.boot.table/spade.model$orig.output.table,0)
				## Put back in sd.boot.table and bias.boot.table the values of the normes
				if (sum(c.nms=="EAR1")==1){
					sd.boot.table[,"EAR1"] <- mean.boot.table[,"EAR1"]
					bias.boot.table[,"EAR1"] <- mean.boot.table[,"EAR1"]
					perc.table[,"EAR1"] <- mean.boot.table[,"EAR1"]
				}
				if (sum(c.nms=="EAR2")==1){
					sd.boot.table[,"EAR2"] <- mean.boot.table[,"EAR2"]
					bias.boot.table[,"EAR2"] <- mean.boot.table[,"EAR2"]
					perc.table[,"EAR2"] <- mean.boot.table[,"EAR2"]
				}
				if (sum(c.nms=="AI")==1){
					sd.boot.table[,"AI"] <- mean.boot.table[,"AI"]
					bias.boot.table[,"AI"] <- mean.boot.table[,"AI"]
					perc.table[,"AI"] <- mean.boot.table[,"AI"]
				}
				if (sum(c.nms=="UL1")==1){
					sd.boot.table[,"UL1"] <- mean.boot.table[,"UL1"]
					bias.boot.table[,"UL1"] <- mean.boot.table[,"UL1"]
					perc.table[,"UL1"] <- mean.boot.table[,"UL1"]
				}
				if (sum(c.nms=="UL2")==1){
					sd.boot.table[,"UL2"] <- mean.boot.table[,"UL2"]
					bias.boot.table[,"UL2"] <- mean.boot.table[,"UL2"]
					perc.table[,"UL2"] <- mean.boot.table[,"UL2"]
				}
			} 
			if (is.null(spade.model$dep.var.names))
				cat("\nf.spade.boot.summary:",NAs,"missing values eliminated\n\n")
			cat("\nf.spade.boot.summary: result for",model.name,"\n")
			if (!is.null(spade.model$res.boot.par)) {
				cat("ratio var.inner/var.between for original data",
					round(spade.model$res.boot.par$var.inner[1]/
							spade.model$res.boot.par$var.between[1],dgts+1),"\n")
				cat("mean ratio var.inner/var.between for",n.boot,"bootstrap data",
					round(mean(spade.model$res.boot.par$ratio.ib.var[-1]),dgts+1),"\n")
			}
			old.width <- options()$width
			on.exit(options(width=old.width),add = TRUE)
			options(width=150)
			cat("\nTable with model estimates based on original data\n")
			f.print.table(spade.model$orig.output.table,table.nms,n.pred,dgts.distr,
				dgts.dri,n.class,orig.ok = TRUE)
# Mean over  bootstrap replicates
			cat("\nMEAN INTAKE based on ",n.boot,	" bootstrap replicates\n")
			f.print.table(mean.boot.table,table.nms,n.pred,dgts.distr,dgts.dri,n.class)
			cat("\nLOWER BOUNDS based on ",n.boot,	" bootstrap replicates\n")
			f.print.table(spade.model$res.boot.LB,table.nms,n.pred,dgts.distr,dgts.dri,
				n.class)
			cat("\nUPPER BOUNDS based on ",n.boot," bootstrap replicates\n")
			f.print.table(spade.model$res.boot.UB,table.nms,n.pred,dgts.distr,dgts.dri,
				n.class)
			cat("\nMEAN BIAS based on ",n.boot, " bootstrap replicates\n")
			f.print.table(bias.boot.table,table.nms,n.pred,dgts.distr,dgts.dri,	n.class)
			cat("\nPERCENTAGE OF MEAN BIAS based on ",
				n.boot," bootstrap replicates\n")
			f.print.table(perc.table,table.nms,n.pred,dgts.distr,dgts.dri,	n.class)
			cat("\nSTANDARD DEVIATION based on ",	n.boot,
				" bootstrap replicates\n")
			f.print.table(sd.boot.table,table.nms,n.pred,dgts.distr,dgts.dri,	n.class)
			options(width=old.width)
			if (ii.sink == 2) sink()
		}
	}
	if (to.plot > 1 & !is.null(spade.model$dep.var.names)){
		to.plot <- 1
		cat("\n\n\nf.spade.boot.summary: only QQ-plots can be plotted for",
			"f.spade4.bootstrap\nNO OTHER PLOTS ARE GIVEN for f.spade4.bootstrap\n")
	}
	ttl <- paste(txt.dt.name," ",y.var.name," for ",spade.model$sex.label.txt,
		" ",spade.model$min.age,"-",spade.model$max.age)       
	if (is.null(spade.model$pseudo.sample)) {
		
		if (spade.model$formula.if == "no.if"){
			ttl <- paste(ttl,
				"\nexact results, no simulation\n",n.boot," bootstrap samples used")
		}	else {
			ttl <- paste(ttl,  
				"\nper age ",	spade.model$n.ppa,	" simulated persons\n",	
				n.boot," bootstrap samples used", sep="")
		}
	} else 
		ttl <- paste(ttl,	"\nper person ",	spade.model$n.ppa, 
			" simulated pseudo persons\n",n.boot,	" bootstrap samples used", sep="")
	dt.yyy <- data.frame(age=yrs)
	if (n.class >= length(yrs))
		spade.model$age.classes <- NULL
	if (!is.null(spade.model$age.classes)){
		yrs.class <- split(dt.yyy[,1],cut(dt.yyy[,1],spade.model$age.classes,
				include = FALSE), drop = TRUE)
		n.class <- length(yrs.class)
	} else
		n.class <- length(yrs) 
	if (to.plot == 0)
		return(invisible())
	if (plot.dev[1] > 0) {
		switch(to.plot, {
				dmns <- dimnames(spade.model$res.boot)
				for (dev.ii in plot.dev) {
#--------------------------------------------
# Plot 1 : only QQplots of the output.tables
#--------------------------------------------
					for (jj in 2:n.pred){
						nr.plot <- 0
						f.dev.on (dev.ii, spade.model$spade.output.path,model.name)
						if ( n.class > 1){
							par(mfrow=c(2,2))
							for (ii in 2:min(c(n.class+1,10))) {
								qqnorm(spade.model$res.boot[ii,jj,], cex.main=0.75,
									main=paste(txt.dt.name,
										"\nNormal QQ-plot\n", dmns[[2]][jj], dmns[[1]][ii]))
								qqline(spade.model$res.boot[ii,jj,])
								nr.plot <- nr.plot + 1
								if (nr.plot == 4 & n.class > 4 ) {
									mtext(txt.dt.name,outer = TRUE)
									if (plot.dev==2 || plot.dev==3) f.dev.off()
									if (plot.dev <=3 && jj < n.pred) {
										f.dev.on (dev.ii, spade.model$spade.output.path,model.name)
										par(mfrow=c(2,2))
									}
									nr.plot <- 0
								}
							}
							par(mfrow=c(1,1))
						} else {
							par(mfrow=c(1,1))
							qqnorm(spade.model$res.boot[1,jj,], cex.main=0.75,
								main=paste(txt.dt.name,
									"\nNormal QQ-plot\n", dmns[[2]][jj], dmns[[1]][1]))
							qqline(spade.model$res.boot[1,jj,])
							nr.plot <- nr.plot + 1
						}
						nr.plot <- 0
						if (plot.dev==2 || plot.dev==3)	f.dev.off()
					}
				}
			} , {
#----------
# Plot 2 : Plot final result with optional smoothed curves and CI's
#----------
				if (n.yrs == 1)
					cat("\n\nf.spade.boot.summary: only one year present,",
						"so plots with age cannot be provided\n\n")
				else 
					for (dev.ii in plot.dev) {
						data.means <- as.vector(tapply(data.dt[,y.var.name],data.dt$age,
								mean,na.rm = TRUE))
						
						y.range <- range (c(range(spade.model$output.years[-1,1:n.pred]),
								range(res.HI),range(res.LB),range(res.UB),range(data.means)),na.rm = TRUE)
						f.dev.on (dev.ii, spade.model$spade.output.path,model.name)
						plot(c(min(yrs), max(yrs) + 5), y.range, type = "n",
							xlab = "age",	ylab = "habitual intake",main=ttl,cex.main=0.75)
#
# Next part is independent of formula.if
#         
						if (!is.null(spade.model$age.classes)) {
							for (jj in 2:n.pred)
								for (ii in 1:n.class){
									if (n.class==1){
										n.yrs <- length(yrs.class[[1]])
										polygon(c(yrs.class[[1]],rev(yrs.class[[1]])),
											c(rep(res.UB[jj],n.yrs),	rep(res.LB[jj],n.yrs)),
											border=NA,col=clrs$green)
										lines(yrs.class[[1]],rep(res.HI[jj],n.yrs),
											lwd=2,col="black", lty=3)
									} else {
										n.yrs <- length(yrs.class[[ii]])
										polygon(c(yrs.class[[ii]],rev(yrs.class[[ii]])),
											c(rep(res.UB[ii,jj],n.yrs),	rep(res.LB[ii,jj],n.yrs)),
											border=NA,col=clrs$green)
										lines(yrs.class[[ii]],rep(res.HI[ii,jj],n.yrs),
											lwd=2,col="black", lty=3)
									}
								}
						} else {
							for (ii in 2:n.pred) {
								polygon (c(yrs,rev(yrs)),c(res.LB[,ii], rev(res.UB[,ii])),
									border=NA,col=clrs$green)
								lines(yrs,res.HI[,ii],lwd=2,lty=3)
							}
						}
# Handle missing ages: check which ages are present
						if (length(yrs)  > nrow(res.QUANTs[,-1])){
							yrs <- as.numeric(names(spade.model$sample.AM.page))
						}
							matlines(yrs,res.QUANTs[,-1],lty=rep(1,n.prb),col="black")
# No AM of original model is plotted
						if (colours.ok) {
							lines(yrs,res.QUANTs[,1],lwd=2,col=clrs$red)
							text(spade.model$max.age + 0.5, res.QUANTs[nrow(res.QUANTs),"AM"],
								label = "AM", cex = 0.6, adj = 0,col=clrs$red)	
						} else {
							lines(yrs,res.QUANTs[,1],lwd=2,col="gray50")
							text(spade.model$max.age + 0.5, res.QUANTs[nrow(res.QUANTs),"AM"],
								label = "AM", cex = 0.6, adj = 0,col="gray50")
						}
						points(sort(unique(data.dt$age)),data.means)
						text(rep(spade.model$max.age + 0.5, n.prb),
							res.QUANTs[nrow(res.QUANTs),-1],	label =
								paste0("P", 100 * spade.model$prb), cex = 0.6, adj = 0)
						legend("topleft",,c("model","bootstrap"),lty=c(1,3),cex=0.75)
					}					
			} , {
#----------
# Plot 3
#----------
				if (n.yrs == 1){
					cat("\n\nf.spade.boot.summary: only one year present,",
						"so plots with age cannot be provided\n\n")
				} else	
					for (dev.ii in plot.dev) {
						par(mfrow=c(1,1))
						res.boot <- spade.model$res.boot
						y.range <- range(c(data.means, range(spade.model$output.years,
									na.rm = TRUE), range(res.boot[,1:n.pred,], na.rm = TRUE)))
						plot(c(min(yrs), max(yrs) + 5), y.range, type = "n",
							xlab = "age",	ylab = "habitual intake",main=ttl,cex.main=0.75)
						if (!is.null(spade.model$age.classes)){
							for (ii in 1:n.class)
								for (jj in 2:n.pred){
									n.yrs <- length(yrs.class[[ii]])
									for (kk in 2:(n.boot+1))
										lines(yrs.class[[ii]],rep(res.boot[ii,jj,kk],n.yrs),
											col="grey")
								}
							matlines(yrs,res.QUANTs[,-1],lty=rep(1,n.prb),	col="black")
							points(sort(unique(data.dt$age)),data.means)
							text(rep(spade.model$max.age + 0.5, n.prb),
								res.QUANTs[nrow(res.QUANTs),-1],label =
									paste("P", 100 * spade.model$prb), cex = 0.6, adj = 0)
						} else {
							plot(c(min(yrs), max(yrs) + 5), y.range, type = "n",
								xlab = "age", ylab = "habitual intake",main=ttl,cex.main=0.75)
							for (kk in 1:n.boot)
								matlines(yrs,res.boot[,,kk], lwd =
										c(2,rep(1,n.prb)), lty=c(1,rep(2,n.prb),1),col="grey")
							matlines(yrs,res.QUANTs, lwd = c(2,rep(1,n.prb)),
								lty=c(1,rep(2,n.prb)),col="black")
							text(rep(spade.model$max.age + 0.5, n.prb),
								res.QUANTs[nrow(res.QUANTs),-1],label =
									paste0("P", 100 * spade.model$prb), cex = 0.6, adj = 0)
						}		
					}
			} , {
#----------
# Plot 4 Plot all mean intake per age curves
#----------
				if (n.yrs == 1){
					cat("\n\nf.spade.boot.summary: only one year present,",
						"so plots with age cannot be provided\n\n")
				} else
					for (dev.ii in plot.dev) {
						par(mfrow=c(1,1))
						y.range <- range(spade.model$res.boot[,"AM",],na.rm = TRUE)
						plot(c(min(yrs), max(yrs) + 5), y.range, type = "n",
							xlab = "age",	ylab = "habitual intake",main=ttl,cex.main=0.75)
						res.boot <- spade.model$res.boot[-1,,]
						if (!is.null(spade.model$age.classes)){
							for (ii in 1:n.class) {
								n.yrs <- length(yrs.class[[ii]])
								for (kk in 2:(n.boot+1))
									lines(yrs.class[[ii]],rep(res.boot[ii,"AM",kk],n.yrs),
										col="grey")
							}
							lines(yrs,res.QUANTs[,"AM"],lwd=2,col="black")
						} else {
							for (kk in 2:(n.boot+1))
								matlines(yrs,res.boot[,"AM",kk], col="grey")
							matlines(yrs,res.QUANTs[,"AM"], lwd = 2,col="black")
						}
					}
			} , {
#----------
# Plot 5  histograms for testing
#----------
				for (dev.ii in plot.dev) {
					par(mfrow=c(2,3))
					hist(spade.model$res.boot.data.sum[-1,"Min."],main="Minimum diff",
						xlab="")
					abline(v=spade.model$res.boot.data.sum[1,"Min."],col="grey",lwd=2)
					hist(spade.model$res.boot.data.sum[-1,"Median"],main="Median diff",
						xlab="")
					abline(v=spade.model$res.boot.data.sum[1,"Median"],col="green",
						lwd=2)
					hist(spade.model$res.boot.data.sum[-1,"Mean"],main="Mean diff",
						xlab="")
					abline(v=spade.model$res.boot.data.sum[1,"Mean"],col="green",lwd=2)
					hist(spade.model$res.boot.data.sum[-1,"Max."],main="Maximum diff",
						xlab="")
					abline(v=spade.model$res.boot.data.sum[1,"Max."],col="green",lwd=2)
					hist(spade.model$res.boot.data.sum[-1,"sd"],main="sd diff",
						xlab="")
					abline(v=spade.model$res.boot.data.sum[1,"sd"],col="green",lwd=2)
					mtext(paste(n.boot,"Bootstrap results for",model.name),outer = TRUE,
						line=-1.25)                                             
				}
			}) # End of switch
		
	} # End of plot.dev > 0
	if (plot.dev > 1 & plot.dev < 5) f.dev.off()
	return(invisible())
}
