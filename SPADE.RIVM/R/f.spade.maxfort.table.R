f.spade.maxfort.table <- function(res.HI, dt.name, y.var.name, E.var.name,
	maxsupp.var.name,	prb,age.classes,	spade.output.path,csv.output.path=NULL,
	compound.name,output.name,dgts.distr,bootstrap.ok = FALSE,verbose = TRUE)
{
	#
	# Calculate the statistics for res.HI$HI_comp
	#
	if (!is.null(csv.output.path))
		warning("\nSPADE - argument csv.output.path is not used anymore",
			"\n        SPADE scripts will still work, but you can avoid this warning",
			"\n        by not using csv.output.path\n",
			immediate. = TRUE)
	
	wh2pr <- f.set.where2print(verbose, subgroups.ok = FALSE, bootstrap.ok)
	wh4compar <- wh2pr[["wh4compar"]] ; wh2pr <- wh2pr[["wh2pr"]]
	
	comp.table <- f.spade.pseudo.calc(HI.pseudo=res.HI[, c("age", y.var.name)], 
		dt.name = dt.name, y.var.name = y.var.name,  prb=prb,	
		age.classes = age.classes, output.name = paste0(output.name, y.var.name))
	#
	# Calculate the statistics for res.HI[,E.var.name]
	#
	E.table <- f.spade.pseudo.calc(HI.pseudo=res.HI[, c("age", E.var.name)], 
		dt.name = dt.name, y.var.name = E.var.name,  prb = prb,	
		age.classes = age.classes,	output.name = paste0(output.name, E.var.name))
	
	#
	# Calculate the statistics for res.HI$maxSupplement
	#
	max.table <- f.spade.pseudo.calc(HI.pseudo=res.HI[,c("age", maxsupp.var.name)],
		y.var.name = maxsupp.var.name,	prb = prb,	age.classes = age.classes,
		output.name = output.name)
	
	# Start printing to Console if not in bootstrap
	if (verbose){
		f.catSink(paste(
				"\n\n========================================================",
				"\n= f.spade.maxfort: output table for \"maximum supplement\"",
				"\n= Negative values means no free space at all",
				"\n========================================================\n"),
			round(max.table, dgts.distr), where2print = wh2pr)
		f.catSink(paste0("\n\n===================================",
				"\n= f.spade.maxfort: output table for HI_", compound.name,
				"\n===================================\n"),
			round(comp.table, dgts.distr), where2print = wh2pr)
		f.catSink(paste0("\n\n===================================",
				"\n= f.spade.maxfort: output table for HI_", 
				substring(E.var.name, 1,	nchar(E.var.name)-4),
				"\n===================================\n"),
			round(E.table, dgts.distr),	where2print = wh2pr)
	}

	res <- list(maxSupplement = max.table, HI_comp = comp.table, 
		HI_Energy = E.table)
	names(res)[2] <- paste0("HI_", compound.name)
	
	return(res)
}