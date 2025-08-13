#' What the function does (one line)
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spade.summary <- function (spade.model.name=character(0),
	dgts = 3, dgts.distr = 0, dgts.dri=1, R.ok = FALSE, dgts.perc=2,
	spade.output.path=SPADE.OUTPUT.PATH)
{
#==================
# f.spade.summary
#==================
# function to extract from spade3.tmp.model or 
# spade.output.path/5_r_binaries/spade3.tmp.model
# all 4 parts wit fit information: part1, part2, part3a and part3b
#
# INPUT
# spade.model.name = name of a spade model or spade3.model
#-----------------------------------------------------------------------------
# Arnold L.M. Dekkers  PhD                             RIVM, April 22, 2014
#-----------------------------------------------------------------------------
	if (length(spade.model.name) == 0)
		stop("f.spade.summmary: choose in folder ",spade.output.path,
			SPADAE.FOLDERS[5], "/ a model name (without the extension \".bin\")")
	spade.name <- substring(spade.model.name,1,nchar(spade.model.name)-6)
	if (!exists(spade.model.name,where=1,inher = FALSE))
		load(paste0(spade.output.path, SPADE.FOLDERS[4], "/", spade.model.name,
				".bin"),	.GlobalEnv)	
	tbl.name <-paste0(spade.name,"_table")
	load(paste0(spade.output.path, SPADE.FOLDERS[4], "/", tbl.name, ".bin"),
		.GlobalEnv)
	final.table <- get(tbl.name,pos=1)
	spd.mdl <- get(spade.model.name,pos=1)
	spade.type <- substring(spade.model.name,1,6)
#
# f.spade.summary for f.spade (1-part and 2-part)
#
	if (spade.type=="spade."){
		f.spade.final.stats (spd.mdl,spd.mdl$dt.name, output.name = output.name,
			spade3.ok = FALSE, spade.HI.AM = final.table[1,"AM"], 
			dgts = dgts, dgts.distr = dgts.distr, dgts.dri=dgts.dri)
	}
	if (spade.type=="spade3"){
# Get the original data, make dt.su and dt.nonsu and assign these objects
# in actual workdirectory
		dt <- get(spd.mdl$dt.name,pos=1)
		dt.nonsu <- dt[dt[,spd.mdl$supp.user.name]==0,]
		dt.nonsu.name <-paste0(spd.mdl$dt.name, ".nonsu") 
		assign(dt.nonsu.name,dt.nonsu,pos=1)
		dt.su <- dt[dt[,spd.mdl$supp.user.name]==1,]
		dt.su.name <-paste0(spd.mdl$dt.name, ".su") 
		assign(dt.su.name,dt.su,pos=1)
#
# Make the summaries with use of f.spade.final.stats
#
		cat("\n================================================================")
		cat("\n P a r t  1                P a r t  1                P a r t  1 ")
		cat("\n================================================================")
		f.spade.final.stats (spd.mdl$part1, dt.nonsu, output.name = output.name,
			spade3.ok = TRUE,		dgts = dgts, dgts.distr = dgts.distr,	dgts.dri = dgts.dri)
		cat("\n\n================================================================")
		cat("\n P a r t  2                P a r t  2                P a r t  2 ")
		cat("\n================================================================")
		f.spade.final.stats (spd.mdl$part2, dt.su, output.name = output.name,
			spade3.ok = TRUE, dgts = dgts, dgts.distr = dgts.distr,	dgts.dri = dgts.dri)
		cat("\n\n================================================================")
		cat("\n P a r t  3                P a r t  3                P a r t  3 ")
		cat("\n================================================================")
		cat("\n\n-----------------------------")
		cat("\nPART3a Intake frequency model")
		cat("\n-----------------------------")
		cat("\nFormula used for mu and sigma respectively\n")
		if (is.null(names(spd.mdl$part3a$BB.best.formula)))
			print(spd.mdl$part3a$BB.best.formula)
		else
			print(spd.mdl$part3a$BB.best.formula)
		cat("\n")
		print(summary(spd.mdl$part3a$res.BB,type="qr",robust = TRUE),dgts)
		cat("\n\n--------------------------------------------")
		cat("\nPART3b Intake amounts model (regression tree)")
		cat("\n--------------------------------------------")
		cat("\nFormula used:\n")
		print (spd.mdl$part3b$frml.ia.supp)
		cat("\n")
		print(spd.mdl$part3b$res.rpart.tree,dgts)
	}
#
# Load and print final table
#
	cat("\n\n==================================================================")
	cat("\n Final table with habitual intake distributions per age class ")
	cat("\n==================================================================\n")
	n.prb <- length(spd.mdl$prb)+1
	final.table[,1:n.prb] <- round(final.table[,1:n.prb],digits=dgts.distr)
	ncl <- ncol(final.table)
	if (ncl > n.prb)
		final.table[,(n.prb+1):ncl] <- round(final.table[,(n.prb+1):ncl],
			digits=dgts.dri)
	print(final.table)
#
# Remove all assign objects
#
	rm(list=c(spade.model.name,tbl.name),pos=1)
	return(invisible())
}

