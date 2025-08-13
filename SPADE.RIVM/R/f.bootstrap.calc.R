#' Calculates from the boot.array the final tables
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' Basic idea: make a lis.num, an index for all numerical columns to
#' take the bootstrap mean, sd, etc
#' Furthermore, make all AI results (except originalinal) NA since is qualitative
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' from SPADE function f.spade.subgroups.bootstrap
#' 
#' boot.res.list[[ii]] <- f.bootstrap.calc (AC.list[[kk]][[ii]], 
#'		tables2report =		tables2report, n.perc = 1 + length(prb), 
#'  n.EAR = length(EAR.men), n.AI = length(AI.men), n.UL = length(UL.men), 
#'  boot.alpha = 0.05)
#' @export
f.bootstrap.calc <- function(boot.array, tables2report = 
		c("original", "mean", "LB", "UB", "boot_sd", "bias", "rel_bias"), 
	n.perc , n.EAR , n.AI,	n.UL, boot.alpha = 0.05){
	#
	# Check the names defined in tables2report
	#
	lst.NA <- match(tables2report, 
		c("original", "mean", "LB", "UB", "boot_sd", "bias", "rel_bias"))
	if (sum(is.na(lst.NA )) > 0 ){
		message("Following names are not allowed")
		print(tables2report[is.na(lst.NA)])
		stop("f.bootstrap.calc: please, correct the wrong names.")
	}
	# EARs, AIs, ULs
	lst.AI <- NULL
	if (n.AI > 0){
		lst.AI <- n.perc + (2 * n.EAR) + seq(2, by = 2, to = 2*length(n.AI))  
	}
	res <- list()
	if (dim(boot.array)[1] == 1){
		message("Attention, due to a technical problem in R\n",
			"you need to define at least 2 age classes\n",
			"e.g. change one age class = c(0, 10) into two age classes = c(0, 5, 10)", 
   "and use only (0, 10] the first row.")
		stop("Only one age class is not yet implemented")
		}
	#
	# 3 dimensional boot.array
	#
	original.table <- boot.array[,,1]
	tbl.nms <- dimnames(res["original"])
	boot_mean <- boot_bias <- boot_sd <- LB <- UB <- rel_bias <- original.table
	# Percentiles + EARs + ULs
	boot_mean <- apply(boot.array[, , -1], c(1, 2), "mean")
	boot_bias <- boot_mean - original.table
	# Attention for calculation relative bias in case HI and boot_mean
	# are near to zero
	if (min(original.table, na.rm = TRUE) > 0.01 & min(boot_mean, na.rm = TRUE) > 0.01)
		rel.bias <- 100 * boot_bias / original.table
	else {
		lst.pos <- original.table > 0.01 & boot_mean > 0.01
		lst.pos[is.na(lst.pos)] <- FALSE  # depending on DRIs there maybe NAs
		rel.bias <- boot_bias
		rel.bias[lst.pos] <- 100 * boot_bias[lst.pos] / 
			original.table[lst.pos]
		rel.bias[!lst.pos] <- NA
	}
	rel_bias  <-	round(rel.bias, 1)
	boot_sd   <- apply(boot.array[, , -1], c(1, 2), "sd")
	LB <- 		boot_mean + qnorm(boot.alpha / 2, 0, 1) * boot_sd
	LB[LB < 0] <- 0
	UB <- 	boot_mean + qnorm(1 - boot.alpha / 2, 0, 1) * boot_sd
	# percentages > 100 should be set to 100
	ears.ndx <- grep("ear", tolower(names(UB)))
	if (length(ears.ndx) > 0 ){
		earsp.ndx <- grep(".p", tolower(names(UB)[ears.ndx]))
		for (jj in ears.ndx[earsp.ndx])
			UB[UB[, jj] > 100 , jj] <- 100
	}
	
	ul.ndx <- grep("ul", tolower(names(UB)))
	if (length(ul.ndx) > 0 ){
		ulp.ndx <- grep(".p", tolower(names(UB)[ul.ndx]))
		for (jj in ul.ndx[ulp.ndx])
			UB[UB[, jj] > 100 , jj] <- 100
	}
	
		# AIs <- NA
		if (!is.null(lst.AI)){
			boot_mean[, lst.AI] <- boot_bias[, lst.AI] <- rel_bias[, lst.AI] <- 
				LB[, lst.AI] <- UB[, lst.AI] <- NA
		}
		res <- list()
		# c("original", "mean", "LB", "UB", "bias", "rel_bias")
		n.res <- 1
		
		if (sum(tables2report == "original") == 1) {
			res[[n.res]] <- original.table
			n.res <- n.res + 1
		}
		if (sum(tables2report == "mean") == 1) {
			res[[n.res]] <- boot_mean
			n.res <- n.res + 1
		}
		if (sum(tables2report == "LB") == 1) {
			res[[n.res]] <- LB
			n.res <- n.res + 1
		}
		if (sum(tables2report == "UB") == 1) {
			res[[n.res]] <- UB
			n.res <- n.res + 1
		}
		if (sum(tables2report == "boot_sd") == 1) {
			res[[n.res]] <- boot_sd
			n.res <- n.res + 1
		}
		if (sum(tables2report == "bias") == 1) {
			res[[n.res]] <- boot_bias
			n.res <- n.res + 1
		}
		if (sum(tables2report == "rel_bias") == 1) {
			res[[n.res]] <- rel_bias
		}
		names(res) <- tables2report
		return(res)
	}
	

