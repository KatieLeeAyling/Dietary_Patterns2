#' Calculations of the bootstrap tables
#' 
#' @param boot.array an array with (n.boot+1) output tables, where the first
#'  array is the called with the weights name and the others as bw_sample_nr
#'  Attention: for 1 age class boot.array[,,1] is a vector!
#' @param spade.model the spade model, which has already the tables. Default
#'  spade.mode; = NULL and the tables are calculated below
#' @param boot.array.name name of the spade.model$HI needed in use of
#'            FUN = f.spade.maxfort with list names 
#'                   (very important, do not change)
#'                   maxSupplement HI_comp en HI_Energy
#' @param boot.alpha the significance level for the LB and UB
#' @param table.names the names of the table, default = NULL tables are taken
#' from the HI table
#' @param n.class number of classes
#' @param only.positive.values.ok boolean, indicating if negative values are
#'    allowed (only the case for maxSupplement). 
#'    Default only.positive.values.ok = TRUE
#' 
#' @details 
#' This function calculates some bootstrap tables, based on boot.array a 
#' 3-dimensional array with n.boot + 1 output tables of SPADE.
#' 
#' If n.boot < 1000 the output tables are the output table of the model with
#' all original data. Furthemore there are the lowerbound and upperbound tables
#' based on the bootstrap standard errors and the normal assumption
#' If n.boot >= 1000, the model table with the HI's is given with the percentile
#' lowerbound and upperbound. Also the bootstrap standard errors are given,
#' based on the first 200 bootstrap samples and the one based on all n.boot 
#' samples.
#' 
#' \bold{Attention with f.spade.maxfort for outcome table maxSupplement
#'       because this is the only table where negative values are possible.}
#' 
#' @references An introduction to the Bootstrap, Efron/Tibshirani (p47, p154)
#' 
#' @return an exsting spade.model with the bootstrap tables added. 
#' If spade.model = NULL, spade.model contains only the bootstrap tables.
#' These tables are always a data frame, even if there is only one age.class
#' 
#' @examples 
#' function call
#' @export

f.spade.boot.calc <- function(boot.array, spade.model = NULL, 
	boot.array.name = NULL,	boot.alpha = 0.05, table.names = NULL,	
	n.class = n.age.classes, only.positive.values.ok = TRUE)
{
	#===================
	# f.spade.boot.calc
	#===================
	#
	### START ####  INTERNAL FUNCTION for calculating relative bias  ### START ###
	#
	# This function is needed, since on two places rel.bias should be calcolated
	# table/matrix HI can contain NA'S WHEN THERE ARE dri's involved
	# This makes the calculation a little bit complicated
	#
	# n.class is neeed to handle correctly 1 age class
	f.rel.bias <- function (HI, boot_mean, n.pred, n.class){
		if (n.class > 1){
			if (ncol(HI) == n.pred) # no dri's
				cols2do <- 1:n.pred
			else 
				cols2do <- c(1:n.pred, grep(".p", colnames(HI))) # dri's present
			
			lst.pos <- HI[, cols2do] >= 0.01  # Matrix with TRUE / FALSE / NA
			lst.pos[is.na(lst.pos)] <- FALSE  # Matrix with TRUE or FALSE only
			rel.bias <- HI
			rel.bias[, cols2do][lst.pos] <- 100 * (boot_mean[, cols2do][lst.pos] - 
					HI[, cols2do][lst.pos]) / HI[, cols2do][lst.pos]
			rel.bias[, cols2do][!lst.pos] <- NA
		} else { 
			#
			# only one age class, vector calculation
			#
			if (length(HI) == n.pred) # no dri's
				index2do <- 1:n.pred
			else 
				index2do <- c(1:n.pred, grep(".p", names(HI))) # dri's present
			lst.pos <- HI[index2do] >= 0.01  # Matrix with TRUE / FALSE / NA
			lst.pos[is.na(lst.pos)] <- FALSE  # Matrix with TRUE or FALSE only
			rel.bias <- HI
			rel.bias[index2do][lst.pos] <- 100 * (boot_mean[index2do][lst.pos] - 
					HI[index2do][lst.pos]) / HI[index2do][lst.pos]
			rel.bias[index2do][!lst.pos] <- NA
		}
		return(rel.bias)
	}
	### END ###  INTERNAL FUNCTION for calculating relative bias  ### END ####
	
	n.boot <- dim(boot.array)[3] - 1 # number of bootstraps
	
	if (is.null(table.names))
		table.names <- dimnames(boot.array[,,-1])
	
	HI <- boot.array[,,1]
	
	if (n.class == 1){
		n.pred <- 1 + length(grep("P", substring(names(HI), 1, 1)))
		apply.index <- 1
	} else {
		n.pred <- 1 + length(grep("P", substring(colnames(HI), 1, 1)))
		apply.index <- c(1,2)
	}	
	boot_mean <- apply(boot.array[,,-1], apply.index, mean, na.rm = TRUE)
	boot_mean[is.nan(boot_mean)] <- NA
	
	if (n.boot >= 1000){
		#--------------------------------------------------------------------------
		# Calculation of alpha% CI's directly by quantiles
		#
		# Attention 1. : two cases n.class = 1 and n.class > 1 because of apply
		# Attention 2. : mean with na.rm = TRUE gives NaN as all values form the mean
		#                are NA. 
		#                To obtain correct Excel tables do one statement extra
		#--------------------------------------------------------------------------
		boot_mean200 <- apply(boot.array[,,2:201], apply.index, mean, na.rm = TRUE)
		boot_mean200[is.nan(boot_mean200)] <- NA
		boot_sd200 <- sqrt(apply(boot.array[, , 2:201],	apply.index,	var, 
				na.rm = TRUE))
		boot_LB200 <- apply(boot.array[, , 2:201],	apply.index,	quantile, 
			probs = boot.alpha/2, na.rm = TRUE)
		boot_UB200 <- apply(boot.array[, , 2:201],	apply.index,	quantile, 
			probs = 1 - boot.alpha/2, na.rm = TRUE)
		LB <- boot_mean200 + qnorm(boot.alpha / 2) * boot_sd200
		if (only.positive.values.ok)
			LB [LB < 0] <- boot_LB200[LB < 0]
		UB <- boot_mean200 +	qnorm(1 - boot.alpha / 2) * boot_sd200
		## NOT NEEDED UB [UB > 100] <- boot_UB200[UB > 100]
		
		boot_sd1000 <- sqrt(apply(boot.array[,, -1], apply.index,	var, na.rm = TRUE))
		LBsd1000 <- boot_mean + qnorm(boot.alpha / 2) * boot_sd1000
		LBsd1000 [spade.model$LBsd1000 < 0] <- 0
		UBsd1000 <- boot_mean +	qnorm(1 - boot.alpha / 2) * boot_sd1000
		
		LBquant <- apply(boot.array[,,-1], c(1,2), quantile, prob = boot.alpha/2, 
			na.rm = TRUE)
		UBquant <- apply(boot.array[,,-1], c(1,2), quantile, prob = 1 - boot.alpha/2, 
			na.rm = TRUE)
		
		res.boot <- list(HI = HI, boot_mean = boot_mean, 
			LB       = LB,         UB       = UB,
			LBsd1000 = LBsd1000,   UBsd1000 = UBsd1000, 
			LBquant  = LBquant,    UBquant  = UBquant, 
			boot_sd  = boot_sd200,	boot_sd1000 = boot_sd1000, bias = boot_mean - HI,
			rel.bias = f.rel.bias(HI = HI, boot_mean = boot_mean, n.pred = n.pred, 
				n.class = n.class))
	} else { # n.boot < 1000
		
		boot_sd <- sqrt(apply(boot.array[,, -1],	apply.index,	var, na.rm = TRUE))
		boot_LB <- apply(boot.array[,, -1],	apply.index,	quantile, 
			prob = boot.alpha / 2, na.rm = TRUE)
		boot_UB <- apply(boot.array[,, -1],	apply.index,	quantile, 
			prob = 1 - boot.alpha / 2, na.rm = TRUE)
		LB <- boot_mean + qnorm(boot.alpha / 2) * boot_sd
		if (only.positive.values.ok){
			lst <- LB < 0 
			lst.quant <- !is.na(boot_LB)
			if (sum(lst & lst.quant) > 0)
				LB [lst & lst.quant] <- boot_LB[lst & lst.quant]
			LB [LB < 0] <- 0
		}
		UB <- boot_mean +	qnorm(1 - boot.alpha / 2) * boot_sd
		
		# percentages > 100 should be set to 100
		ears.ndx <- grep("ear", tolower(names(UB)))
		if (length(ears.ndx) > 0 ){
			earsp.ndx <- grep(".p", tolower(names(UB)[ears.ndx]))
			for (jj in ears.ndx[earsp.ndx])
				if (n.class > 1)
					UB[UB[, jj] > 100 , jj] <- boot_UB[UB[, jj] > 100 , jj]
				else
					UB[UB > 100] <- boot_UB[UB > 100]
		}
		
		ul.ndx <- grep("ul", tolower(names(UB)))
		if (length(ul.ndx) > 0 ){
			ulp.ndx <- grep(".p", tolower(names(UB)[ul.ndx]))
			for (jj in ul.ndx[ulp.ndx])
				if (n.class > 1)
					UB[UB[, jj] > 100 , jj] <- boot_UB[UB[, jj] > 100 , jj]
				else
					UB[UB > 100] <- boot_UB[UB > 100]
		}
		
		#---------------------------------------------------------------------------
		# Attention for calculation relative bias in case HI is near to zero
		#           a complicating factor is the presence of DRIs and the possible
		#           missings in the HI table see at the beginning f.rel.bias
		#---------------------------------------------------------------------------	
		res.boot <- list(HI = HI, boot_mean = boot_mean, LB = LB, UB = UB,
			boot_sd = boot_sd, bias = boot_mean - HI , 
			rel_bias = f.rel.bias(HI = HI, boot_mean =boot_mean, n.pred = n.pred,
				n.class = n.class))
	}
	
	#
	# AI.p-s are factors so set values to NA, except for HI
	#	
	if (match("AI.p" , table.names[[2]], nomatch = 0) > 0){
		for (nm in names(res.boot)[-1])
			if (n.class == 1){
				res.boot[[nm]]["AI"] <- HI["AI"]
				res.boot[[nm]]["AI.p"] <- NA # 1 row
			} else {
				res.boot[[nm]][, "AI"] <- HI[, "AI"]
				res.boot[[nm]][, "AI.p"] <- NA # more rows
			}
	}
	# Put all dri.name values back from HI
	for (dri.name in c("EAR1", "EAR2", "UL1", "UL2")){
		if (!is.na(match(dri.name, dimnames(HI)[[2]]))){
			for (nm in names(res.boot)[-1]){
				if (n.class == 1){
					res.boot[[nm]][dri.name] <- HI[dri.name]
				} else {
					res.boot[[nm]][, dri.name] <- HI[, dri.name]
				}
			}
		}
	}
	
	if (!is.null(spade.model))
		spade.model$res.boot <- res.boot
	else 
		spade.model <- res.boot
	return(spade.model)
}