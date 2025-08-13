f.mfp.predict <-
	function (mfp.model, newdata, other.coef = NULL, type = "tia") 
{
	if (!is.null(other.coef)) {
		if (length(other.coef) > 3) 
			return(NULL)
	}
	else if (type == "tia") 
		if (length(mfp.model$mfp.coef.ia) > 3) 
			return(NULL)
		else if (type == "tif") 
			if (length(mfp.model$mfp.coef.if) > 3) 
				return(NULL)
	if (class(mfp.model)[1] == "list") 
		if (type == "tia") 
			mfp.mdl <- list(powers = mfp.model$mfp.powers.ia, 
				fit = mfp.model$mfp.coef.ia, scale = mfp.model$mfp.scale.ia)
		else if (type == "tif") 
			mfp.mdl <- list(powers = mfp.model$mfp.powers.if, 
				mfp.model$coef, scale = mfp.model$mfp.scale.if)
		else mfp.mdl <- list(powers = mfp.model$mfp.powers, fit = mfp.model$mfp.fit, 
				scale = mfp.model$mfp.scale)
	nms <- dimnames(mfp.mdl$powers)[[1]]
	n.nms <- length(nms)
	if (is.null(other.coef)) 
		other.coef <- as.numeric(mfp.mdl$mfp.coef.ia)
	else other.coef <- as.numeric(other.coef)
	yyy <- rep(other.coef[1], nrow(newdata))
	#
	# Construction of prediction below goes wrong if age starts with zero
	# in this case mfp shift all ages with one to the right. 
	# So use also the shift 
	#
	if (length(other.coef) > 1) {
		jj <- 2
		for (ii in 1:n.nms) {
			tmp <- (newdata[, nms[ii]] + mfp.mdl$scale[ii, 1])/mfp.mdl$scale[ii, 2]
			if (!is.na(mfp.mdl$powers[ii, 1])) {
				if (mfp.mdl$powers[ii, 1] != 0) 
					yyy <- yyy + other.coef[jj] * (tmp^(mfp.mdl$powers[ii,	1]))
				else yyy <- yyy + other.coef[jj] * log(tmp)
				jj <- jj + 1
			}
			if (!is.na(mfp.mdl$powers[ii, 2])) {
				if (mfp.mdl$powers[ii, 1] != mfp.mdl$powers[ii, 2]) {
					if (mfp.mdl$powers[ii, 2] != 0) 
						yyy <- yyy + other.coef[jj] * tmp^(mfp.mdl$powers[ii, 2])
					else yyy <- yyy + other.coef[jj] * log(tmp)
				}
				else {
					if (mfp.mdl$powers[ii, 2] != 0) 
						yyy <- yyy + other.coef[jj] * (tmp^(mfp.mdl$powers[ii, 1])) * log(tmp)
					else yyy <- yyy + other.coef[jj] * log(tmp)^2
				}
				jj <- jj + 1
			}
		} 
	}
	return(yyy)
}
