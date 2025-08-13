f.smooth <- function(data, yrs , type = "freq")
{
	nms.data <- names(data)
	res.smooth <- matrix(-Inf,ncol=ncol(data),nrow=nrow(data))
	if (nrow(data)==length(yrs)) {
		for (ii in 1:ncol(data)) 
			res.smooth[,ii] <- as.numeric(predict(loess(data[,ii]~yrs,data=data)))
		if (min(res.smooth) == -Inf)
			stop("f.smooth: loess smoothing went wrong")
		res.smooth <- data.frame(res.smooth)
		names(res.smooth) <- nms.data
	}
	else {
		res.smooth <- NULL
		stop("f.smooth: nrows of data is different from number of years")
	}	
	return(res.smooth)
}