f.bisection <- function(yrs,nu,sigma.b,sigma.w,lambda,norm, 
	eps.prob =0.001, eps.norm = 0.1,R.ok=R.ok)
{
#---------------------------------------------------------------------------
# f.bisection
#-----------------
# function for calculation the percentage
# usual intakes of only amount below a norm
# This function is much faster and very precise
# than a simulation (which is not needed!
#
# yrs  = a vector of the years under study
# nu   = a vector of mean intakes for yrs
# norm = a vector with the norm of the corresponding age in yrs
#============================================================================
	n.yrs <- length(yrs)
	tmp.prob <- rep (-1,n.yrs)
	for ( ii in 1:n.yrs) {
	  if (!sum(is.na(norm[ii]))>0){
if (R.ok){
			prb <- c(0.05,0.5,0.95)
			qq.ui <- f.gauss.quad(qnorm(prb,nu[ii],sigma.b),sigma.w,lambda, R.ok=R.ok)
			while(abs(qq.ui[3]-qq.ui[1]) > eps.norm & prb[3]-prb[1] > eps.prob){
			  if (norm[ii] >= qq.ui[3]) {
			    prb[1] <- prb[3]
			    qq.ui[1] <- qq.ui[3]
			    prb[3] <- 1 - (1-prb[3])/1000
			    qq.ui[3] <- f.gauss.quad(qnorm(prb[3],nu[ii],sigma.b),sigma.w,lambda,
						R.ok=R.ok)
			  } else if (norm[ii] <= qq.ui[1]){
			    prb[3] <- prb[1]
			    qq.ui[3] <- qq.ui[1]
			    prb[1] <- prb[1]/10000000
			    qq.ui[1] <- f.gauss.quad(qnorm(prb[1],nu[ii],sigma.b),sigma.w,lambda,
						R.ok=R.ok)

			  } else if (qq.ui[2] <= norm[ii]) {
					qq.ui[1] <- qq.ui[2]
					prb[1] <- prb[2]
				} else {
					qq.ui[3] <- qq.ui[2]
					prb[3] <- prb[2]
				}
				prb[2] <- mean(prb[c(1,3)])
				qq.ui[2] <- f.gauss.quad(qnorm(prb[2],nu[ii],sigma.b),sigma.w,lambda,
					R.ok=R.ok)
			}
      tmp.prob[ii] <- prb[2]
} else
 			tmp.prob[ii] <- .Fortran("bisect", nu = as.double(nu[ii]),
				sigmaB = as.double(sigma.b), sigmaW = as.double(sigma.w), lambda =
				as.double(lambda), norm = as.double(norm[ii]),
				absnor= as.double(eps.norm),abspro = as.double(eps.prob),
				prob = as.double(length(1)))[[8]]
		} else
		tmp.prob[ii] <- NA
	}
	return(tmp.prob)
}
