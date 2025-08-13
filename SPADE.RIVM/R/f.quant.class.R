f.quant.class <- function(yrs, yyy, sigma.b, sigma.w,lambda,prb,
	eps.prob=0.001,	eps.norm=0.1,	npop, R.ok = FALSE)
{
#++++++++++++++++++++++++++++++
# INTERN FUNCTION
#++++++++++++++++++++++++++++++
	f.intern.qc <- function(yrs,yyy,sigma.b, sigma.w, lambda , prb,
  	eps.prob, eps.norm, npop,R.ok)
	{
		npop <- npop/sum(npop)
		n.prb <- length(prb)
		n.yrs <- length(yrs)
		qs <- outer(qnorm(prb,0,sigma.b),yyy,"+")
##		print(qs)
		qs <- f.gauss.quad(qs,sigma.w,lambda,R.ok=R.ok)
		min.qs <- min(qs)
		max.qs <- max(qs)
		qn <- mean(qs)
##		cat("f.quant.class: min.qs =",min.qs,"max.qs =",max.qs,"qn =",qn,"\n")
		if (min.qs < max.qs) {
			qn.old <- 10
#		
#		total.percentage.exceedances over class with yrs1:yrs2
#		sum(precentage-*npop-]/sum(population-)
#
			tmp.prob <- f.bisection(yrs,yyy,sigma.b,sigma.w,lambda,
				rep(qn,n.yrs),eps.prob=eps.prob,eps.norm=eps.norm,R.ok=R.ok)
##		cat("f.quant.class: tmp.prob",tmp.prob[1],tmp.prob[2],"\n")
			prb.tot <-sum(npop*tmp.prob)
			while (abs(prb.tot-prb) > eps.prob & abs(qn.old-qn)>eps.norm) {
			  if (prb.tot < prb)
					min.qs <- qn
				else
					max.qs <- qn
				qn.old <- qn
		  	qn <- mean(c(min.qs,max.qs))
				tmp.prob <- f.bisection(yrs,yyy,sigma.b,sigma.w,lambda,
					rep(qn,n.yrs),eps.prob=eps.prob,eps.norm=eps.norm, R.ok=R.ok)
###print(tmp.prob)
				prb.tot <- sum(npop*tmp.prob)
##			print(c(tmp.prob,prb.tot,qn.old,qn))
			}
		}
		return(qn)
	}
#++++++++++++++++++++++++++++++
# Start program
#++++++++++++++++++++++++++++++
	qn <- rep(-999,length(prb))
	for (ii in 1:length(prb))
	  qn[ii] <- f.intern.qc (yrs, yyy, sigma.b, sigma.w, lambda, prb[ii],
				eps.prob,	eps.norm, npop, R.ok=R.ok)
 	return(qn)
}

