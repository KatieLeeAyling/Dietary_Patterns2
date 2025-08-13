f.GQlogit.inverse <- function (nu, sigma.b, n.nodes = 100, R.ok = TRUE){
#---------------------------------------------
# f.GQlogit.inverse
# back-transformation of Normal-logit results
# with integrating out the between-individual
# variance by Gaussian Quadrature
#---------------------------------------------
#  nu is expected value on logit-scale
#  sigma.b is sqrt(between-persin variance)
#++++ START OF INTERNAL FUNCTION DEFINITION +++
	f.logit.inverse <-
			function(x)
	{
		return(exp(x)/(1+exp(x)))
	}
	f.GQ.logit.inv <- function(nu,sigma.b,n.nodes)
	{ 
		if (length(nu) == 1 & length(sigma.b)==1)
			res <- f.gauss.quad.prob(n.nodes, "normal", -Inf, Inf, nu, sigma.b)
		return(sum(res$weights * f.logit.inverse(res$nodes)))
	}
#++++  END OF INTERNAL FUNCTION DEFINITION  +++
##	if (!R.ok)
##		stop("f.GQlogit.inverse: no Fortran implementation, yet")
	nn.nu <- length(nu)
	if (nn.nu ==1)
		resGQ <- f.GQ.logit.inv(nu,sigma.b,n.nodes)
	else if (length(sigma.b)==1) {
    resGQ <- lapply(nu, f.GQ.logit.inv, sigma.b = sigma.b,	n.nodes = n.nodes)
		resGQ <- as.vector(unlist(resGQ))
	} else if (length(sigma.b)==nn.nu) { 
		resGQ <- rep(-1,nn.nu)
		for (ii in 1:nn.nu)
			resGQ[ii] <- f.GQ.logit.inv(nu[ii],sigma.b[ii],n.nodes=n.nodes)
	}
  return(resGQ)
}