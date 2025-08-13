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
f.gauss.quad <- function (mu, sigma, lambda, n.nodes = 9, R.ok = FALSE)
{
	if (length(mu) == 1) {
    if (R.ok) {
      n.nodes.print <- NA
      res <- res.max <- NA
      res2 <- NULL
      while (is.na(res) & n.nodes > 1) {
      	if (lambda==0.0)
      		res <- res.max <- exp(mu+0.5*sigma)
      	else { 	
        	xx <- f.gauss.quad.prob(n.nodes, "normal", -Inf, Inf, mu, sigma)
	        res <- sum(xx$weights * ((lambda*xx$nodes+1)^(1/lambda)))
  	      if (is.na(res)) {
# if there are missing values in lambda*xx$nodes+1
# then calculated res2 as res with only lambda*xx$nodes+1 > 0
# and also the second order Taylor approximation
					 	lst <- (lambda*xx$nodes+1) > 0
      		 	xx$weights <- xx$weights[lst]
						xx$nodes <- xx$nodes[lst]
						if (is.null(res2))
		        	res2 <- c(sum(xx$weights * f.boxcox.inverse(xx$nodes,
  		        	lambda)), f.nci.back(mu, sigma, lambda))
      	  	n.nodes.print <- n.nodes
						n.nodes <- n.nodes - 1
        		res.max <- max(c(res2,res.max), na.rm = TRUE)
	      	} else {
#	 if res exists stop and determine res.max
      		res.max <- max(res,res.max, na.rm = TRUE)
					}
				}
			}
      return(res.max)
    } else
			return(.Fortran("GaussQ", mu = as.double(mu), sigma = as.double(sigma),
        lambda = as.double(lambda), gaussi = as.double(length(1)))[[4]])
  } else {
    xx <- lapply(mu, f.gauss.quad, sigma = sigma, lambda = lambda,
			n.nodes = n.nodes, R.ok = R.ok)
  	return(as.vector(unlist(xx)))
	}
}
