f.boxcox.lm <-
function (frml, data, lambda = c(-0.5, 1), alpha.ci = 0.05, eps = 10^-2, 
    plotit = FALSE) 
{
    if (is.null(lambda)) 
        lambda <- c(-1, 1)
    if (length(lambda) == 1) {
        res <- MASS::boxcox(frml, data = data, lambda, plotit = plotit)$y[1]
        return(data.frame(log.lik = res, lambda = lambda, LB = NA, 
            UB = NA))
    }
    else {
        xx.lambda <- seq(from = min(lambda), to = max(lambda), 
            by = (max(lambda) - min(lambda))/10)
        while (max(xx.lambda) - min(xx.lambda) > eps) {
            n.lambda <- length(xx.lambda)
            res <- MASS::boxcox(frml, data = data, xx.lambda, plotit = FALSE)$y
            ii <- (1:n.lambda)[max(res) == res]
            if (max(xx.lambda) - min(xx.lambda) > eps) {
                if (ii == n.lambda) 
                  xx.lambda <- c(xx.lambda[ii - 1], 2 * xx.lambda[n.lambda])
                else if (ii == 1) 
                  xx.lambda <- c(0.5 * xx.lambda[1], xx.lambda[2])
                else xx.lambda <- xx.lambda[c(ii - 1, ii + 1)]
                xx.lambda <- seq(min(xx.lambda), max(xx.lambda), 
                  by = (max(xx.lambda) - min(xx.lambda))/10)
            }
        }
        if (is.null(alpha.ci)) 
            return(data.frame(log.lik = res[ii], lambda = xx.lambda[ii]))
        else {
            lambda.max <- xx.lambda[ii]
            max.log.lik <- res[ii]
            xx.lambda <- seq(min(lambda), max(lambda), by = eps)
            res <- MASS::boxcox(frml, data = data, xx.lambda, plotit = FALSE)$y - 
                max.log.lik
            res2 <- MASS::boxcox(frml, data = data, xx.lambda, plotit = plotit)
            LB <- min(xx.lambda[unlist(res) > -0.5 * qchisq(1 - 
                alpha.ci, 1)])
            UB <- max(xx.lambda[unlist(res) > -0.5 * qchisq(1 - 
                alpha.ci, 1)])
            return(data.frame(log.lik = max.log.lik, lambda = lambda.max, 
                LB = LB, UB = UB))
        }
    }
}
