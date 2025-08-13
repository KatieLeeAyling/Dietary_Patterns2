f.nci.back <-
function (x, sigma, lambda) 
{
    sigma2 <- sigma^2
    if (lambda == 0) 
        out <- exp(x + 0.5 * sigma2)
    else {
        out <- (lambda * x + 1)^(1/lambda) + 0.5 * (1 - lambda) * 
            (lambda * x + 1)^(1/lambda - 2) * sigma2
    }
    if (is.na(out)) 
        out <- 0
    return(out)
}
