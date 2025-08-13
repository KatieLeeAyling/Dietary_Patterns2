f.boxcox.inverse <-
function (x, lambda) 
{
    if (lambda == 0) 
        return(exp(x))
    else return((lambda * x + 1)^(1/lambda))
}
