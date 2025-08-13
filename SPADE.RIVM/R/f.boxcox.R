f.boxcox <-
function (x, lambda) 
{
    if (min(x) <= 0) 
        stop("f.boxcox: x should be positive")
    if (lambda == 0) 
        return(log(x))
    else return((x^lambda - 1)/lambda)
}
