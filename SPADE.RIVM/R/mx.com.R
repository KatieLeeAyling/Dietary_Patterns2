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
mx.com <-
function (x, y) 
{
    if (is.matrix(x) & is.matrix(y)) {
        if (sum(dim(x) == dim(y)) != 2) 
            stop("matrices have different dimensions")
    }
    x <- as.vector(x)
    y <- as.vector(y)
    if (length(x) != length(y)) 
        stop("vector lengths unequal")
    na.same <- is.na(x) == is.na(y)
    na.diff <- sum(!na.same)
    if (!na.diff) {
        xy.same <- x[!is.na(x)] == y[!is.na(y)]
        xy.diff <- sum(!xy.same)
    }
    else xy.diff <- 1
    return(!xy.diff)
}
