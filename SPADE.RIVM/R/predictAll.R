#' This function ...
#' 
#' @param object =
#' 
#' 
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' To be done
#' 
#' @export

predictAll <- function (object, newdata = NULL, type = c("response", "link", 
    "terms"), terms = NULL, se.fit = FALSE, use.weights = FALSE, 
    data = NULL, y.value = "median", set.to = .Machine$double.xmin, 
    output = c("list", "matrix"), ...) 
{
    concat <- function(..., names = NULL) {
        tmp <- list(...)
        if (is.null(names)) 
            names <- names(tmp)
        if (is.null(names)) 
            names <- sapply(as.list(match.call()), deparse)[-1]
        if (any(sapply(tmp, is.matrix) | sapply(tmp, is.data.frame))) {
            len <- sapply(tmp, function(x) c(dim(x), 1)[1])
            len[is.null(len)] <- 1
            data <- rbind(...)
        }
        else {
            len <- sapply(tmp, length)
            data <- unlist(tmp)
        }
        namelist <- factor(rep(names, len), levels = names)
        return(data.frame(data, source = namelist))
    }
    type <- match.arg(type)
    output <- match.arg(output)
    Call <- object$call
    N <- object$N
    npar <- length(object$parameters)
    ResCha <- as.character(object$mu.formula[2][[1]])
    DatA <- if (is.null(data)) {
        if (!is.null(Call$data)) 
            eval(Call$data)
        else stop("define the original data using the option data")
    }
    else data
    if (is.null(newdata)) {
        if (output == "list") {
            out <- list(y = object$y)
            if ("mu" %in% object$par) 
                out$mu <- lpred(object, what = "mu", type = type, 
                  terms = terms, se.fit = se.fit, ...)
            if ("sigma" %in% object$par) 
                out$sigma <- lpred(object, what = "sigma", type = type, 
                  terms = terms, se.fit = se.fit, ...)
            if ("nu" %in% object$par) 
                out$nu <- lpred(object, what = "nu", type = type, 
                  terms = terms, se.fit = se.fit, ...)
            if ("tau" %in% object$par) 
                out$tau <- lpred(object, what = "tau", type = type, 
                  terms = terms, se.fit = se.fit, ...)
            attr(out, "family") <- object$family
            return(out)
        }
        if (output == "matrix") {
            prematrix <- matrix(0, ncol = length(object$parameters) + 
                1, nrow = N)
            colnames(prematrix) <- c("y", object$parameters)
            prematrix[, 1] <- object$y
            if (se.fit) {
                predse <- matrix(0, ncol = length(object$parameters), 
                  nrow = N)
                colnames(predse) <- object$parameters
                for (i in 1:length(object$parameters)) {
                  PVaSE <- lpred(object, parameter = object$parameter[i], 
                    type = type, se.fit = TRUE)
                  prematrix[, i + 1] <- PVaSE$fit
                  predse[, i] <- PVaSE$se.fit
                }
                colnames(predse) <- paste0(colnames(predse), ".se")
                matout <- cbind(prematrix, predse)
                attr(matout, "family") <- object$family
                return(matout)
            }
            else {
                for (i in object$parameters) {
                  prematrix[, i] <- lpred(object, parameter = i, 
                    type = type)
                }
                attr(prematrix, "family") <- object$family
                return(prematrix)
            }
        }
    }
    else {
        pN <- dim(newdata)[1]
        if (!(inherits(newdata, "data.frame"))) 
            stop("newdata must be a data frame ")
        if ((use.weights == FALSE) && (se.fit == FALSE)) {
            if (output == "list") {
                out <- list()
                whetherFitted <- as.gamlss.family(object$family[1])$par
                if ("mu" %in% object$par) 
                  out$mu <- if (whetherFitted$mu) 
                    predict.gamlss(object, newdata = newdata, what = "mu", 
                      type = type, terms = terms, se.fit = se.fit, 
                      data = DatA)
                  else rep(fitted(object)[1], pN)
                if ("sigma" %in% object$par) 
                  out$sigma <- if (whetherFitted$sigma) 
                    predict.gamlss(object, newdata = newdata, data = DatA, 
                      what = "sigma", type = type, terms = terms, 
                      se.fit = se.fit)
                  else rep(fitted(object, "sigma")[1], pN)
                if ("nu" %in% object$par) 
                  out$nu <- if (whetherFitted$nu) 
                    predict.gamlss(object, newdata = newdata, data = DatA, 
                      what = "nu", type = type, terms = terms, 
                      se.fit = se.fit)
                  else rep(fitted(object, "nu")[1], pN)
                if ("tau" %in% object$par) 
                  out$tau <- if (whetherFitted$tau) 
                    predict.gamlss(object, newdata = newdata, data = DatA, 
                      what = "tau", type = type, terms = terms, 
                      se.fit = se.fit)
                  else rep(fitted(object, "tau")[1], pN)
                if (any(as.character(object$mu.formula[[2]]) %in% 
                  names(newdata))) 
                  out$y <- newdata[, as.character(object$mu.formula[[2]])]
                attr(out, "family") <- object$family
                return(out)
            }
            if (output == "matrix") {
                ifY <- any(as.character(object$mu.formula[[2]]) %in% 
                  names(newdata))
                if (ifY) {
                  prematrix <- matrix(0, ncol = length(object$parameters) + 
                    1, nrow = pN)
                  colnames(prematrix) <- c("y", object$parameters)
                  prematrix[, 1] <- newdata[, as.character(object$mu.formula[[2]])]
                }
                else {
                  prematrix <- matrix(0, ncol = length(object$parameters), 
                    nrow = pN)
                  colnames(prematrix) <- object$parameters
                }
                for (i in object$parameters) {
                  prematrix[, i] <- predict.gamlss(object, newdata = newdata, 
                    what = i, type = type, terms = terms, se.fit = se.fit, 
                    data = DatA)
                }
                attr(prematrix, "family") <- object$family
                return(prematrix)
            }
        }
        if ((use.weights == TRUE) || (se.fit == TRUE)) {
            ifY <- any(ResCha %in% names(newdata))
            DatA <- DatA[match(names(newdata), names(DatA), nomatch = 0)]
            DatA <- concat(DatA, newdata)
            oldweights <- object$weights
            oldresponse <- object$y
            pN <- dim(newdata)[1]
            DatA$Weights <- c(rep(1, N) * oldweights, rep(set.to, 
                pN))
            yval <- if (ifY) 
                newdata[, ResCha]
            else {
                if (!is.numeric(y.value)) 
                  rep(do.call(y.value, list(x = oldresponse)), 
                    pN)
                else rep(y.value, pN)
            }
            DatA[[ResCha]] <- c(oldresponse, yval)
            newobj <- update(object, data = DatA, weights = DatA$Weights, 
                trace = FALSE)
            DiffAIC <- AIC(object, newobj, k = 0)
            if (abs(diff(DiffAIC[, 2])) > 1) 
                warning("the global deviances differ more that 1 ")
            if (abs(diff(DiffAIC[, 1])) > 0.5) 
                warning("the degrees of freedom differ more that 0.5 ")
            cat("dev:", deviance(object), deviance(newobj), deviance(object) - 
                deviance(newobj), "\n")
            cat("df:", object$df.fit, newobj$df.fit, object$df.fit - 
                newobj$df.fit, "\n")
            prematrix <- matrix(0, ncol = length(object$parameters) + 
                1, nrow = pN)
            colnames(prematrix) <- c("y", object$parameters)
            prematrix[, "y"] <- yval
            if (se.fit) {
                predse <- matrix(0, ncol = length(object$parameters), 
                  nrow = pN)
                colnames(predse) <- object$parameters
                for (i in object$parameters) {
                  PVaSE <- lpred(newobj, parameter = i, type = type, 
                    se.fit = TRUE)
                  prematrix[, i] <- PVaSE$fit[(N + 1):(N + pN)]
                  predse[, i] <- PVaSE$se.fit[(N + 1):(N + pN)]
                }
                colnames(predse) <- paste(colnames(predse), ".se")
                listout <- if (output == "matrix") 
                  cbind(prematrix, predse)
                else as.list(data.frame(cbind(prematrix, predse)))
                return(listout)
            }
            else {
                for (i in object$parameters) {
                  prematrix[, i] <- lpred(newobj, parameter = i, 
                    type = type)[(N + 1):(N + pN)]
                }
                listout <- if (output == "matrix") 
                  prematrix
                else as.list(data.frame(prematrix))
                return(listout)
            }
        }
    }
}
