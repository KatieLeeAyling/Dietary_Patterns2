fp.fit <-
function (X, Y, df, dfr, cox, gauss, shift, scale, ...) 
{
    X <- X[, apply(X, 2, function(x) !all(x == 0)), drop = FALSE]
    x <- X[, 1]
    Xcov <- X[, -1, drop = FALSE]
    ncov <- ncol(Xcov)
    nobs <- nrow(X)
    pwrs <- c(-2, -1, -0.5, 0, 0.5, 1, 2, 3)
    npwrs <- length(pwrs)
    dev2 <- dev4 <- Inf
    if (cox) {
        if (exists("coxph.fit")) 
            fitter <- get("coxph.fit", pos = 1)
        else fitter <- getFromNamespace("coxph.fit", "survival")
        dv <- "loglik"
    }
    else {
        fitter <- get("glm.fit", pos = 1)
        dv <- "deviance"
    }
    n <- 1 + cox
    fit <- fitter(X, Y, ...)
    dispersion <- if (gauss) {
        if (fit$df.residual > 0) 
            sum(fit$residuals^2)/fit$df.residual
        else Inf
    }
    else 1
    dev <- (-2)^cox * fit[[dv]]
    dev1 <- dev[n]
    if (!ncov) 
        dev0 <- dev[1]
    else dev0 <- (-2)^cox * fitter(Xcov, Y, ...)[[dv]][n]
    if (df > 1) {
        for (i in 1:npwrs) {
            x.fp <- fp.gen(x, pwrs[i], shift, scale)
            dev <- (-2)^cox * fitter(cbind(x.fp, Xcov), Y, ...)[[dv]][n]
            if (!is.null(dev) & dev < dev2) {
                dev2 <- dev
                pwr2 <- pwrs[i]
            }
            if (df == 4) {
                x.fp <- fp.gen(x, c(pwrs[i], pwrs[i]), shift, 
                  scale)
                dev <- (-2)^cox * fitter(cbind(x.fp, Xcov), Y, 
                  ...)[[dv]][n]
                if (!is.null(dev) & dev < dev4) {
                  dev4 <- dev
                  pwr4 <- c(pwrs[i], pwrs[i])
                }
                j <- i + 1
                while (j <= npwrs) {
                  x.fp <- fp.gen(x, c(pwrs[i], pwrs[j]), shift, 
                    scale)
                  dev <- (-2)^cox * fitter(cbind(x.fp, Xcov), 
                    Y, ...)[[dv]][n]
                  if (!is.null(dev) & dev < dev4) {
                    dev4 <- dev
                    pwr4 <- c(pwrs[i], pwrs[j])
                  }
                  j <- j + 1
                }
            }
        }
    }
    dev <- c(dev0, dev1, dev2, dev4)
    if (df < 4) 
        dev[4] <- pwr4 <- NA
    if (df < 2) 
        dev[3] <- pwr2 <- NA
    fit <- list(pwr4 = pwr4, pwr2 = pwr2, dev4 = dev[4], dev2 = dev[3], 
        dev1 = dev[2], dev0 = dev[1], dispersion = dispersion, 
        nobs = nobs, dfr = dfr, df = df, gauss = gauss)
    return(fit)
}
