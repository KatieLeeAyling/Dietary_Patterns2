f.gamlss.plot <-
function (x, xvar = NULL, parameters = NULL, ts = FALSE, summaries = TRUE, 
	main.txt=NULL,  colours.ok= TRUE, ...) 
{
    if (!is.gamlss(x)) 
        stop(paste("This is not an gamlss object", "\n", ""))
    if (is.null(x$residuals)) 
        stop(paste("There are no quantile residuals in the object"))
    residx <- suppressWarnings(resid(x))
    w <- x$weights
    xlabel <- if (!missing(xvar)) 
        deparse(substitute(xvar))
    else deparse(substitute(index))
    if (is.null(parameters)) {
    	if (colours.ok) {
        op <- par(mfrow = c(2, 2),oma = c(0, 0, 2, 0), 	mar = 
					par("mar") + c(0, 1, 0, 0), col.axis = "blue4", col.main = "blue4", 
					col.lab = "blue4", col = "darkgreen", bg = "beige")
	      col.red <- "red"
        col.green <- "darkgreen"
      } else {     
      	op <- par(mfrow = c(2, 2), oma = c(0, 0, 2, 0), 
					mar = par("mar") + c(0, 1, 0, 0), col.axis = "black", 
					col.main = "black", col.lab = "black", bg = "white")
        col.red <- "black"
        col.green <- "darkgrey"
      }
    } else op <- parameters
    if (identical(ts, TRUE)) {
        acf.new <- acf(residx, plot = FALSE)
        plot(acf.new, xlim = c(2, length(acf.new$acf)), 
									ylim = range(acf.new$acf[-1]))
        pacf(residx)
    } else {
        if (length(residx) == x$N) {
            fittedvalues <- if (is.null(fitted(x))) 
                fitted(x, "sigma")
            else fitted(x)
            if (is.null(xvar)) 
                xvar <- seq(1, length(residx), 1)
        }
        else {
            fittedvalues <- rep(if (is.null(fitted(x))) fitted(x, 
                "sigma") else fitted(x), w)
            xvar <- if (is.null(xvar)) 
                seq(1, length(residx), 1)
            else rep(xvar, w)
        }
        plot(fittedvalues, residx, xlab = "Fitted Values", 
					ylab = "Quantile Residuals", main = "Against Fitted Values", 
					frame.plot = TRUE,cex.main=0.75)
        plot(xvar, residx, ylab = "Quantile Residuals", xlab = xlabel, 
            main = paste("Against ", xlabel), frame.plot = TRUE,cex.main=0.75)
        mtext(main.txt, outer = TRUE, cex = 0.75,col.main = "black")
    }
    plot(density(residx), xlab = "Quantile. Residuals", ylab = "Density", 
        main = "Density Estimate", frame.plot = TRUE, col = "black", 
        lwd = 0.4,cex=0.75,cex.main=0.75)
    rug(residx, col = col.red)
    qqnorm(residx, main = "Normal Q-Q Plot", xlab = "Theoretical Quantiles", 
        ylab = "Sample Quantiles", plot.it = TRUE, frame.plot = TRUE, 
        col = col.green,cex=0.75,cex.main=0.75)
    lines(residx, residx, col = col.red, lwd = 0.4, cex = 0.4)
    if (summaries) {
        qq <- as.data.frame(qqnorm(residx, plot = FALSE))
        Filliben <- cor(qq$y, qq$x)
        m.1 <- mean(residx)
        m.2 <- var(residx)
        n.obs <- sum(w)
        m.3 <- sum((residx - m.1)^3)/n.obs
        m.4 <- sum((residx - m.1)^4)/n.obs
        b.1 <- m.3^2/m.2^3
        sqrtb.1 <- sign(m.3) * sqrt(abs(b.1))
        b.2 <- m.4/m.2^2
        cat("*******************************************************************")
        cat("\n")
        if (identical(x$type, "Continuous")) {
            cat("\t", "     Summary of the Quantile Residuals")
        }
        else {
            cat("\t", "Summary of the Randomised Quantile Residuals")
        }
        cat("\n")
        cat("                           mean   = ", m.1, "\n")
        cat("                       variance   = ", m.2, "\n")
        cat("               coef. of skewness  = ", sqrtb.1, 
            "\n")
        cat("               coef. of kurtosis  = ", b.2, "\n")
        cat("Filliben correlation coefficient  = ", Filliben, 
            "\n")
        cat("*******************************************************************")
        cat("\n")
    }
    par(op)
}
