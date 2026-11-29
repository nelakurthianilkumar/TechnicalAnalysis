# BDA400 Assignment 5 - linreg
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  n <- length(regressionSource)
  stopifnot(regressionLength <= n, regressionLength >= 2, regressionOffset >= 0, regressionOffset < regressionLength)
  start <- max(1,n-regressionLength+regressionOffset)
  end <- min(n,n-regressionOffset)
  if (end-start<1) stop("Insufficient regression points")
  y <- regressionSource[start:end]; x <- seq_along(y)
  slope <- sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
  intercept <- mean(y)-slope*mean(x)
  list(slope=slope, intercept=intercept, predicted_values=slope*x+intercept)
}
