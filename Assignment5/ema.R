# BDA400 Assignment 5 - ema
ema <- function(data, period) {
  stopifnot(is.numeric(data), period >= 1, period == as.integer(period))
  if (!length(data)) return(numeric(0))
  a <- 2/(period+1)
  out <- data
  if (length(data)>1) for (i in 2:length(data)) out[i] <- (data[i]-out[i-1])*a+out[i-1]
  out
}
