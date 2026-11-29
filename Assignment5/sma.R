# BDA400 Assignment 5 - sma
sma <- function(data, period) {
  stopifnot(is.numeric(data), period >= 1, period == as.integer(period))
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  vapply(seq_len(length(data)-period+1), function(i) mean(data[i:(i+period-1)]), numeric(1))
}
