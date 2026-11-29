# BDA400 Assignment 5 - stdev
stdev <- function(data) {
  stopifnot(is.numeric(data), length(data)>0)
  sqrt(mean((data-mean(data))^2))
}
