# BDA400 Assignment 5 - macd
macd <- function(data, short_period, long_period, signal_period) {
  m <- ema(data, short_period)-ema(data, long_period)
  s <- ema(m, signal_period)
  list(macd_line=m, signal_line=s, histogram=m-s)
}
