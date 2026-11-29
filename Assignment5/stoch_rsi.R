# BDA400 Assignment 5 - stoch_rsi
stoch_rsi <- function(data, period, k_period, d_period) {
  r <- rsi(data,period); valid <- r[is.finite(r)]
  k <- rep(NA_real_,length(r))
  if (length(valid) && max(valid)>min(valid)) k <- (r-min(valid))/(max(valid)-min(valid))
  kl <- sma(k,k_period); dl <- sma(kl,d_period)
  list(k_line=kl,d_line=dl)
}
