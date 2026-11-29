# BDA400 Assignment 5 - rsi
rsi <- function(data, period) {
  stopifnot(is.numeric(data), period>=1, period==as.integer(period))
  n <- length(data); out <- rep(NA_real_,n)
  if (n<=period) return(out)
  gains <- pmax(diff(data),0); losses <- pmax(-diff(data),0)
  g <- mean(gains[seq_len(period)]); l <- mean(losses[seq_len(period)])
  # Follow the supplied pseudocode, including smoothing at the first output.
  for (i in (period+1):n) {
    g <- (g*(period-1)+gains[i-1])/period
    l <- (l*(period-1)+losses[i-1])/period
    out[i] <- if (is.na(g+l)) NA_real_ else if (l==0) if (g==0) 50 else 100 else 100-100/(1+g/l)
  }
  out
}
