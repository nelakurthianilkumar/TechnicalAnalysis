# Run from the Assignment5 directory.
for (f in c("sma","ema","macd","stdev","linreg","rsi","stoch_rsi","crossover","crossunder")) source(paste0(f,".R"))
check <- function(name, actual, expected) {
  stopifnot(isTRUE(all.equal(actual,expected)))
  cat(name, ": PASS\n",sep="")
}
check("SMA",sma(1:5,3),c(2,3,4))
check("EMA",ema(c(2,4,6),3),c(2,3,4.5))
check("MACD",macd(c(2,4,6),1,3,1),list(macd_line=c(0,1,1.5),signal_line=c(0,1,1.5),histogram=c(0,0,0)))
check("STDEV",stdev(c(1,3)),1)
check("LINREG",linreg(c(2,4,6,8),4,0),list(slope=2,intercept=0,predicted_values=c(2,4,6,8)))
check("RSI",rsi(1:5,2),c(NA_real_,NA_real_,100,100,100))
check("STOCH RSI",stoch_rsi(c(1,2,1,2),1,1,1),list(k_line=c(NA_real_,1,0,1),d_line=c(NA_real_,1,0,1)))
check("CROSSOVER",crossover(c(1,3,1),c(2,2,2)),c("None","Up","Down"))
check("CROSSUNDER",crossunder(c(1,3,1),c(2,2,2)),c("None","False","True"))
cat("All nine indicator checks passed.\n")
