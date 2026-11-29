# Supply original OHLCV CSV files in data/ named by ticker, e.g. AAPL.csv.
source("run_tests.R")
files <- list.files("data",pattern="[.]csv$",full.names=TRUE)
if (!length(files)) stop("Copy original stock CSV files into data/ first")
dir.create("results",showWarnings=FALSE)
for (f in files) {
  d <- read.csv(f); names(d) <- tolower(names(d))
  stopifnot(all(c("date","open","high","low","close","volume") %in% names(d)))
  d$date <- as.Date(d$date); d <- d[order(d$date),]; stopifnot(nrow(d)>=26,all(is.finite(d$close)))
  d$sma20 <- c(rep(NA_real_,19),sma(d$close,20)); d$ema12 <- ema(d$close,12)
  d$rsi14 <- rsi(d$close,14); m <- macd(d$close,12,26,9)
  d$macd <- m$macd_line; d$signal <- m$signal_line
  d$trade <- ifelse(crossover(d$macd,d$signal)=="Up","BUY",ifelse(crossunder(d$macd,d$signal)=="True","SELL","HOLD"))
  # Example date and indicator filter: last 90 calendar days, RSI below 70.
  selected <- subset(d,date>=max(date)-90 & rsi14<70)
  ticker <- tools::file_path_sans_ext(basename(f))
  write.csv(d,file.path("results",paste0(ticker,"_indicators.csv")),row.names=FALSE)
  write.csv(selected,file.path("results",paste0(ticker,"_filtered.csv")),row.names=FALSE)
  cat(ticker, nrow(d), "records;",nrow(selected),"filtered\n")
}
