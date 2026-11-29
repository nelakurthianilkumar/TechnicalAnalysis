library(quantmod)
library(TTR)

# Function to import stock data
load_stock_data <- function(file = "portfolio.txt") {
  
  symbols <- readLines(file)
  stock_data <- list()
  
  for (symbol in symbols) {
    
    data <- getSymbols(
      symbol,
      src = "yahoo",
      from = "2025-01-01",
      to = "2026-11-28",
      auto.assign = FALSE
    )
    
    df <- data.frame(
      Date = as.Date(index(data)),
      Open = as.numeric(Op(data)),
      High = as.numeric(Hi(data)),
      Low = as.numeric(Lo(data)),
      Close = as.numeric(Cl(data)),
      Volume = as.numeric(Vo(data)),
      Adjusted = as.numeric(Ad(data))
    )
    
    stock_data[[symbol]] <- df
    
    cat("Successfully loaded:", symbol,
        "- Records:", nrow(df), "\n")
  }
  
  return(stock_data)
}

# Load portfolio stock data
stock_data <- load_stock_data()

# Verify imported stocks
print(names(stock_data))

# Display first six records of Apple
head(stock_data[["AAPL"]])

# Verify number of records for each stock
sapply(stock_data, nrow)
# Step 6: Calculate basic statistics

# Function to calculate statistical mode
calculate_mode <- function(x) {
  x <- x[!is.na(x)]
  values <- unique(x)
  counts <- tabulate(match(x, values))
  
  if (max(counts) == 1) {
    return(NA_real_)
  }
  
  values[which.max(counts)]
}

# Function to calculate stock statistics
calculate_statistics <- function(df) {
  
  prices <- df$Close
  moving_avg <- TTR::SMA(prices, n = 20)
  
  data.frame(
    Mean = mean(prices, na.rm = TRUE),
    Mode = calculate_mode(prices),
    Median = median(prices, na.rm = TRUE),
    Standard_Deviation = sd(prices, na.rm = TRUE),
    Moving_Average_20 = tail(moving_avg, 1)
  )
}

# Calculate statistics for all stocks
stock_statistics <- do.call(
  rbind,
  lapply(stock_data, calculate_statistics)
)

# Display calculated statistics
print(round(stock_statistics, 2))

# Save statistics to CSV file
write.csv(
  stock_statistics,
  "stock_statistics.csv"
)
# Step 7: Data display and visualizations

# Display stock statistics
View(stock_statistics)

# Function to plot stock prices and moving average
plot_stock <- function(symbol) {
  
  df <- stock_data[[symbol]]
  dates <- as.Date(df$Date)
  moving_avg <- TTR::SMA(df$Close, n = 20)
  
  plot(
    dates, df$Close,
    type = "l",
    col = "blue",
    lwd = 2,
    main = paste(symbol, "- Stock Price Analysis"),
    xlab = "Date",
    ylab = "Closing Price ($)"
  )
  
  lines(dates, moving_avg,
        col = "red", lwd = 2)
  
  legend(
    "topleft",
    legend = c("Closing Price", "20-Day Moving Average"),
    col = c("blue", "red"),
    lty = 1,
    lwd = 2,
    cex = 0.8
  )
}

# Display Apple stock chart
plot_stock("AAPL")

# Save charts for all five stocks
for (symbol in names(stock_data)) {
  
  png(
    paste0(symbol, "_chart.png"),
    width = 1200,
    height = 800,
    res = 120
  )
  
  plot_stock(symbol)
  dev.off()
}

# Verify generated files
list.files()
