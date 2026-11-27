# Run in RStudio with the working directory set to Assignment2.
source("stock_functions.R")
# Uncomment once if packages are missing:
# install.packages(c("quantmod", "TTR"))
library(quantmod)
library(TTR)

stocks <- load_stock_data("portfolio.txt", from = "2025-01-01")
for (symbol in names(stocks)) {
  cat("\n---", symbol, "---\n")
  print(head(stocks[[symbol]], 6))
  print(tail(stocks[[symbol]], 6))
}
statistics <- summarize_portfolio(stocks, window = 20L)
print(statistics, row.names = FALSE)

# Plot each stock separately, with its 20-day moving average.
for (symbol in names(stocks)) {
  df <- stocks[[symbol]]
  sma <- TTR::SMA(df$Close, n = 20L)
  plot(df$Date, df$Close, type = "l", col = "steelblue",
       main = paste(symbol, "Closing Price and 20-Day SMA"),
       xlab = "Date", ylab = "Price (USD)")
  lines(df$Date, sma, col = "firebrick", lwd = 2)
  legend("topleft", c("Close", "20-day SMA"),
         col = c("steelblue", "firebrick"), lty = 1, bty = "n")
}
