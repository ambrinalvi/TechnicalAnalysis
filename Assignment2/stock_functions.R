# BDA400 Assignment 2 — stock utilities
# Install packages once in RStudio: install.packages(c("quantmod", "TTR"))
# Run this script from the Assignment2 project directory.

read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) stop("Portfolio file not found: ", file)
  symbols <- unique(trimws(readLines(file, warn = FALSE)))
  symbols[nzchar(symbols) & !startsWith(symbols, "#")]
}

load_stock_data <- function(file = "portfolio.txt", from = "2025-01-01") {
  if (!requireNamespace("quantmod", quietly = TRUE)) stop("Install quantmod")
  result <- list()
  for (symbol in read_portfolio(file)) {
    tryCatch({
      prices <- quantmod::getSymbols(symbol, src = "yahoo", from = from,
                                      auto.assign = FALSE, warnings = FALSE)
      data <- data.frame(Date = as.Date(zoo::index(prices)),
                         Open = as.numeric(quantmod::Op(prices)),
                         High = as.numeric(quantmod::Hi(prices)),
                         Low = as.numeric(quantmod::Lo(prices)),
                         Close = as.numeric(quantmod::Cl(prices)),
                         Volume = as.numeric(quantmod::Vo(prices)),
                         Adjusted = as.numeric(quantmod::Ad(prices)))
      result[[symbol]] <- data
    }, error = function(e) warning(symbol, ": ", conditionMessage(e)))
  }
  result
}

# Mode for continuous prices: most frequent exact value; ties yield NA.
price_mode <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  freq <- table(x)
  if (max(freq) == 1L || sum(freq == max(freq)) > 1L) return(NA_real_)
  as.numeric(names(freq)[which.max(freq)])
}

calculate_statistics <- function(data, symbol = "Unknown", window = 20L) {
  stopifnot(is.data.frame(data), "Close" %in% names(data), window >= 1)
  close <- data$Close
  valid <- close[is.finite(close)]
  if (!length(valid)) stop("No valid closing prices")
  moving_average <- TTR::SMA(close, n = window)
  data.frame(Symbol = symbol, Observations = length(valid),
             Mean = mean(valid), Median = median(valid),
             Mode = price_mode(valid), StdDev = if(length(valid)>1) sd(valid) else NA_real_,
             Latest_Close = tail(valid, 1),
             Latest_SMA = tail(moving_average, 1))
}

summarize_portfolio <- function(stock_data, window = 20L) {
  if (!length(stock_data)) stop("No stock data was downloaded")
  do.call(rbind, lapply(names(stock_data), function(s)
    calculate_statistics(stock_data[[s]], s, window)))
}
