# Load required package
library(quantmod)

# Function to load stock data
load_stock_data <- function(file = "portfolio.txt") {
  
  # Read stock symbols from portfolio.txt
  symbols <- scan(file, what = character(), quiet = TRUE)
  
  # Create a list to store stock data
  stock_data <- list()
  
  # Download data for each stock
  for (symbol in symbols) {
    stock_data[[symbol]] <- getSymbols(
      symbol,
      src = "yahoo",
      auto.assign = FALSE
    )
  }
  
  return(stock_data)
}

# Run the function
stocks <- load_stock_data()

# Function to calculate basic statistics
calculate_statistics <- function(stock_data) {
  
  # Get adjusted closing prices
  prices <- as.numeric(Cl(stock_data))
  
  # Calculate 20-day moving average
  moving_average <- SMA(prices, n = 20)
  
  # Calculate mode
  get_mode <- function(x) {
    values <- unique(x)
    values[which.max(tabulate(match(x, values)))]
  }
  
  # Store statistics
  statistics <- list(
    Mean = mean(prices, na.rm = TRUE),
    Mode = get_mode(prices),
    Median = median(prices, na.rm = TRUE),
    Standard_Deviation = sd(prices, na.rm = TRUE),
    Moving_Average = moving_average
  )
  
  return(statistics)
}

# Calculate statistics for all stocks
stock_statistics <- lapply(stocks, calculate_statistics)

# Display statistics for all stocks
for (symbol in names(stock_statistics)) {
  cat("\n====================\n")
  cat("Stock:", symbol, "\n")
  cat("====================\n")
  
  print(stock_statistics[[symbol]][c(
    "Mean",
    "Mode",
    "Median",
    "Standard_Deviation"
  )])
}
# Display stock chart for AAPL
chartSeries(
  stocks[["AAPL"]],
  name = "AAPL Stock Price",
  theme = chartTheme("white")
)
# Add 20-day moving average to AAPL chart
addSMA(n = 20)