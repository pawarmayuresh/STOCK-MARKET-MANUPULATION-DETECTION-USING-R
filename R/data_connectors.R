# ============================================
# DATA CONNECTORS MODULE
# Multi-source data ingestion system
# ============================================

library(quantmod)
library(httr)
library(jsonlite)
library(dplyr)

# ============================================
# YAHOO FINANCE CONNECTOR
# ============================================

YahooFinanceConnector <- list(
  
  fetch = function(symbol, from_date = Sys.Date() - 365, to_date = Sys.Date()) {
    cat("Yahoo Finance: Fetching", symbol, "\n")
    
    tryCatch({
      # Fetch data
      stock_data <- getSymbols(symbol, 
                               src = "yahoo", 
                               from = from_date, 
                               to = to_date, 
                               auto.assign = FALSE)
      
      # Convert to data frame
      df <- data.frame(
        timestamp = as.POSIXct(index(stock_data)),
        date = as.Date(index(stock_data)),
        symbol = symbol,
        open = as.numeric(Op(stock_data)),
        high = as.numeric(Hi(stock_data)),
        low = as.numeric(Lo(stock_data)),
        close = as.numeric(Cl(stock_data)),
        volume = as.numeric(Vo(stock_data)),
        adjusted = as.numeric(Ad(stock_data)),
        source = "yahoo_finance"
      )
      
      # Log response
      log_api_response("yahoo_finance", symbol, nrow(df), "success")
      
      cat("  ✓ Fetched", nrow(df), "records\n")
      return(df)
      
    }, error = function(e) {
      log_api_response("yahoo_finance", symbol, 0, paste("error:", e$message))
      cat("  ✗ Error:", e$message, "\n")
      return(NULL)
    })
  },
  
  fetch_realtime = function(symbol) {
    cat("Yahoo Finance: Fetching real-time", symbol, "\n")
    
    tryCatch({
      # Fetch latest data (last 2 days to ensure we get today)
      stock_data <- getSymbols(symbol, 
                               src = "yahoo", 
                               from = Sys.Date() - 2, 
                               to = Sys.Date(), 
                               auto.assign = FALSE)
      
      # Get the most recent row
      latest_idx <- nrow(stock_data)
      
      df <- data.frame(
        timestamp = as.POSIXct(Sys.time()),
        date = as.Date(index(stock_data)[latest_idx]),
        symbol = symbol,
        open = as.numeric(Op(stock_data)[latest_idx]),
        high = as.numeric(Hi(stock_data)[latest_idx]),
        low = as.numeric(Lo(stock_data)[latest_idx]),
        close = as.numeric(Cl(stock_data)[latest_idx]),
        volume = as.numeric(Vo(stock_data)[latest_idx]),
        source = "yahoo_finance_realtime"
      )
      
      log_api_response("yahoo_finance_realtime", symbol, 1, "success")
      cat("  ✓ Fetched real-time quote\n")
      return(df)
      
    }, error = function(e) {
      log_api_response("yahoo_finance_realtime", symbol, 0, paste("error:", e$message))
      cat("  ✗ Error:", e$message, "\n")
      return(NULL)
    })
  },
  
  validate = function() {
    # Test connection
    tryCatch({
      test <- getSymbols("AAPL", src = "yahoo", from = Sys.Date() - 7, auto.assign = FALSE)
      return(TRUE)
    }, error = function(e) {
      return(FALSE)
    })
  }
)

# ============================================
# BINANCE CONNECTOR (CRYPTO)
# ============================================

BinanceConnector <- list(
  
  base_url = "https://api.binance.com",
  
  fetch_klines = function(symbol, interval = "1d", limit = 500) {
    cat("Binance: Fetching", symbol, "\n")
    
    url <- paste0(BinanceConnector$base_url, "/api/v3/klines")
    
    params <- list(
      symbol = symbol,
      interval = interval,
      limit = limit
    )
    
    tryCatch({
      response <- GET(url, query = params)
      
      if (status_code(response) == 200) {
        data <- content(response, "parsed")
        save_raw_response("binance", symbol, data)
        
        if (length(data) > 0) {
          df <- data.frame(
            timestamp = as.POSIXct(sapply(data, function(x) as.numeric(x[[1]]) / 1000), origin = "1970-01-01"),
            date = as.Date(as.POSIXct(sapply(data, function(x) as.numeric(x[[1]]) / 1000), origin = "1970-01-01")),
            symbol = symbol,
            open = sapply(data, function(x) as.numeric(x[[2]])),
            high = sapply(data, function(x) as.numeric(x[[3]])),
            low = sapply(data, function(x) as.numeric(x[[4]])),
            close = sapply(data, function(x) as.numeric(x[[5]])),
            volume = sapply(data, function(x) as.numeric(x[[6]])),
            source = "binance",
            stringsAsFactors = FALSE
          )
          
          log_api_response("binance", symbol, nrow(df), "success")
          cat("  ✓ Fetched", nrow(df), "records\n")
          return(df)
        }
      }
      
      log_api_response("binance", symbol, 0, "no data")
      return(NULL)
      
    }, error = function(e) {
      log_api_response("binance", symbol, 0, paste("error:", e$message))
      cat("  ✗ Error:", e$message, "\n")
      return(NULL)
    })
  },
  
  fetch_ticker = function(symbol) {
    cat("Binance: Fetching ticker", symbol, "\n")
    
    url <- paste0(BinanceConnector$base_url, "/api/v3/ticker/24hr")
    
    tryCatch({
      response <- GET(url, query = list(symbol = symbol))
      
      if (status_code(response) == 200) {
        data <- content(response, "parsed")
        save_raw_response("binance", paste0(symbol, "_ticker"), data)
        
        df <- data.frame(
          timestamp = as.POSIXct(Sys.time()),
          date = as.Date(Sys.time()),
          symbol = symbol,
          open = as.numeric(data$openPrice),
          high = as.numeric(data$highPrice),
          low = as.numeric(data$lowPrice),
          close = as.numeric(data$lastPrice),
          volume = as.numeric(data$volume),
          price_change = as.numeric(data$priceChange),
          price_change_pct = as.numeric(data$priceChangePercent),
          trades = as.numeric(data$count),
          source = "binance",
          stringsAsFactors = FALSE
        )
        
        log_api_response("binance", symbol, 1, "success")
        cat("  ✓ Fetched ticker data\n")
        return(df)
      }
      
      log_api_response("binance", symbol, 0, "no data")
      return(NULL)
      
    }, error = function(e) {
      log_api_response("binance", symbol, 0, paste("error:", e$message))
      cat("  ✗ Error:", e$message, "\n")
      return(NULL)
    })
  },
  
  validate = function() {
    url <- paste0(BinanceConnector$base_url, "/api/v3/ping")
    
    tryCatch({
      response <- GET(url)
      return(status_code(response) == 200)
    }, error = function(e) {
      return(FALSE)
    })
  }
)

# ============================================
# LOGGING FUNCTIONS
# ============================================

log_api_response <- function(source, symbol, records, status) {
  log_entry <- data.frame(
    timestamp = Sys.time(),
    source = source,
    symbol = symbol,
    records = records,
    status = status
  )
  
  log_file <- "logs/api_calls.csv"
  
  if (file.exists(log_file)) {
    write.table(log_entry, log_file, append = TRUE, sep = ",", 
                row.names = FALSE, col.names = FALSE)
  } else {
    write.csv(log_entry, log_file, row.names = FALSE)
  }
}

save_raw_response <- function(source, symbol, data) {
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  filename <- paste0("logs/api_responses/", source, "_", symbol, "_", timestamp, ".json")
  
  write(toJSON(data, auto_unbox = TRUE, pretty = TRUE), filename)
}
