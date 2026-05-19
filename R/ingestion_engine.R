# ============================================
# INGESTION ENGINE
# Centralized data ingestion orchestrator
# ============================================

source("R/data_connectors.R")

# ============================================
# UNIFIED FETCH FUNCTIONS
# ============================================

fetch_stock_data <- function(symbol, from_date = Sys.Date() - 365, to_date = Sys.Date()) {
  cat("\n=== FETCHING STOCK DATA ===\n")
  cat("Symbol:", symbol, "\n")
  cat("Source: Yahoo Finance (FREE)\n")
  cat("Period:", from_date, "to", to_date, "\n\n")
  
  data <- YahooFinanceConnector$fetch(symbol, from_date, to_date)
  
  if (!is.null(data)) {
    # Save to raw data
    save_raw_data(data, "stock")
    return(data)
  }
  
  return(NULL)
}

fetch_crypto_data <- function(symbol, interval = "1d", limit = 500) {
  cat("\n=== FETCHING CRYPTO DATA ===\n")
  cat("Symbol:", symbol, "\n")
  cat("Interval:", interval, "\n\n")
  
  data <- BinanceConnector$fetch_klines(symbol, interval, limit)
  
  if (!is.null(data)) {
    # Save to raw data
    save_raw_data(data, "crypto")
    return(data)
  }
  
  return(NULL)
}

fetch_realtime_stock <- function(symbol) {
  cat("\n=== FETCHING REALTIME STOCK DATA ===\n")
  cat("Symbol:", symbol, "\n")
  cat("Source: Yahoo Finance (FREE)\n\n")
  
  # Yahoo Finance real-time quote
  data <- YahooFinanceConnector$fetch_realtime(symbol)
  
  if (!is.null(data)) {
    save_raw_data(data, "realtime_stock")
    return(data)
  }
  
  return(NULL)
}

fetch_realtime_crypto <- function(symbol) {
  cat("\n=== FETCHING REALTIME CRYPTO DATA ===\n")
  cat("Symbol:", symbol, "\n\n")
  
  data <- BinanceConnector$fetch_ticker(symbol)
  
  if (!is.null(data)) {
    save_raw_data(data, "realtime_crypto")
    return(data)
  }
  
  return(NULL)
}

# ============================================
# BATCH FETCHING
# ============================================

fetch_multiple_stocks <- function(symbols, from_date = Sys.Date() - 365, to_date = Sys.Date()) {
  cat("\n=== BATCH FETCHING STOCKS ===\n")
  cat("Symbols:", length(symbols), "\n")
  cat("Source: Yahoo Finance (FREE)\n\n")
  
  results <- list()
  
  for (symbol in symbols) {
    data <- fetch_stock_data(symbol, from_date, to_date)
    if (!is.null(data)) {
      results[[symbol]] <- data
    }
    Sys.sleep(1)  # Rate limiting
  }
  
  cat("\n✓ Fetched", length(results), "out of", length(symbols), "symbols\n")
  return(results)
}

fetch_multiple_crypto <- function(symbols, interval = "1d", limit = 500) {
  cat("\n=== BATCH FETCHING CRYPTO ===\n")
  cat("Symbols:", length(symbols), "\n\n")
  
  results <- list()
  
  for (symbol in symbols) {
    data <- fetch_crypto_data(symbol, interval, limit)
    if (!is.null(data)) {
      results[[symbol]] <- data
    }
    Sys.sleep(0.5)  # Rate limiting
  }
  
  cat("\n✓ Fetched", length(results), "out of", length(symbols), "symbols\n")
  return(results)
}

# ============================================
# DATA STORAGE
# ============================================

save_raw_data <- function(data, data_type) {
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  symbol <- unique(data$symbol)[1]
  
  filename <- paste0("data/raw/", data_type, "_", symbol, "_", timestamp, ".csv")
  write.csv(data, filename, row.names = FALSE)
  
  cat("  ✓ Saved to:", filename, "\n")
}

# ============================================
# STREAMING ENGINE (POLLING-BASED)
# ============================================

StreamingEngine <- list(
  
  active = FALSE,
  symbols = NULL,
  interval = 60,  # seconds
  callback = NULL,
  
  start = function(symbols, interval = 60, callback = NULL) {
    cat("\n=== STARTING STREAMING ENGINE ===\n")
    cat("Symbols:", paste(symbols, collapse = ", "), "\n")
    cat("Interval:", interval, "seconds\n\n")
    
    StreamingEngine$active <<- TRUE
    StreamingEngine$symbols <<- symbols
    StreamingEngine$interval <<- interval
    StreamingEngine$callback <<- callback
    
    cat("✓ Streaming engine started\n")
    cat("  Press Ctrl+C to stop\n\n")
    
    while (StreamingEngine$active) {
      cat("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] Polling...\n")
      
      for (symbol in StreamingEngine$symbols) {
        data <- fetch_realtime_stock(symbol, "alpha_vantage")
        
        if (!is.null(data) && !is.null(StreamingEngine$callback)) {
          StreamingEngine$callback(data)
        }
      }
      
      cat("  Waiting", StreamingEngine$interval, "seconds...\n\n")
      Sys.sleep(StreamingEngine$interval)
    }
  },
  
  stop = function() {
    cat("\n=== STOPPING STREAMING ENGINE ===\n")
    StreamingEngine$active <<- FALSE
    cat("✓ Streaming engine stopped\n")
  }
)

# ============================================
# CONNECTOR VALIDATION
# ============================================

validate_connectors <- function() {
  cat("\n=== VALIDATING FREE CONNECTORS ===\n\n")
  
  results <- list(
    yahoo_finance = YahooFinanceConnector$validate(),
    binance = BinanceConnector$validate()
  )
  
  for (name in names(results)) {
    status <- if (results[[name]]) "✓ ONLINE (FREE)" else "✗ OFFLINE"
    cat(sprintf("%-20s %s\n", paste0(name, ":"), status))
  }
  
  cat("\n")
  return(results)
}
