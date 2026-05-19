# ============================================
# MARKET ABSTRACTION LAYER
# Unified API interface for multiple markets
# ============================================

library(httr)
library(jsonlite)

# ============================================
# UNIFIED MARKET API
# ============================================

MarketAPI <- list(
  
  # Retry configuration
  max_retries = 3,
  retry_delay = 1,
  
  # Rate limiting
  last_call_time = list(),
  min_call_interval = 0.2,  # 200ms between calls
  
  # Unified fetch function
  fetch_data = function(market, symbol, retries = 3) {
    cat(sprintf("[API] Fetching %s from %s market\n", symbol, market))
    
    for (attempt in 1:retries) {
      tryCatch({
        # Rate limiting
        MarketAPI$enforce_rate_limit(market)
        
        # Route to appropriate API
        data <- if (market == "stock") {
          MarketAPI$fetch_stock(symbol)
        } else if (market == "crypto") {
          MarketAPI$fetch_crypto(symbol)
        } else {
          stop("Unknown market type")
        }
        
        if (!is.null(data)) {
          cat(sprintf("[API] ✓ Success: %s (%d records)\n", symbol, nrow(data)))
          return(data)
        }
      }, error = function(e) {
        cat(sprintf("[API] ✗ Attempt %d failed: %s\n", attempt, e$message))
        if (attempt < retries) {
          Sys.sleep(MarketAPI$retry_delay * attempt)
        }
      })
    }
    
    # Fallback to alternative API
    cat(sprintf("[API] Trying fallback for %s\n", symbol))
    return(MarketAPI$fetch_fallback(market, symbol))
  },
  
  # Stock data fetcher (Yahoo Finance)
  fetch_stock = function(symbol) {
    url <- sprintf("https://query1.finance.yahoo.com/v8/finance/chart/%s?interval=1m&range=1d", symbol)
    
    response <- GET(url, timeout(10))
    
    if (status_code(response) == 200) {
      content <- content(response, "parsed")
      
      if (!is.null(content$chart$result[[1]])) {
        result <- content$chart$result[[1]]
        timestamps <- result$timestamp
        quote <- result$indicators$quote[[1]]
        
        data <- data.frame(
          timestamp = as.POSIXct(timestamps, origin = "1970-01-01", tz = "UTC"),
          symbol = symbol,
          open = unlist(quote$open),
          high = unlist(quote$high),
          low = unlist(quote$low),
          close = unlist(quote$close),
          volume = unlist(quote$volume),
          market = "stock",
          source = "yahoo",
          stringsAsFactors = FALSE
        )
        
        # Remove NA rows
        data <- data[complete.cases(data), ]
        return(data)
      }
    }
    
    return(NULL)
  },
  
  # Crypto data fetcher (Binance)
  fetch_crypto = function(symbol) {
    url <- sprintf("https://api.binance.com/api/v3/klines?symbol=%s&interval=1m&limit=100", symbol)
    
    response <- GET(url, timeout(10))
    
    if (status_code(response) == 200) {
      content <- content(response, "parsed")
      
      data <- do.call(rbind, lapply(content, function(x) {
        data.frame(
          timestamp = as.POSIXct(as.numeric(x[[1]]) / 1000, origin = "1970-01-01", tz = "UTC"),
          symbol = symbol,
          open = as.numeric(x[[2]]),
          high = as.numeric(x[[3]]),
          low = as.numeric(x[[4]]),
          close = as.numeric(x[[5]]),
          volume = as.numeric(x[[6]]),
          market = "crypto",
          source = "binance",
          stringsAsFactors = FALSE
        )
      }))
      
      return(data)
    }
    
    return(NULL)
  },
  
  # Fallback fetcher
  fetch_fallback = function(market, symbol) {
    cat(sprintf("[API] Using simulated fallback for %s\n", symbol))
    
    # Generate simulated data
    n <- 50
    base_price <- if (market == "crypto") 50000 else 150
    
    data <- data.frame(
      timestamp = seq(Sys.time() - n * 60, Sys.time(), by = 60),
      symbol = symbol,
      open = base_price + rnorm(n, 0, base_price * 0.01),
      high = base_price + abs(rnorm(n, 0, base_price * 0.015)),
      low = base_price - abs(rnorm(n, 0, base_price * 0.015)),
      close = base_price + rnorm(n, 0, base_price * 0.01),
      volume = abs(rnorm(n, 1000000, 200000)),
      market = market,
      source = "fallback",
      stringsAsFactors = FALSE
    )
    
    return(data)
  },
  
  # Rate limiting enforcement
  enforce_rate_limit = function(market) {
    key <- paste0(market, "_last_call")
    
    if (!is.null(MarketAPI$last_call_time[[key]])) {
      elapsed <- as.numeric(Sys.time() - MarketAPI$last_call_time[[key]])
      
      if (elapsed < MarketAPI$min_call_interval) {
        Sys.sleep(MarketAPI$min_call_interval - elapsed)
      }
    }
    
    MarketAPI$last_call_time[[key]] <<- Sys.time()
  },
  
  # Batch fetch multiple symbols
  fetch_batch = function(symbols_config) {
    all_data <- list()
    
    for (i in 1:nrow(symbols_config)) {
      market <- symbols_config$market[i]
      symbol <- symbols_config$symbol[i]
      
      data <- MarketAPI$fetch_data(market, symbol)
      
      if (!is.null(data)) {
        all_data[[symbol]] <- data
      }
    }
    
    return(all_data)
  },
  
  # Get API status
  get_status = function() {
    list(
      max_retries = MarketAPI$max_retries,
      retry_delay = MarketAPI$retry_delay,
      min_call_interval = MarketAPI$min_call_interval,
      last_calls = MarketAPI$last_call_time
    )
  }
)

cat("✓ Market Abstraction Layer loaded\n")
