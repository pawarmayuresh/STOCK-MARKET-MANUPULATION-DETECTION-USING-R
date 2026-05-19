# ============================================
# STREAMING FEATURE ENGINE
# Real-time feature computation with sliding windows
# ============================================

library(dplyr)
library(TTR)

# ============================================
# UNIFIED DATA SCHEMA
# ============================================

normalize_data_schema <- function(data, source) {
  # Convert all data to unified schema
  # timestamp | symbol | price | volume | open | high | low | close | market | source
  
  unified <- data.frame(
    timestamp = as.POSIXct(data$timestamp),
    symbol = data$symbol,
    open = data$open,
    high = data$high,
    low = data$low,
    close = data$close,
    price = data$close,  # Use close as primary price
    volume = data$volume,
    market = ifelse(grepl("USDT", data$symbol[1]), "crypto", "stock"),
    source = source,
    stringsAsFactors = FALSE
  )
  
  return(unified)
}

# ============================================
# SLIDING WINDOW BUFFER
# ============================================

SlidingWindowBuffer <- list(
  
  data = NULL,
  max_size = 1000,  # Maximum buffer size
  window_seconds = 3600,  # 1 hour default
  
  init = function(max_size = 1000, window_seconds = 3600) {
    SlidingWindowBuffer$max_size <<- max_size
    SlidingWindowBuffer$window_seconds <<- window_seconds
    SlidingWindowBuffer$data <<- data.frame()
    cat("✓ Sliding window buffer initialized\n")
    cat("  Max size:", max_size, "records\n")
    cat("  Time window:", window_seconds, "seconds\n")
  },
  
  add = function(new_data) {
    if (is.null(SlidingWindowBuffer$data) || nrow(SlidingWindowBuffer$data) == 0) {
      SlidingWindowBuffer$data <<- new_data
    } else {
      SlidingWindowBuffer$data <<- rbind(SlidingWindowBuffer$data, new_data)
    }
    
    # Trim by time window
    cutoff_time <- Sys.time() - SlidingWindowBuffer$window_seconds
    SlidingWindowBuffer$data <<- SlidingWindowBuffer$data[
      SlidingWindowBuffer$data$timestamp >= cutoff_time, 
    ]
    
    # Trim by size
    if (nrow(SlidingWindowBuffer$data) > SlidingWindowBuffer$max_size) {
      start_idx <- nrow(SlidingWindowBuffer$data) - SlidingWindowBuffer$max_size + 1
      SlidingWindowBuffer$data <<- SlidingWindowBuffer$data[start_idx:nrow(SlidingWindowBuffer$data), ]
    }
  },
  
  get = function(symbol = NULL, last_n = NULL) {
    data <- SlidingWindowBuffer$data
    
    if (!is.null(symbol)) {
      data <- data[data$symbol == symbol, ]
    }
    
    if (!is.null(last_n) && nrow(data) > last_n) {
      data <- tail(data, last_n)
    }
    
    return(data)
  },
  
  size = function() {
    return(nrow(SlidingWindowBuffer$data))
  },
  
  clear = function() {
    SlidingWindowBuffer$data <<- data.frame()
  }
)

# ============================================
# REAL-TIME FEATURE COMPUTATION
# ============================================

compute_features_stream <- function(buffer, symbol = NULL) {
  # Get data from buffer
  data <- if (!is.null(symbol)) {
    buffer[buffer$symbol == symbol, ]
  } else {
    buffer
  }
  
  if (nrow(data) < 2) {
    return(NULL)
  }
  
  # Sort by timestamp
  data <- data[order(data$timestamp), ]
  
  # Get latest record
  latest <- tail(data, 1)
  
  # Compute features
  features <- list(
    timestamp = latest$timestamp,
    symbol = latest$symbol,
    price = latest$price,
    volume = latest$volume,
    market = latest$market,
    source = latest$source
  )
  
  # Price-based features
  features <- c(features, compute_price_features_stream(data))
  
  # Volume-based features
  features <- c(features, compute_volume_features_stream(data))
  
  # Technical indicators
  features <- c(features, compute_technical_indicators_stream(data))
  
  # Volatility features
  features <- c(features, compute_volatility_features_stream(data))
  
  # Momentum features
  features <- c(features, compute_momentum_features_stream(data))
  
  # Microstructure signals
  features <- c(features, compute_microstructure_signals_stream(data))
  
  return(as.data.frame(features))
}

# ============================================
# PRICE-BASED FEATURES (STREAMING)
# ============================================

compute_price_features_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Returns
  if (n >= 2) {
    features$return_1 <- (data$price[n] - data$price[n-1]) / data$price[n-1] * 100
  }
  
  if (n >= 5) {
    features$return_5 <- (data$price[n] - data$price[n-4]) / data$price[n-4] * 100
  }
  
  if (n >= 10) {
    features$return_10 <- (data$price[n] - data$price[n-9]) / data$price[n-9] * 100
  }
  
  # Price position in recent range
  if (n >= 20) {
    recent <- tail(data, 20)
    price_min <- min(recent$price)
    price_max <- max(recent$price)
    features$price_position <- (data$price[n] - price_min) / (price_max - price_min + 1e-10)
  }
  
  # Intraday range
  features$intraday_range <- data$high[n] - data$low[n]
  features$intraday_range_pct <- features$intraday_range / data$open[n] * 100
  
  return(features)
}

# ============================================
# VOLUME-BASED FEATURES (STREAMING)
# ============================================

compute_volume_features_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Volume change
  if (n >= 2) {
    features$volume_change <- data$volume[n] - data$volume[n-1]
    features$volume_change_pct <- features$volume_change / (data$volume[n-1] + 1) * 100
  }
  
  # Volume moving averages
  if (n >= 5) {
    features$volume_ma5 <- mean(tail(data$volume, 5))
    features$volume_ratio_ma5 <- data$volume[n] / features$volume_ma5
  }
  
  if (n >= 20) {
    features$volume_ma20 <- mean(tail(data$volume, 20))
    features$volume_ratio_ma20 <- data$volume[n] / features$volume_ma20
    
    # Volume spike detection
    features$volume_spike <- ifelse(features$volume_ratio_ma20 > 2, 1, 0)
  }
  
  # Volume-price correlation
  if (n >= 20) {
    recent <- tail(data, 20)
    features$volume_price_corr <- cor(recent$volume, recent$price)
  }
  
  return(features)
}

# ============================================
# TECHNICAL INDICATORS (STREAMING)
# ============================================

compute_technical_indicators_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Moving averages
  if (n >= 5) {
    features$ma5 <- mean(tail(data$price, 5))
    features$price_vs_ma5 <- (data$price[n] - features$ma5) / features$ma5 * 100
  }
  
  if (n >= 10) {
    features$ma10 <- mean(tail(data$price, 10))
    features$price_vs_ma10 <- (data$price[n] - features$ma10) / features$ma10 * 100
  }
  
  if (n >= 20) {
    features$ma20 <- mean(tail(data$price, 20))
    features$price_vs_ma20 <- (data$price[n] - features$ma20) / features$ma20 * 100
  }
  
  # RSI
  if (n >= 14) {
    rsi_result <- RSI(tail(data$price, 14), n = 14)
    features$rsi_14 <- tail(rsi_result, 1)
  }
  
  # Bollinger Bands
  if (n >= 20) {
    bb <- BBands(tail(data$price, 20), n = 20, sd = 2)
    features$bb_upper <- tail(bb[, "up"], 1)
    features$bb_lower <- tail(bb[, "dn"], 1)
    features$bb_position <- (data$price[n] - features$bb_lower) / (features$bb_upper - features$bb_lower + 1e-10)
  }
  
  return(features)
}

# ============================================
# VOLATILITY FEATURES (STREAMING)
# ============================================

compute_volatility_features_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Calculate returns for volatility
  if (n >= 2) {
    returns <- diff(data$price) / data$price[-n] * 100
    
    # Short-term volatility
    if (n >= 5) {
      features$volatility_5 <- sd(tail(returns, 4))
    }
    
    if (n >= 10) {
      features$volatility_10 <- sd(tail(returns, 9))
    }
    
    if (n >= 20) {
      features$volatility_20 <- sd(tail(returns, 19))
      
      # Volatility clustering (current vol vs average)
      features$volatility_cluster <- features$volatility_5 / (features$volatility_20 + 1e-10)
    }
  }
  
  # Parkinson volatility (high-low based)
  features$parkinson_vol <- sqrt((1 / (4 * log(2))) * log(data$high[n] / data$low[n])^2)
  
  # Volatility spike detection
  if (n >= 20) {
    recent_vol <- sapply(1:min(20, n-1), function(i) {
      idx <- n - i
      sqrt((1 / (4 * log(2))) * log(data$high[idx] / data$low[idx])^2)
    })
    avg_vol <- mean(recent_vol)
    features$volatility_spike <- ifelse(features$parkinson_vol > 2 * avg_vol, 1, 0)
  }
  
  return(features)
}

# ============================================
# MOMENTUM FEATURES (STREAMING)
# ============================================

compute_momentum_features_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Price momentum
  if (n >= 3) {
    features$momentum_3 <- data$price[n] - data$price[n-2]
  }
  
  if (n >= 5) {
    features$momentum_5 <- data$price[n] - data$price[n-4]
  }
  
  if (n >= 10) {
    features$momentum_10 <- data$price[n] - data$price[n-9]
  }
  
  # Rate of change
  if (n >= 5) {
    features$roc_5 <- (data$price[n] - data$price[n-4]) / data$price[n-4] * 100
  }
  
  # Acceleration (momentum of momentum)
  if (n >= 6) {
    mom_current <- data$price[n] - data$price[n-2]
    mom_previous <- data$price[n-3] - data$price[n-5]
    features$momentum_acceleration <- mom_current - mom_previous
  }
  
  # Trend strength
  if (n >= 20) {
    recent <- tail(data, 20)
    # Count consecutive up/down moves
    moves <- sign(diff(recent$price))
    features$trend_strength <- max(rle(moves)$lengths)
  }
  
  return(features)
}

# ============================================
# MICROSTRUCTURE SIGNALS (STREAMING)
# ============================================

compute_microstructure_signals_stream <- function(data) {
  n <- nrow(data)
  
  features <- list()
  
  # Bid-ask spread proxy (high-low)
  features$spread_proxy <- data$high[n] - data$low[n]
  features$spread_pct <- features$spread_proxy / data$price[n] * 100
  
  # Price impact (volume-weighted price change)
  if (n >= 2) {
    price_change <- abs(data$price[n] - data$price[n-1])
    features$price_impact <- price_change / (data$volume[n] + 1)
  }
  
  # Order imbalance proxy
  if (n >= 5) {
    recent <- tail(data, 5)
    up_volume <- sum(recent$volume[recent$close > recent$open])
    down_volume <- sum(recent$volume[recent$close < recent$open])
    features$order_imbalance <- (up_volume - down_volume) / (up_volume + down_volume + 1)
  }
  
  # Liquidity proxy (volume / spread)
  features$liquidity_proxy <- data$volume[n] / (features$spread_proxy + 1e-10)
  
  # Trade intensity
  if (n >= 10) {
    time_diff <- as.numeric(difftime(data$timestamp[n], data$timestamp[n-9], units = "secs"))
    features$trade_intensity <- 10 / (time_diff + 1)  # trades per second
  }
  
  return(features)
}

# ============================================
# ANOMALY SCORE (STREAMING)
# ============================================

compute_anomaly_score_stream <- function(features) {
  score <- 0
  
  # Price anomaly
  if (!is.null(features$price_vs_ma20)) {
    score <- score + abs(features$price_vs_ma20) / 10
  }
  
  # Volume anomaly
  if (!is.null(features$volume_spike)) {
    score <- score + features$volume_spike * 0.3
  }
  
  # Volatility anomaly
  if (!is.null(features$volatility_spike)) {
    score <- score + features$volatility_spike * 0.3
  }
  
  # Momentum anomaly
  if (!is.null(features$return_1)) {
    score <- score + abs(features$return_1) / 20
  }
  
  # Normalize to 0-1
  features$anomaly_score <- min(score, 1.0)
  
  # Risk level
  features$risk_level <- ifelse(features$anomaly_score > 0.7, "HIGH",
                                 ifelse(features$anomaly_score > 0.4, "MEDIUM", "LOW"))
  
  return(features)
}

# ============================================
# STREAMING FEATURE ENGINE
# ============================================

StreamingFeatureEngine <- list(
  
  buffer = NULL,
  active = FALSE,
  callback = NULL,
  
  init = function(max_size = 1000, window_seconds = 3600) {
    SlidingWindowBuffer$init(max_size, window_seconds)
    StreamingFeatureEngine$buffer <<- SlidingWindowBuffer
    cat("✓ Streaming feature engine initialized\n")
  },
  
  process = function(new_data, source = "unknown") {
    # Normalize data schema
    normalized <- normalize_data_schema(new_data, source)
    
    # Add to buffer
    StreamingFeatureEngine$buffer$add(normalized)
    
    # Compute features for each symbol
    symbols <- unique(normalized$symbol)
    results <- list()
    
    for (symbol in symbols) {
      buffer_data <- StreamingFeatureEngine$buffer$get(symbol)
      
      if (nrow(buffer_data) >= 2) {
        features <- compute_features_stream(buffer_data, symbol)
        
        if (!is.null(features)) {
          # Add anomaly score
          features <- compute_anomaly_score_stream(features)
          results[[symbol]] <- features
          
          # Callback if provided
          if (!is.null(StreamingFeatureEngine$callback)) {
            StreamingFeatureEngine$callback(features)
          }
        }
      }
    }
    
    return(results)
  },
  
  start_stream = function(symbols, interval = 60, callback = NULL) {
    cat("\n=== STARTING STREAMING FEATURE ENGINE ===\n")
    cat("Symbols:", paste(symbols, collapse = ", "), "\n")
    cat("Interval:", interval, "seconds\n\n")
    
    StreamingFeatureEngine$active <<- TRUE
    StreamingFeatureEngine$callback <<- callback
    
    source("R/ingestion_engine.R")
    
    while (StreamingFeatureEngine$active) {
      cat("[", format(Sys.time(), "%H:%M:%S"), "] Processing...\n")
      
      for (symbol in symbols) {
        # Determine if stock or crypto
        if (grepl("USDT", symbol)) {
          # Crypto
          data <- fetch_realtime_crypto(symbol)
          if (!is.null(data)) {
            features <- StreamingFeatureEngine$process(data, "binance")
            
            if (length(features) > 0) {
              cat(sprintf("  %s: Price=$%.2f, Anomaly=%.2f (%s)\n",
                          symbol,
                          features[[1]]$price,
                          features[[1]]$anomaly_score,
                          features[[1]]$risk_level))
            }
          }
        } else {
          # Stock
          data <- fetch_realtime_stock(symbol)
          if (!is.null(data)) {
            features <- StreamingFeatureEngine$process(data, "yahoo")
            
            if (length(features) > 0) {
              cat(sprintf("  %s: Price=$%.2f, Anomaly=%.2f (%s)\n",
                          symbol,
                          features[[1]]$price,
                          features[[1]]$anomaly_score,
                          features[[1]]$risk_level))
            }
          }
        }
      }
      
      cat("\n")
      Sys.sleep(interval)
    }
  },
  
  stop_stream = function() {
    StreamingFeatureEngine$active <<- FALSE
    cat("✓ Streaming feature engine stopped\n")
  },
  
  get_buffer_stats = function() {
    cat("\n=== BUFFER STATISTICS ===\n")
    cat("Total records:", StreamingFeatureEngine$buffer$size(), "\n")
    
    if (StreamingFeatureEngine$buffer$size() > 0) {
      data <- StreamingFeatureEngine$buffer$get()
      symbols <- unique(data$symbol)
      
      cat("Symbols in buffer:", length(symbols), "\n")
      for (symbol in symbols) {
        symbol_data <- data[data$symbol == symbol, ]
        cat(sprintf("  • %s: %d records\n", symbol, nrow(symbol_data)))
      }
    }
  }
)
