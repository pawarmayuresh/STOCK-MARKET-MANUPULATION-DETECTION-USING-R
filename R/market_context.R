# ============================================
# MARKET CONTEXT ENGINE
# Understand macro market behavior
# ============================================

library(dplyr)

# ============================================
# MARKET CONTEXT ANALYZER
# ============================================

MarketContext <- list(
  
  # Detect market trend
  detect_trend = function(data, window = 50) {
    if (nrow(data) < window) {
      return(list(trend = "unknown", confidence = 0))
    }
    
    prices <- tail(data$price, window)
    
    # Linear regression
    x <- 1:length(prices)
    model <- lm(prices ~ x)
    slope <- coef(model)[2]
    r_squared <- summary(model)$r.squared
    
    # Determine trend
    trend <- if (slope > 0 && r_squared > 0.5) {
      "uptrend"
    } else if (slope < 0 && r_squared > 0.5) {
      "downtrend"
    } else {
      "sideways"
    }
    
    return(list(
      trend = trend,
      slope = slope,
      confidence = r_squared,
      symbol = data$symbol[1]
    ))
  },
  
  # Calculate volatility regime
  volatility_regime = function(data, window = 50) {
    if (nrow(data) < window) {
      return(list(regime = "unknown"))
    }
    
    returns <- diff(log(tail(data$price, window + 1)))
    volatility <- sd(returns) * sqrt(252)  # Annualized
    
    # Historical volatility percentile
    all_returns <- diff(log(data$price))
    hist_vol <- sapply(window:length(all_returns), function(i) {
      sd(all_returns[(i-window+1):i]) * sqrt(252)
    })
    
    percentile <- mean(hist_vol < volatility)
    
    regime <- if (percentile > 0.8) {
      "high_volatility"
    } else if (percentile < 0.2) {
      "low_volatility"
    } else {
      "normal_volatility"
    }
    
    return(list(
      regime = regime,
      current_vol = volatility,
      percentile = percentile,
      symbol = data$symbol[1]
    ))
  },
  
  # Detect risk-on / risk-off
  risk_sentiment = function(stock_data, crypto_data) {
    # Compare performance
    stock_return <- (tail(stock_data$price, 1) - head(tail(stock_data$price, 20), 1)) / 
                    head(tail(stock_data$price, 20), 1)
    
    crypto_return <- (tail(crypto_data$price, 1) - head(tail(crypto_data$price, 20), 1)) / 
                     head(tail(crypto_data$price, 20), 1)
    
    # Risk-on: both rising
    # Risk-off: both falling
    # Mixed: divergence
    
    sentiment <- if (stock_return > 0 && crypto_return > 0) {
      "risk_on"
    } else if (stock_return < 0 && crypto_return < 0) {
      "risk_off"
    } else {
      "mixed"
    }
    
    return(list(
      sentiment = sentiment,
      stock_return = stock_return * 100,
      crypto_return = crypto_return * 100
    ))
  },
  
  # Market phase detection
  detect_phase = function(data) {
    if (nrow(data) < 100) {
      return("unknown")
    }
    
    # Calculate metrics
    recent_prices <- tail(data$price, 50)
    ma_short <- mean(tail(recent_prices, 10))
    ma_long <- mean(recent_prices)
    
    recent_vol <- sd(diff(log(recent_prices)))
    hist_vol <- sd(diff(log(data$price)))
    
    # Determine phase
    if (ma_short > ma_long * 1.02 && recent_vol < hist_vol) {
      phase <- "accumulation"
    } else if (ma_short > ma_long * 1.02 && recent_vol > hist_vol) {
      phase <- "markup"
    } else if (ma_short < ma_long * 0.98 && recent_vol < hist_vol) {
      phase <- "distribution"
    } else if (ma_short < ma_long * 0.98 && recent_vol > hist_vol) {
      phase <- "markdown"
    } else {
      phase = "consolidation"
    }
    
    return(phase)
  },
  
  # Comprehensive market context
  analyze_context = function(data_list) {
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  MARKET CONTEXT ANALYSIS                                  ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    context <- list()
    
    # Analyze each asset
    for (symbol in names(data_list)) {
      data <- data_list[[symbol]]
      
      cat(sprintf("--- %s ---\n", symbol))
      
      # Trend
      trend <- MarketContext$detect_trend(data)
      cat(sprintf("  Trend: %s (confidence: %.2f)\n", trend$trend, trend$confidence))
      
      # Volatility
      vol <- MarketContext$volatility_regime(data)
      cat(sprintf("  Volatility: %s (%.1f%% annualized)\n", vol$regime, vol$current_vol * 100))
      
      # Phase
      phase <- MarketContext$detect_phase(data)
      cat(sprintf("  Phase: %s\n", phase))
      
      context[[symbol]] <- list(
        trend = trend,
        volatility = vol,
        phase = phase
      )
      
      cat("\n")
    }
    
    # Overall market sentiment
    if (length(data_list) >= 2) {
      symbols <- names(data_list)
      
      # Find stock and crypto
      stock_symbol <- symbols[grepl("^[A-Z]{1,5}$", symbols)][1]
      crypto_symbol <- symbols[grepl("USDT", symbols)][1]
      
      if (!is.na(stock_symbol) && !is.na(crypto_symbol)) {
        sentiment <- MarketContext$risk_sentiment(
          data_list[[stock_symbol]], 
          data_list[[crypto_symbol]]
        )
        
        cat("--- Overall Market Sentiment ---\n")
        cat(sprintf("  Sentiment: %s\n", sentiment$sentiment))
        cat(sprintf("  Stock Return: %+.2f%%\n", sentiment$stock_return))
        cat(sprintf("  Crypto Return: %+.2f%%\n", sentiment$crypto_return))
        
        context$overall_sentiment <- sentiment
      }
    }
    
    cat("\n")
    return(context)
  }
)

# ============================================
# DATA QUALITY & VALIDATION
# ============================================

DataQuality <- list(
  
  # Detect missing data
  detect_missing = function(data) {
    missing_counts <- sapply(data, function(col) sum(is.na(col)))
    missing_pct <- missing_counts / nrow(data) * 100
    
    issues <- missing_pct[missing_pct > 0]
    
    if (length(issues) > 0) {
      cat("[QUALITY] ⚠ Missing data detected:\n")
      for (col in names(issues)) {
        cat(sprintf("  • %s: %.1f%% missing\n", col, issues[col]))
      }
      return(issues)
    }
    
    cat("[QUALITY] ✓ No missing data\n")
    return(NULL)
  },
  
  # Detect outliers
  detect_outliers = function(data, column = "price", threshold = 3) {
    values <- data[[column]]
    
    # Z-score method
    z_scores <- abs((values - mean(values, na.rm = TRUE)) / sd(values, na.rm = TRUE))
    outliers <- which(z_scores > threshold)
    
    if (length(outliers) > 0) {
      cat(sprintf("[QUALITY] ⚠ Found %d outliers in %s\n", length(outliers), column))
      return(outliers)
    }
    
    cat(sprintf("[QUALITY] ✓ No outliers in %s\n", column))
    return(NULL)
  },
  
  # Detect API inconsistencies
  detect_inconsistencies = function(data) {
    issues <- list()
    
    # Check for negative prices
    if (any(data$price < 0, na.rm = TRUE)) {
      issues$negative_prices <- sum(data$price < 0, na.rm = TRUE)
    }
    
    # Check for negative volumes
    if (any(data$volume < 0, na.rm = TRUE)) {
      issues$negative_volumes <- sum(data$volume < 0, na.rm = TRUE)
    }
    
    # Check for duplicate timestamps
    dup_times <- duplicated(data$timestamp)
    if (any(dup_times)) {
      issues$duplicate_timestamps <- sum(dup_times)
    }
    
    # Check for large gaps
    if (nrow(data) > 1) {
      time_diffs <- diff(as.numeric(data$timestamp))
      large_gaps <- sum(time_diffs > 600)  # > 10 minutes
      if (large_gaps > 0) {
        issues$large_time_gaps <- large_gaps
      }
    }
    
    if (length(issues) > 0) {
      cat("[QUALITY] ⚠ Inconsistencies detected:\n")
      for (issue in names(issues)) {
        cat(sprintf("  • %s: %d cases\n", issue, issues[[issue]]))
      }
      return(issues)
    }
    
    cat("[QUALITY] ✓ No inconsistencies\n")
    return(NULL)
  },
  
  # Clean data
  clean_data = function(data) {
    cat("[QUALITY] Cleaning data...\n")
    
    original_rows <- nrow(data)
    
    # Remove rows with negative prices
    data <- data[data$price > 0, ]
    
    # Remove rows with negative volumes
    data <- data[data$volume >= 0, ]
    
    # Remove duplicate timestamps
    data <- data[!duplicated(data$timestamp), ]
    
    # Remove outliers (extreme values)
    z_scores <- abs((data$price - mean(data$price)) / sd(data$price))
    data <- data[z_scores < 5, ]
    
    removed_rows <- original_rows - nrow(data)
    
    if (removed_rows > 0) {
      cat(sprintf("[QUALITY] Removed %d rows (%.1f%%)\n", 
                  removed_rows, removed_rows / original_rows * 100))
    } else {
      cat("[QUALITY] ✓ No cleaning needed\n")
    }
    
    return(data)
  },
  
  # Comprehensive quality check
  quality_check = function(data) {
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  DATA QUALITY CHECK                                       ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat(sprintf("Dataset: %s\n", data$symbol[1]))
    cat(sprintf("Records: %d\n", nrow(data)))
    cat(sprintf("Time Range: %s to %s\n\n", 
                min(data$timestamp), max(data$timestamp)))
    
    # Run checks
    missing <- DataQuality$detect_missing(data)
    outliers <- DataQuality$detect_outliers(data, "price")
    inconsistencies <- DataQuality$detect_inconsistencies(data)
    
    # Overall quality score
    issues_count <- length(missing) + length(outliers) + length(inconsistencies)
    quality_score <- max(0, 1 - issues_count / 10)
    
    cat(sprintf("\n═══════════════════════════════════════════════════════════\n"))
    cat(sprintf("  QUALITY SCORE: %.2f / 1.00\n", quality_score))
    cat(sprintf("═══════════════════════════════════════════════════════════\n\n"))
    
    return(list(
      quality_score = quality_score,
      missing = missing,
      outliers = outliers,
      inconsistencies = inconsistencies
    ))
  }
)

cat("✓ Market Context Engine loaded\n")
cat("✓ Data Quality & Validation loaded\n")
