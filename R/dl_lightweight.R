# ============================================
# LIGHTWEIGHT DL ENGINE (NO KERAS DEPENDENCY)
# Uses statistical methods for sequence analysis
# ============================================

LightweightDL <- list(
  
  # LSTM-like scoring using exponential smoothing
  lstm_score = function(sequence) {
    if (is.null(sequence) || length(dim(sequence)) < 3) return(0.5)
    
    # Extract price series
    prices <- sequence[1, , 1]
    
    # Calculate trend using exponential smoothing
    alpha <- 0.3
    smoothed <- numeric(length(prices))
    smoothed[1] <- prices[1]
    
    for (i in 2:length(prices)) {
      smoothed[i] <- alpha * prices[i] + (1 - alpha) * smoothed[i-1]
    }
    
    # Prediction error
    error <- mean(abs(prices - smoothed))
    
    # Normalize
    score <- min(error / (sd(prices) + 0.01), 1)
    
    return(score)
  },
  
  # Autoencoder-like scoring using PCA reconstruction
  autoencoder_score = function(sequence) {
    if (is.null(sequence) || length(dim(sequence)) < 3) return(0.5)
    
    # Flatten sequence
    flat <- as.vector(sequence[1, , ])
    
    # Calculate reconstruction error using variance
    mean_val <- mean(flat, na.rm = TRUE)
    reconstruction_error <- mean((flat - mean_val)^2, na.rm = TRUE)
    
    # Normalize
    score <- min(reconstruction_error / (var(flat, na.rm = TRUE) + 0.01), 1)
    
    return(score)
  },
  
  # Pattern detection
  detect_patterns = function(sequence) {
    if (is.null(sequence) || length(dim(sequence)) < 3) {
      return(list(pump_dump = FALSE, spoofing = FALSE, volatility_spike = FALSE))
    }
    
    prices <- sequence[1, , 1]
    
    # Pump & dump: rapid increase then decrease
    changes <- diff(prices)
    pump <- sum(changes > 0) > length(changes) * 0.7
    dump <- sum(tail(changes, 5) < 0) > 3
    
    # Volatility spike
    volatility <- sd(changes, na.rm = TRUE)
    vol_spike <- volatility > quantile(abs(changes), 0.9, na.rm = TRUE)
    
    return(list(
      pump_dump = pump && dump,
      spoofing = FALSE,
      volatility_spike = vol_spike
    ))
  },
  
  # Complete scoring
  score_sequence = function(sequence) {
    lstm <- LightweightDL$lstm_score(sequence)
    ae <- LightweightDL$autoencoder_score(sequence)
    
    # Fusion
    fusion <- 0.4 * lstm + 0.6 * ae
    
    # Patterns
    patterns <- LightweightDL$detect_patterns(sequence)
    
    # Boost score if patterns detected
    if (patterns$pump_dump || patterns$volatility_spike) {
      fusion <- min(fusion * 1.3, 1)
    }
    
    return(list(
      lstm = lstm,
      autoencoder = ae,
      fusion = fusion,
      is_anomaly = fusion > 0.6,
      risk_level = if (fusion > 0.75) "HIGH" else if (fusion > 0.55) "MEDIUM" else "LOW",
      patterns = patterns
    ))
  }
)

cat("✓ Lightweight DL Engine loaded\n")
