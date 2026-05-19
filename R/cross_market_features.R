# ============================================
# CROSS-MARKET FEATURE ENGINE
# Extract relationships between markets
# ============================================

library(dplyr)

# ============================================
# CROSS-MARKET ANALYTICS
# ============================================

CrossMarketFeatures <- list(
  
  # Calculate correlation between two assets
  calculate_correlation = function(data1, data2, window = 20) {
    cat("[CROSS-MARKET] Calculating correlation\n")
    
    if (nrow(data1) < window || nrow(data2) < window) {
      return(NULL)
    }
    
    # Use synchronized data
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync)) {
      return(NULL)
    }
    
    p1 <- sync$data1$price
    p2 <- sync$data2$price
    
    # Overall correlation
    overall_cor <- cor(p1, p2, use = "complete.obs")
    
    # Rolling correlation
    if (length(p1) >= window) {
      rolling_cor <- sapply((window:length(p1)), function(i) {
        cor(p1[(i-window+1):i], p2[(i-window+1):i])
      })
    } else {
      rolling_cor <- overall_cor
    }
    
    cat(sprintf("[CROSS-MARKET] Correlation: %.3f\n", overall_cor))
    
    return(list(
      overall = overall_cor,
      rolling = rolling_cor,
      timestamps = sync$data1$timestamp[window:length(p1)]
    ))
  },
  
  # Detect lead-lag relationships
  detect_lead_lag = function(data1, data2, max_lag = 10) {
    cat("[CROSS-MARKET] Detecting lead-lag relationship\n")
    
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync) || nrow(sync$data1) < max_lag * 2) {
      return(NULL)
    }
    
    # Calculate returns
    r1 <- diff(log(sync$data1$price))
    r2 <- diff(log(sync$data2$price))
    
    # Cross-correlation of returns
    ccf_result <- ccf(r1, r2, lag.max = max_lag, plot = FALSE)
    
    # Find optimal lag
    max_idx <- which.max(abs(ccf_result$acf))
    optimal_lag <- ccf_result$lag[max_idx]
    max_cor <- ccf_result$acf[max_idx]
    
    # Interpret result
    if (optimal_lag > 0) {
      leader <- sync$data1$symbol[1]
      follower <- sync$data2$symbol[1]
      lag_periods <- optimal_lag
    } else {
      leader <- sync$data2$symbol[1]
      follower <- sync$data1$symbol[1]
      lag_periods <- abs(optimal_lag)
    }
    
    cat(sprintf("[CROSS-MARKET] %s leads %s by %d periods (cor=%.3f)\n",
                leader, follower, lag_periods, max_cor))
    
    return(list(
      leader = leader,
      follower = follower,
      lag = lag_periods,
      correlation = max_cor,
      ccf = ccf_result
    ))
  },
  
  # Calculate price spread
  calculate_spread = function(data1, data2, normalize = TRUE) {
    cat("[CROSS-MARKET] Calculating spread\n")
    
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync)) {
      return(NULL)
    }
    
    p1 <- sync$data1$price
    p2 <- sync$data2$price
    
    if (normalize) {
      # Normalize to percentage difference
      spread <- (p1 - p2) / ((p1 + p2) / 2) * 100
    } else {
      # Absolute difference
      spread <- p1 - p2
    }
    
    spread_stats <- list(
      mean = mean(spread, na.rm = TRUE),
      sd = sd(spread, na.rm = TRUE),
      min = min(spread, na.rm = TRUE),
      max = max(spread, na.rm = TRUE),
      current = tail(spread, 1),
      z_score = (tail(spread, 1) - mean(spread, na.rm = TRUE)) / sd(spread, na.rm = TRUE)
    )
    
    cat(sprintf("[CROSS-MARKET] Spread: %.2f (z-score: %.2f)\n",
                spread_stats$current, spread_stats$z_score))
    
    return(list(
      spread = spread,
      timestamps = sync$data1$timestamp,
      stats = spread_stats
    ))
  },
  
  # Calculate beta (market sensitivity)
  calculate_beta = function(asset_data, market_data, window = 50) {
    cat("[CROSS-MARKET] Calculating beta\n")
    
    sync <- TimeSynchronizer$synchronize_pair(asset_data, market_data)
    
    if (is.null(sync) || nrow(sync$data1) < window) {
      return(NULL)
    }
    
    # Calculate returns
    asset_returns <- diff(log(sync$data1$price))
    market_returns <- diff(log(sync$data2$price))
    
    # Calculate beta (covariance / variance)
    beta <- cov(asset_returns, market_returns) / var(market_returns)
    
    # Rolling beta
    if (length(asset_returns) >= window) {
      rolling_beta <- sapply((window:length(asset_returns)), function(i) {
        ar <- asset_returns[(i-window+1):i]
        mr <- market_returns[(i-window+1):i]
        cov(ar, mr) / var(mr)
      })
    } else {
      rolling_beta <- beta
    }
    
    cat(sprintf("[CROSS-MARKET] Beta: %.3f\n", beta))
    
    return(list(
      beta = beta,
      rolling_beta = rolling_beta,
      timestamps = sync$data1$timestamp[window:length(asset_returns)]
    ))
  },
  
  # Detect divergence
  detect_divergence = function(data1, data2, threshold = 2) {
    cat("[CROSS-MARKET] Detecting divergence\n")
    
    # Calculate spread
    spread_result <- CrossMarketFeatures$calculate_spread(data1, data2, normalize = TRUE)
    
    if (is.null(spread_result)) {
      return(NULL)
    }
    
    # Check if current spread exceeds threshold
    z_score <- spread_result$stats$z_score
    is_diverged <- abs(z_score) > threshold
    
    if (is_diverged) {
      direction <- if (z_score > 0) "positive" else "negative"
      cat(sprintf("[CROSS-MARKET] ⚠ DIVERGENCE DETECTED: %s (z=%.2f)\n",
                  direction, z_score))
    } else {
      cat("[CROSS-MARKET] ✓ No significant divergence\n")
    }
    
    return(list(
      is_diverged = is_diverged,
      z_score = z_score,
      spread = spread_result$stats$current,
      direction = if (z_score > 0) "positive" else "negative"
    ))
  },
  
  # Calculate correlation matrix for multiple assets
  correlation_matrix = function(data_list) {
    cat(sprintf("[CROSS-MARKET] Building correlation matrix for %d assets\n",
                length(data_list)))
    
    # Resample all to same interval
    resampled <- lapply(data_list, function(d) {
      TimeSynchronizer$resample(d, interval_sec = 60)
    })
    
    # Find common timestamps
    all_times <- Reduce(intersect, lapply(resampled, function(d) d$timestamp))
    
    if (length(all_times) < 10) {
      cat("[CROSS-MARKET] ⚠ Insufficient common timestamps\n")
      return(NULL)
    }
    
    # Create price matrix
    price_matrix <- sapply(names(resampled), function(name) {
      data <- resampled[[name]]
      data$price[match(all_times, data$timestamp)]
    })
    
    # Calculate correlation matrix
    cor_matrix <- cor(price_matrix, use = "pairwise.complete.obs")
    
    cat("[CROSS-MARKET] ✓ Correlation matrix computed\n")
    
    return(list(
      matrix = cor_matrix,
      symbols = names(resampled),
      n_observations = length(all_times)
    ))
  },
  
  # Generate cross-market features for ML
  generate_features = function(data1, data2) {
    features <- list()
    
    # Correlation
    cor_result <- CrossMarketFeatures$calculate_correlation(data1, data2, window = 20)
    if (!is.null(cor_result)) {
      features$correlation = tail(cor_result$rolling, 1)
    }
    
    # Spread
    spread_result <- CrossMarketFeatures$calculate_spread(data1, data2)
    if (!is.null(spread_result)) {
      features$spread = spread_result$stats$current
      features$spread_zscore = spread_result$stats$z_score
    }
    
    # Lead-lag
    leadlag_result <- CrossMarketFeatures$detect_lead_lag(data1, data2, max_lag = 5)
    if (!is.null(leadlag_result)) {
      features$lead_lag = leadlag_result$lag
      features$lead_lag_cor = leadlag_result$correlation
    }
    
    # Beta
    beta_result <- CrossMarketFeatures$calculate_beta(data1, data2, window = 30)
    if (!is.null(beta_result)) {
      features$beta = tail(beta_result$rolling_beta, 1)
    }
    
    return(as.data.frame(features))
  }
)

cat("✓ Cross-Market Feature Engine loaded\n")
