# ============================================
# SYNTHETIC DATA GENERATOR ENGINE
# Generates realistic market data with manipulation patterns
# ============================================

library(data.table)

SyntheticDataGenerator <- list(
  
  # Generate base synthetic market data
  generate_base_data = function(n = 1000, symbol = "SYNTHETIC", start_price = 1000) {
    
    cat(sprintf("Generating %d records for %s...\n", n, symbol))
    
    # Generate timestamps (1 minute intervals)
    start_time <- as.POSIXct("2026-01-01 09:00:00")
    timestamps <- start_time + (0:(n-1)) * 60
    
    # Generate realistic price movements (random walk with drift)
    returns <- rnorm(n, mean = 0.0001, sd = 0.002)  # ~0.2% volatility
    prices <- start_price * cumprod(1 + returns)
    
    # Generate OHLC data
    high_offset <- abs(rnorm(n, 0, 0.005))
    low_offset <- abs(rnorm(n, 0, 0.005))
    
    open_prices <- c(start_price, prices[-n])
    close_prices <- prices
    high_prices <- pmax(open_prices, close_prices) * (1 + high_offset)
    low_prices <- pmin(open_prices, close_prices) * (1 - low_offset)
    
    # Generate volume (log-normal distribution)
    base_volume <- 100000
    volumes <- round(rlnorm(n, log(base_volume), 0.5))
    
    # Generate number of trades (correlated with volume)
    trades <- round(volumes / 50 + rnorm(n, 0, 100))
    trades <- pmax(trades, 10)  # Minimum 10 trades
    
    # Calculate turnover
    turnover <- volumes * close_prices
    
    # Deliverable quantity (70-90% of volume)
    deliverable <- round(volumes * runif(n, 0.7, 0.9))
    
    # WAP (weighted average price)
    wap <- (open_prices + high_prices + low_prices + close_prices) / 4
    
    # Spread
    spread <- high_prices - low_prices
    
    # Create data frame matching your schema
    data <- data.table(
      Date = as.Date(timestamps),
      timestamp = timestamps,
      symbol = symbol,
      `Open Price` = round(open_prices, 2),
      `High Price` = round(high_prices, 2),
      `Low Price` = round(low_prices, 2),
      `Close Price` = round(close_prices, 2),
      WAP = round(wap, 2),
      `No.of Shares` = volumes,
      `No. of Trades` = trades,
      `Total Turnover (Rs.)` = round(turnover, 2),
      `Deliverable Quantity` = deliverable,
      `Spread H-L` = round(spread, 2),
      `Spread C-O` = round(close_prices - open_prices, 2)
    )
    
    cat(sprintf("✓ Generated %d records\n", nrow(data)))
    
    return(data)
  },
  
  # Inject PUMP & DUMP pattern
  inject_pump_and_dump = function(data, start_idx = NULL, duration = 20) {
    
    if (is.null(start_idx)) {
      start_idx <- sample(100:(nrow(data)-duration-50), 1)
    }
    
    cat(sprintf("Injecting PUMP & DUMP at index %d (duration: %d)\n", start_idx, duration))
    
    # Pump phase (rapid price increase)
    pump_duration <- round(duration * 0.6)
    pump_indices <- start_idx:(start_idx + pump_duration - 1)
    
    for (i in seq_along(pump_indices)) {
      idx <- pump_indices[i]
      multiplier <- 1 + (i / pump_duration) * 0.3  # Up to 30% increase
      
      data$`Close Price`[idx] <- data$`Close Price`[idx] * multiplier
      data$`High Price`[idx] <- data$`High Price`[idx] * multiplier
      data$`Open Price`[idx] <- data$`Open Price`[idx] * (multiplier - 0.05)
      data$`Low Price`[idx] <- data$`Low Price`[idx] * (multiplier - 0.08)
      
      # Increase volume during pump
      data$`No.of Shares`[idx] <- data$`No.of Shares`[idx] * (2 + i/pump_duration)
      data$`No. of Trades`[idx] <- data$`No. of Trades`[idx] * (2 + i/pump_duration)
    }
    
    # Dump phase (rapid price decrease)
    dump_duration <- duration - pump_duration
    dump_indices <- (start_idx + pump_duration):(start_idx + duration - 1)
    
    peak_price <- data$`Close Price`[start_idx + pump_duration - 1]
    
    for (i in seq_along(dump_indices)) {
      idx <- dump_indices[i]
      drop_factor <- 1 - (i / dump_duration) * 0.25  # Drop 25%
      
      data$`Close Price`[idx] <- peak_price * drop_factor
      data$`High Price`[idx] <- peak_price * (drop_factor + 0.05)
      data$`Low Price`[idx] <- peak_price * (drop_factor - 0.05)
      data$`Open Price`[idx] <- peak_price * (drop_factor + 0.02)
      
      # High volume during dump
      data$`No.of Shares`[idx] <- data$`No.of Shares`[idx] * (3 - i/dump_duration)
      data$`No. of Trades`[idx] <- data$`No. of Trades`[idx] * (3 - i/dump_duration)
    }
    
    # Recalculate derived fields
    for (idx in start_idx:(start_idx + duration - 1)) {
      data$WAP[idx] <- (data$`Open Price`[idx] + data$`High Price`[idx] + 
                        data$`Low Price`[idx] + data$`Close Price`[idx]) / 4
      data$`Total Turnover (Rs.)`[idx] <- data$`No.of Shares`[idx] * data$`Close Price`[idx]
      data$`Spread H-L`[idx] <- data$`High Price`[idx] - data$`Low Price`[idx]
      data$`Spread C-O`[idx] <- data$`Close Price`[idx] - data$`Open Price`[idx]
    }
    
    cat(sprintf("✓ PUMP & DUMP injected (indices %d-%d)\n", start_idx, start_idx + duration - 1))
    
    return(data)
  },
  
  # Inject SUDDEN SPIKE pattern
  inject_sudden_spike = function(data, start_idx = NULL, magnitude = 0.15) {
    
    if (is.null(start_idx)) {
      start_idx <- sample(100:(nrow(data)-100), 1)
    }
    
    cat(sprintf("Injecting SUDDEN SPIKE at index %d (magnitude: %.1f%%)\n", start_idx, magnitude*100))
    
    # Sudden spike (1-3 candles)
    spike_duration <- sample(1:3, 1)
    
    for (i in 1:spike_duration) {
      idx <- start_idx + i - 1
      
      spike_mult <- 1 + magnitude * (spike_duration - i + 1) / spike_duration
      
      data$`High Price`[idx] <- data$`High Price`[idx] * spike_mult
      data$`Close Price`[idx] <- data$`Close Price`[idx] * (spike_mult - 0.05)
      data$`Low Price`[idx] <- data$`Low Price`[idx] * 0.98
      
      # Extreme volume spike
      data$`No.of Shares`[idx] <- data$`No.of Shares`[idx] * 5
      data$`No. of Trades`[idx] <- data$`No. of Trades`[idx] * 4
      
      # Recalculate
      data$WAP[idx] <- (data$`Open Price`[idx] + data$`High Price`[idx] + 
                        data$`Low Price`[idx] + data$`Close Price`[idx]) / 4
      data$`Total Turnover (Rs.)`[idx] <- data$`No.of Shares`[idx] * data$`Close Price`[idx]
      data$`Spread H-L`[idx] <- data$`High Price`[idx] - data$`Low Price`[idx]
    }
    
    cat(sprintf("✓ SUDDEN SPIKE injected (indices %d-%d)\n", start_idx, start_idx + spike_duration - 1))
    
    return(data)
  },
  
  # Inject VOLUME ANOMALY pattern
  inject_volume_anomaly = function(data, start_idx = NULL, duration = 10) {
    
    if (is.null(start_idx)) {
      start_idx <- sample(100:(nrow(data)-duration-50), 1)
    }
    
    cat(sprintf("Injecting VOLUME ANOMALY at index %d (duration: %d)\n", start_idx, duration))
    
    for (i in 1:duration) {
      idx <- start_idx + i - 1
      
      # Extreme volume without price change
      volume_mult <- 5 + rnorm(1, 0, 1)
      data$`No.of Shares`[idx] <- data$`No.of Shares`[idx] * volume_mult
      data$`No. of Trades`[idx] <- data$`No. of Trades`[idx] * (volume_mult * 0.8)
      data$`Total Turnover (Rs.)`[idx] <- data$`No.of Shares`[idx] * data$`Close Price`[idx]
    }
    
    cat(sprintf("✓ VOLUME ANOMALY injected (indices %d-%d)\n", start_idx, start_idx + duration - 1))
    
    return(data)
  },
  
  # Inject SPOOFING pattern (fake orders)
  inject_spoofing = function(data, start_idx = NULL, duration = 15) {
    
    if (is.null(start_idx)) {
      start_idx <- sample(100:(nrow(data)-duration-50), 1)
    }
    
    cat(sprintf("Injecting SPOOFING at index %d (duration: %d)\n", start_idx, duration))
    
    for (i in 1:duration) {
      idx <- start_idx + i - 1
      
      # High number of trades but low volume (fake orders)
      data$`No. of Trades`[idx] <- data$`No. of Trades`[idx] * 3
      data$`No.of Shares`[idx] <- data$`No.of Shares`[idx] * 0.5
      
      # Wide spread
      data$`Spread H-L`[idx] <- data$`Spread H-L`[idx] * 2
      data$`High Price`[idx] <- data$`Close Price`[idx] + data$`Spread H-L`[idx] * 0.6
      data$`Low Price`[idx] <- data$`Close Price`[idx] - data$`Spread H-L`[idx] * 0.4
      
      data$WAP[idx] <- (data$`Open Price`[idx] + data$`High Price`[idx] + 
                        data$`Low Price`[idx] + data$`Close Price`[idx]) / 4
    }
    
    cat(sprintf("✓ SPOOFING injected (indices %d-%d)\n", start_idx, start_idx + duration - 1))
    
    return(data)
  },
  
  # Generate complete dataset with all patterns
  generate_complete_dataset = function(n = 2000, symbol = "SYNTHETIC", 
                                       n_pump_dump = 3, n_spikes = 5, 
                                       n_volume = 4, n_spoofing = 3) {
    
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  SYNTHETIC DATA GENERATOR - MANIPULATION PATTERNS          ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    # Generate base data
    data <- SyntheticDataGenerator$generate_base_data(n, symbol)
    
    cat("\nInjecting manipulation patterns...\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    # Inject pump & dump patterns
    for (i in 1:n_pump_dump) {
      data <- SyntheticDataGenerator$inject_pump_and_dump(data)
    }
    
    # Inject sudden spikes
    for (i in 1:n_spikes) {
      data <- SyntheticDataGenerator$inject_sudden_spike(data)
    }
    
    # Inject volume anomalies
    for (i in 1:n_volume) {
      data <- SyntheticDataGenerator$inject_volume_anomaly(data)
    }
    
    # Inject spoofing
    for (i in 1:n_spoofing) {
      data <- SyntheticDataGenerator$inject_spoofing(data)
    }
    
    # Add Return column
    data$Return <- c(0, diff(data$`Close Price`) / data$`Close Price`[-nrow(data)])
    
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  GENERATION COMPLETE                                       ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat("Summary:\n")
    cat(sprintf("  Total records: %d\n", nrow(data)))
    cat(sprintf("  Symbol: %s\n", symbol))
    cat(sprintf("  Date range: %s to %s\n", min(data$Date), max(data$Date)))
    cat(sprintf("  Price range: %.2f to %.2f\n", min(data$`Close Price`), max(data$`Close Price`)))
    cat(sprintf("  Manipulation patterns: %d\n", n_pump_dump + n_spikes + n_volume + n_spoofing))
    cat("\n")
    
    return(data)
  }
)

cat("✓ Synthetic Data Generator module loaded\n")
