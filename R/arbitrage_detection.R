# ============================================
# ARBITRAGE DETECTION ENGINE
# Detect price inefficiencies across markets
# ============================================

library(dplyr)

# ============================================
# ARBITRAGE DETECTOR
# ============================================

ArbitrageDetector <- list(
  
  # Configuration
  min_spread_pct = 0.5,  # Minimum spread to flag (0.5%)
  transaction_cost = 0.2,  # Estimated transaction cost (0.2%)
  
  # Detect cross-exchange arbitrage
  detect_cross_exchange = function(data1, data2, threshold_pct = 0.5) {
    cat("[ARBITRAGE] Detecting cross-exchange opportunities\n")
    
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync)) {
      return(NULL)
    }
    
    p1 <- sync$data1$price
    p2 <- sync$data2$price
    
    # Calculate spread percentage
    spread_pct <- abs(p1 - p2) / ((p1 + p2) / 2) * 100
    
    # Identify arbitrage opportunities
    opportunities <- which(spread_pct > threshold_pct)
    
    if (length(opportunities) > 0) {
      cat(sprintf("[ARBITRAGE] ⚡ Found %d opportunities\n", length(opportunities)))
      
      results <- data.frame(
        timestamp = sync$data1$timestamp[opportunities],
        price1 = p1[opportunities],
        price2 = p2[opportunities],
        spread_pct = spread_pct[opportunities],
        profit_potential = spread_pct[opportunities] - ArbitrageDetector$transaction_cost,
        buy_from = ifelse(p1[opportunities] < p2[opportunities], 
                         sync$data1$symbol[1], sync$data2$symbol[1]),
        sell_to = ifelse(p1[opportunities] < p2[opportunities], 
                        sync$data2$symbol[1], sync$data1$symbol[1])
      )
      
      return(results)
    } else {
      cat("[ARBITRAGE] No opportunities found\n")
      return(NULL)
    }
  },
  
  # Detect cross-asset arbitrage (triangular)
  detect_triangular = function(asset_a, asset_b, asset_c) {
    cat("[ARBITRAGE] Detecting triangular arbitrage\n")
    
    # Synchronize all three assets
    sync_ab <- TimeSynchronizer$synchronize_pair(asset_a, asset_b)
    sync_bc <- TimeSynchronizer$synchronize_pair(asset_b, asset_c)
    sync_ca <- TimeSynchronizer$synchronize_pair(asset_c, asset_a)
    
    if (is.null(sync_ab) || is.null(sync_bc) || is.null(sync_ca)) {
      return(NULL)
    }
    
    # Find common timestamps
    common_times <- Reduce(intersect, list(
      sync_ab$data1$timestamp,
      sync_bc$data1$timestamp,
      sync_ca$data1$timestamp
    ))
    
    if (length(common_times) < 2) {
      return(NULL)
    }
    
    # Calculate implied prices
    # A -> B -> C -> A
    pa <- asset_a$price[asset_a$timestamp %in% common_times]
    pb <- asset_b$price[asset_b$timestamp %in% common_times]
    pc <- asset_c$price[asset_c$timestamp %in% common_times]
    
    # Calculate round-trip ratio
    ratio <- (pb / pa) * (pc / pb) * (pa / pc)
    
    # Detect opportunities (ratio significantly different from 1)
    opportunities <- which(abs(ratio - 1) > 0.01)  # 1% threshold
    
    if (length(opportunities) > 0) {
      cat(sprintf("[ARBITRAGE] ⚡ Found %d triangular opportunities\n", 
                  length(opportunities)))
      
      return(data.frame(
        timestamp = common_times[opportunities],
        ratio = ratio[opportunities],
        profit_pct = (ratio[opportunities] - 1) * 100
      ))
    }
    
    return(NULL)
  },
  
  # Real-time spread tracking
  track_spread = function(data1, data2, window = 100) {
    cat("[ARBITRAGE] Tracking spread\n")
    
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync)) {
      return(NULL)
    }
    
    p1 <- sync$data1$price
    p2 <- sync$data2$price
    
    # Calculate spread
    spread <- p1 - p2
    spread_pct <- spread / ((p1 + p2) / 2) * 100
    
    # Rolling statistics
    if (length(spread) >= window) {
      rolling_mean <- sapply((window:length(spread)), function(i) {
        mean(spread[(i-window+1):i])
      })
      
      rolling_sd <- sapply((window:length(spread)), function(i) {
        sd(spread[(i-window+1):i])
      })
      
      # Z-score
      z_score <- (spread[window:length(spread)] - rolling_mean) / rolling_sd
    } else {
      rolling_mean <- mean(spread)
      rolling_sd <- sd(spread)
      z_score <- (spread - rolling_mean) / rolling_sd
    }
    
    return(list(
      timestamps = sync$data1$timestamp,
      spread = spread,
      spread_pct = spread_pct,
      rolling_mean = rolling_mean,
      rolling_sd = rolling_sd,
      z_score = z_score,
      current_spread = tail(spread, 1),
      current_z = tail(z_score, 1)
    ))
  },
  
  # Statistical arbitrage detection
  detect_statistical = function(data1, data2, entry_z = 2, exit_z = 0.5) {
    cat("[ARBITRAGE] Detecting statistical arbitrage\n")
    
    spread_track <- ArbitrageDetector$track_spread(data1, data2, window = 50)
    
    if (is.null(spread_track)) {
      return(NULL)
    }
    
    z_scores <- spread_track$z_score
    
    # Detect entry signals (spread diverges)
    entry_long <- which(z_scores < -entry_z)  # Spread too negative, buy spread
    entry_short <- which(z_scores > entry_z)  # Spread too positive, sell spread
    
    # Detect exit signals (spread converges)
    exit_signals <- which(abs(z_scores) < exit_z)
    
    signals <- data.frame(
      timestamp = spread_track$timestamps,
      z_score = z_scores,
      signal = "hold"
    )
    
    signals$signal[entry_long] <- "entry_long"
    signals$signal[entry_short] <- "entry_short"
    signals$signal[exit_signals] <- "exit"
    
    # Count opportunities
    n_opportunities <- sum(signals$signal %in% c("entry_long", "entry_short"))
    
    if (n_opportunities > 0) {
      cat(sprintf("[ARBITRAGE] ⚡ Found %d statistical arbitrage signals\n", 
                  n_opportunities))
    }
    
    return(signals)
  },
  
  # Calculate arbitrage profitability
  calculate_profitability = function(spread_pct, volume, transaction_cost_pct = 0.2) {
    # Net profit after transaction costs
    net_spread = spread_pct - transaction_cost_pct
    
    # Only profitable if net spread is positive
    is_profitable = net_spread > 0
    
    # Estimated profit (assuming $10,000 trade)
    trade_size = 10000
    profit = trade_size * (net_spread / 100)
    
    return(list(
      is_profitable = is_profitable,
      net_spread_pct = net_spread,
      estimated_profit = profit,
      roi_pct = net_spread
    ))
  },
  
  # Monitor arbitrage opportunities in real-time
  monitor_realtime = function(data_list, threshold_pct = 0.5) {
    cat(sprintf("[ARBITRAGE] Monitoring %d assets\n", length(data_list)))
    
    opportunities <- list()
    
    # Check all pairs
    symbols <- names(data_list)
    
    for (i in 1:(length(symbols)-1)) {
      for (j in (i+1):length(symbols)) {
        s1 <- symbols[i]
        s2 <- symbols[j]
        
        arb <- ArbitrageDetector$detect_cross_exchange(
          data_list[[s1]], 
          data_list[[s2]], 
          threshold_pct
        )
        
        if (!is.null(arb) && nrow(arb) > 0) {
          arb$pair <- paste(s1, s2, sep = " / ")
          opportunities[[paste(s1, s2, sep = "_")]] <- arb
        }
      }
    }
    
    if (length(opportunities) > 0) {
      all_opps <- do.call(rbind, opportunities)
      cat(sprintf("[ARBITRAGE] ⚡ Total opportunities: %d\n", nrow(all_opps)))
      return(all_opps)
    } else {
      cat("[ARBITRAGE] No opportunities found\n")
      return(NULL)
    }
  },
  
  # Get arbitrage summary
  get_summary = function(opportunities) {
    if (is.null(opportunities) || nrow(opportunities) == 0) {
      return(list(
        total_opportunities = 0,
        avg_spread = 0,
        max_spread = 0,
        profitable_count = 0
      ))
    }
    
    list(
      total_opportunities = nrow(opportunities),
      avg_spread = mean(opportunities$spread_pct),
      max_spread = max(opportunities$spread_pct),
      min_spread = min(opportunities$spread_pct),
      profitable_count = sum(opportunities$profit_potential > 0),
      avg_profit_potential = mean(opportunities$profit_potential[opportunities$profit_potential > 0])
    )
  }
)

cat("✓ Arbitrage Detection Engine loaded\n")
