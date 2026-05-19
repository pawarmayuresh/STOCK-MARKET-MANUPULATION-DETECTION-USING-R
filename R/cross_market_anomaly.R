# ============================================
# CROSS-MARKET ANOMALY DETECTION
# Detect manipulation across markets
# ============================================

library(dplyr)

# ============================================
# CROSS-MARKET ANOMALY DETECTOR
# ============================================

CrossMarketAnomalyDetector <- list(
  
  # Detect divergence anomalies
  detect_divergence_anomaly = function(data1, data2, threshold_z = 2.5) {
    cat("[CROSS-ANOMALY] Detecting divergence anomalies\n")
    
    # Calculate returns
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync) || nrow(sync$data1) < 20) {
      return(NULL)
    }
    
    r1 <- diff(log(sync$data1$price))
    r2 <- diff(log(sync$data2$price))
    
    # Calculate return difference
    return_diff <- r1 - r2
    
    # Z-score of difference
    mean_diff <- mean(return_diff, na.rm = TRUE)
    sd_diff <- sd(return_diff, na.rm = TRUE)
    z_scores <- (return_diff - mean_diff) / sd_diff
    
    # Detect anomalies
    anomalies <- which(abs(z_scores) > threshold_z)
    
    if (length(anomalies) > 0) {
      cat(sprintf("[CROSS-ANOMALY] ⚠ Found %d divergence anomalies\n", length(anomalies)))
      
      results <- data.frame(
        timestamp = sync$data1$timestamp[-1][anomalies],
        asset1 = sync$data1$symbol[1],
        asset2 = sync$data2$symbol[1],
        return1 = r1[anomalies] * 100,
        return2 = r2[anomalies] * 100,
        divergence = return_diff[anomalies] * 100,
        z_score = z_scores[anomalies],
        type = ifelse(z_scores[anomalies] > 0, "positive_divergence", "negative_divergence")
      )
      
      return(results)
    }
    
    cat("[CROSS-ANOMALY] ✓ No divergence anomalies\n")
    return(NULL)
  },
  
  # Detect correlation breakdown
  detect_correlation_breakdown = function(data1, data2, window = 50, threshold = 0.3) {
    cat("[CROSS-ANOMALY] Detecting correlation breakdown\n")
    
    # Calculate rolling correlation
    cor_result <- CrossMarketFeatures$calculate_correlation(data1, data2, window)
    
    if (is.null(cor_result)) {
      return(NULL)
    }
    
    # Historical average correlation
    avg_cor <- mean(cor_result$rolling, na.rm = TRUE)
    
    # Detect breakdown (correlation drops significantly)
    breakdowns <- which(abs(cor_result$rolling - avg_cor) > threshold)
    
    if (length(breakdowns) > 0) {
      cat(sprintf("[CROSS-ANOMALY] ⚠ Found %d correlation breakdowns\n", length(breakdowns)))
      
      results <- data.frame(
        timestamp = cor_result$timestamps[breakdowns],
        asset1 = data1$symbol[1],
        asset2 = data2$symbol[1],
        correlation = cor_result$rolling[breakdowns],
        avg_correlation = avg_cor,
        deviation = cor_result$rolling[breakdowns] - avg_cor,
        severity = abs(cor_result$rolling[breakdowns] - avg_cor) / threshold
      )
      
      return(results)
    }
    
    cat("[CROSS-ANOMALY] ✓ No correlation breakdown\n")
    return(NULL)
  },
  
  # Detect contagion (one market affects another)
  detect_contagion = function(data1, data2, shock_threshold = 0.03) {
    cat("[CROSS-ANOMALY] Detecting market contagion\n")
    
    sync <- TimeSynchronizer$synchronize_pair(data1, data2)
    
    if (is.null(sync) || nrow(sync$data1) < 10) {
      return(NULL)
    }
    
    # Calculate returns
    r1 <- diff(log(sync$data1$price))
    r2 <- diff(log(sync$data2$price))
    
    # Detect shocks in market 1
    shocks1 <- which(abs(r1) > shock_threshold)
    
    if (length(shocks1) == 0) {
      cat("[CROSS-ANOMALY] ✓ No shocks detected\n")
      return(NULL)
    }
    
    # Check if market 2 reacts (within next 3 periods)
    contagion_events <- list()
    
    for (shock_idx in shocks1) {
      if (shock_idx + 3 <= length(r2)) {
        # Check next 3 periods
        subsequent_returns <- r2[(shock_idx + 1):min(shock_idx + 3, length(r2))]
        
        # Contagion if subsequent returns are large and same direction
        if (any(abs(subsequent_returns) > shock_threshold * 0.5)) {
          same_direction <- sign(r1[shock_idx]) == sign(subsequent_returns[which.max(abs(subsequent_returns))])
          
          contagion_events[[length(contagion_events) + 1]] <- list(
            timestamp = sync$data1$timestamp[shock_idx + 1],
            source_asset = sync$data1$symbol[1],
            target_asset = sync$data2$symbol[1],
            source_return = r1[shock_idx] * 100,
            target_return = max(abs(subsequent_returns)) * 100,
            same_direction = same_direction,
            lag = which.max(abs(subsequent_returns))
          )
        }
      }
    }
    
    if (length(contagion_events) > 0) {
      cat(sprintf("[CROSS-ANOMALY] ⚠ Found %d contagion events\n", length(contagion_events)))
      return(do.call(rbind, lapply(contagion_events, as.data.frame)))
    }
    
    cat("[CROSS-ANOMALY] ✓ No contagion detected\n")
    return(NULL)
  },
  
  # Detect coordinated manipulation
  detect_coordinated_manipulation = function(data_list, time_window = 300) {
    cat(sprintf("[CROSS-ANOMALY] Detecting coordinated manipulation across %d assets\n", 
                length(data_list)))
    
    # Find simultaneous large moves
    all_events <- list()
    
    for (name in names(data_list)) {
      data <- data_list[[name]]
      
      if (nrow(data) > 1) {
        returns <- diff(log(data$price))
        large_moves <- which(abs(returns) > 0.02)  # 2% threshold
        
        if (length(large_moves) > 0) {
          all_events[[name]] <- data.frame(
            timestamp = data$timestamp[-1][large_moves],
            symbol = name,
            return = returns[large_moves] * 100
          )
        }
      }
    }
    
    if (length(all_events) == 0) {
      cat("[CROSS-ANOMALY] ✓ No large moves detected\n")
      return(NULL)
    }
    
    # Combine all events
    all_events_df <- do.call(rbind, all_events)
    
    # Find clusters of events within time window
    all_events_df <- all_events_df[order(all_events_df$timestamp), ]
    
    clusters <- list()
    i <- 1
    
    while (i <= nrow(all_events_df)) {
      event_time <- all_events_df$timestamp[i]
      
      # Find all events within time window
      window_events <- all_events_df[
        abs(as.numeric(all_events_df$timestamp - event_time)) <= time_window, 
      ]
      
      if (nrow(window_events) >= 2) {
        clusters[[length(clusters) + 1]] <- window_events
        i <- i + nrow(window_events)
      } else {
        i <- i + 1
      }
    }
    
    if (length(clusters) > 0) {
      cat(sprintf("[CROSS-ANOMALY] ⚠ Found %d coordinated events\n", length(clusters)))
      
      # Summarize clusters
      summaries <- lapply(clusters, function(cluster) {
        data.frame(
          timestamp = min(cluster$timestamp),
          n_assets = nrow(cluster),
          assets = paste(cluster$symbol, collapse = ", "),
          avg_return = mean(abs(cluster$return)),
          same_direction = length(unique(sign(cluster$return))) == 1
        )
      })
      
      return(do.call(rbind, summaries))
    }
    
    cat("[CROSS-ANOMALY] ✓ No coordinated manipulation\n")
    return(NULL)
  },
  
  # Detect pump and dump across markets
  detect_pump_dump = function(data, volume_threshold = 3, price_threshold = 0.05) {
    cat("[CROSS-ANOMALY] Detecting pump & dump patterns\n")
    
    if (nrow(data) < 20) {
      return(NULL)
    }
    
    # Calculate returns and volume changes
    returns <- diff(log(data$price))
    vol_changes <- diff(data$volume) / data$volume[-nrow(data)]
    
    # Detect pump (large price increase + volume spike)
    pump_candidates <- which(
      returns > price_threshold & 
      vol_changes > volume_threshold
    )
    
    if (length(pump_candidates) == 0) {
      cat("[CROSS-ANOMALY] ✓ No pump & dump detected\n")
      return(NULL)
    }
    
    # Check for subsequent dump (price drop within next 10 periods)
    pump_dump_events <- list()
    
    for (pump_idx in pump_candidates) {
      if (pump_idx + 10 <= length(returns)) {
        subsequent_returns <- returns[(pump_idx + 1):min(pump_idx + 10, length(returns))]
        
        # Dump if cumulative return is negative
        cum_return <- sum(subsequent_returns)
        
        if (cum_return < -price_threshold) {
          pump_dump_events[[length(pump_dump_events) + 1]] <- list(
            pump_time = data$timestamp[pump_idx + 1],
            dump_time = data$timestamp[pump_idx + which.min(cumsum(subsequent_returns)) + 1],
            symbol = data$symbol[1],
            pump_return = returns[pump_idx] * 100,
            dump_return = cum_return * 100,
            volume_spike = vol_changes[pump_idx] * 100
          )
        }
      }
    }
    
    if (length(pump_dump_events) > 0) {
      cat(sprintf("[CROSS-ANOMALY] ⚠ Found %d pump & dump patterns\n", 
                  length(pump_dump_events)))
      return(do.call(rbind, lapply(pump_dump_events, as.data.frame)))
    }
    
    cat("[CROSS-ANOMALY] ✓ No pump & dump detected\n")
    return(NULL)
  },
  
  # Comprehensive cross-market scan
  scan_all_anomalies = function(data_list) {
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  CROSS-MARKET ANOMALY SCAN                                ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    results <- list()
    
    # Pairwise analysis
    symbols <- names(data_list)
    
    for (i in 1:(length(symbols)-1)) {
      for (j in (i+1):length(symbols)) {
        s1 <- symbols[i]
        s2 <- symbols[j]
        
        cat(sprintf("\n--- Analyzing %s vs %s ---\n", s1, s2))
        
        # Divergence
        div <- CrossMarketAnomalyDetector$detect_divergence_anomaly(
          data_list[[s1]], data_list[[s2]]
        )
        if (!is.null(div)) results[[paste0("divergence_", s1, "_", s2)]] <- div
        
        # Correlation breakdown
        cor_break <- CrossMarketAnomalyDetector$detect_correlation_breakdown(
          data_list[[s1]], data_list[[s2]]
        )
        if (!is.null(cor_break)) results[[paste0("cor_break_", s1, "_", s2)]] <- cor_break
        
        # Contagion
        cont <- CrossMarketAnomalyDetector$detect_contagion(
          data_list[[s1]], data_list[[s2]]
        )
        if (!is.null(cont)) results[[paste0("contagion_", s1, "_", s2)]] <- cont
      }
    }
    
    # Coordinated manipulation
    coord <- CrossMarketAnomalyDetector$detect_coordinated_manipulation(data_list)
    if (!is.null(coord)) results$coordinated <- coord
    
    # Pump & dump for each asset
    for (symbol in symbols) {
      pd <- CrossMarketAnomalyDetector$detect_pump_dump(data_list[[symbol]])
      if (!is.null(pd)) results[[paste0("pump_dump_", symbol)]] <- pd
    }
    
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat(sprintf("║  SCAN COMPLETE: %d anomaly types detected                 ║\n", 
                length(results)))
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    return(results)
  }
)

cat("✓ Cross-Market Anomaly Detection loaded\n")
