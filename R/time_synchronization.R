# ============================================
# TIME SYNCHRONIZATION ENGINE
# Align multi-market data to common timeline
# ============================================

library(dplyr)
library(zoo)

# ============================================
# TIME ALIGNMENT SYSTEM
# ============================================

TimeSynchronizer <- list(
  
  # Resample data to fixed intervals
  resample = function(data, interval_sec = 60, method = "last") {
    cat(sprintf("[TIME-SYNC] Resampling to %d-second intervals\n", interval_sec))
    
    if (nrow(data) == 0) {
      return(data)
    }
    
    # Create time buckets
    data$time_bucket <- floor(as.numeric(data$timestamp) / interval_sec) * interval_sec
    data$time_bucket <- as.POSIXct(data$time_bucket, origin = "1970-01-01", tz = "UTC")
    
    # Aggregate by symbol and time bucket
    resampled <- data %>%
      group_by(symbol, market, time_bucket) %>%
      summarise(
        timestamp = max(timestamp),
        open = first(open),
        high = max(high, na.rm = TRUE),
        low = min(low, na.rm = TRUE),
        close = last(close),
        price = last(price),
        volume = sum(volume, na.rm = TRUE),
        source = first(source),
        latency = mean(latency, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      select(-time_bucket) %>%
      as.data.frame()
    
    cat(sprintf("[TIME-SYNC] %d → %d records\n", nrow(data), nrow(resampled)))
    
    return(resampled)
  },
  
  # Align multiple datasets to common timeline
  align_datasets = function(data_list, interval_sec = 60) {
    cat(sprintf("[TIME-SYNC] Aligning %d datasets\n", length(data_list)))
    
    # Resample each dataset
    resampled_list <- lapply(data_list, function(data) {
      TimeSynchronizer$resample(data, interval_sec)
    })
    
    # Find common time range
    all_times <- do.call(c, lapply(resampled_list, function(d) d$timestamp))
    time_range <- range(all_times)
    
    # Create common timeline
    common_timeline <- seq(time_range[1], time_range[2], by = interval_sec)
    
    cat(sprintf("[TIME-SYNC] Common timeline: %d intervals\n", length(common_timeline)))
    
    # Align each dataset to common timeline
    aligned_list <- lapply(names(resampled_list), function(name) {
      data <- resampled_list[[name]]
      TimeSynchronizer$fill_missing_intervals(data, common_timeline)
    })
    
    names(aligned_list) <- names(resampled_list)
    
    return(aligned_list)
  },
  
  # Fill missing time intervals
  fill_missing_intervals = function(data, timeline, method = "locf") {
    if (nrow(data) == 0) {
      return(data)
    }
    
    symbol <- unique(data$symbol)[1]
    market <- unique(data$market)[1]
    
    # Create full timeline dataframe
    full_data <- data.frame(
      timestamp = timeline,
      symbol = symbol,
      market = market
    )
    
    # Merge with actual data
    merged <- merge(full_data, data, by = c("timestamp", "symbol", "market"), 
                   all.x = TRUE)
    
    # Fill missing values
    if (method == "locf") {
      # Last observation carried forward
      merged$price <- na.locf(merged$price, na.rm = FALSE)
      merged$close <- na.locf(merged$close, na.rm = FALSE)
      merged$volume[is.na(merged$volume)] <- 0
    } else if (method == "interpolate") {
      # Linear interpolation
      merged$price <- na.approx(merged$price, na.rm = FALSE)
      merged$close <- na.approx(merged$close, na.rm = FALSE)
    }
    
    return(merged)
  },
  
  # Synchronize two datasets for comparison
  synchronize_pair = function(data1, data2, interval_sec = 60) {
    cat("[TIME-SYNC] Synchronizing pair\n")
    
    # Resample both
    r1 <- TimeSynchronizer$resample(data1, interval_sec)
    r2 <- TimeSynchronizer$resample(data2, interval_sec)
    
    # Find common timestamps
    common_times <- intersect(r1$timestamp, r2$timestamp)
    
    if (length(common_times) == 0) {
      cat("[TIME-SYNC] ⚠ No common timestamps found\n")
      return(NULL)
    }
    
    # Filter to common times
    sync1 <- r1[r1$timestamp %in% common_times, ]
    sync2 <- r2[r2$timestamp %in% common_times, ]
    
    # Sort by timestamp
    sync1 <- sync1[order(sync1$timestamp), ]
    sync2 <- sync2[order(sync2$timestamp), ]
    
    cat(sprintf("[TIME-SYNC] ✓ Synchronized: %d common intervals\n", 
                length(common_times)))
    
    return(list(
      data1 = sync1,
      data2 = sync2,
      common_times = common_times
    ))
  },
  
  # Calculate time lag between datasets
  calculate_lag = function(data1, data2, max_lag = 10) {
    if (nrow(data1) < max_lag || nrow(data2) < max_lag) {
      return(NULL)
    }
    
    # Use price series
    p1 <- data1$price
    p2 <- data2$price
    
    # Calculate cross-correlation
    ccf_result <- ccf(p1, p2, lag.max = max_lag, plot = FALSE)
    
    # Find lag with maximum correlation
    max_cor_idx <- which.max(abs(ccf_result$acf))
    optimal_lag <- ccf_result$lag[max_cor_idx]
    max_correlation <- ccf_result$acf[max_cor_idx]
    
    cat(sprintf("[TIME-SYNC] Optimal lag: %d intervals (cor=%.3f)\n", 
                optimal_lag, max_correlation))
    
    return(list(
      lag = optimal_lag,
      correlation = max_correlation,
      ccf = ccf_result
    ))
  },
  
  # Handle missing ticks
  handle_missing_ticks = function(data, max_gap_sec = 300) {
    if (nrow(data) < 2) {
      return(data)
    }
    
    # Calculate time gaps
    data <- data[order(data$timestamp), ]
    gaps <- diff(as.numeric(data$timestamp))
    
    # Find large gaps
    large_gaps <- which(gaps > max_gap_sec)
    
    if (length(large_gaps) > 0) {
      cat(sprintf("[TIME-SYNC] Found %d large gaps (>%ds)\n", 
                  length(large_gaps), max_gap_sec))
      
      # Insert interpolated points
      for (gap_idx in large_gaps) {
        # Calculate number of points to insert
        gap_size <- gaps[gap_idx]
        n_points <- floor(gap_size / 60)  # One point per minute
        
        if (n_points > 0 && n_points < 100) {
          # Create interpolated timestamps
          start_time <- data$timestamp[gap_idx]
          end_time <- data$timestamp[gap_idx + 1]
          new_times <- seq(start_time, end_time, length.out = n_points + 2)[2:(n_points + 1)]
          
          # Interpolate prices
          start_price <- data$price[gap_idx]
          end_price <- data$price[gap_idx + 1]
          new_prices <- seq(start_price, end_price, length.out = n_points + 2)[2:(n_points + 1)]
          
          # Create new rows
          new_rows <- data.frame(
            timestamp = new_times,
            symbol = data$symbol[gap_idx],
            price = new_prices,
            volume = 0,
            market = data$market[gap_idx],
            source = "interpolated",
            stringsAsFactors = FALSE
          )
          
          # Add to data
          data <- rbind(data, new_rows)
        }
      }
      
      # Re-sort
      data <- data[order(data$timestamp), ]
      rownames(data) <- NULL
    }
    
    return(data)
  },
  
  # Get synchronization statistics
  get_sync_stats = function(data_list) {
    stats <- lapply(names(data_list), function(name) {
      data <- data_list[[name]]
      
      if (nrow(data) > 1) {
        time_diffs <- diff(as.numeric(data$timestamp))
        
        list(
          symbol = name,
          n_records = nrow(data),
          time_range = difftime(max(data$timestamp), min(data$timestamp), units = "mins"),
          avg_interval = mean(time_diffs),
          min_interval = min(time_diffs),
          max_interval = max(time_diffs),
          missing_ticks = sum(time_diffs > 120)  # Gaps > 2 minutes
        )
      } else {
        NULL
      }
    })
    
    do.call(rbind, Filter(Negate(is.null), stats))
  }
)

cat("✓ Time Synchronization Engine loaded\n")
