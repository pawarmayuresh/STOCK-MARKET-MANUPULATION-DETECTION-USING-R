# ============================================
# KAFKA CONSUMER - R Implementation
# Consumes market data from Kafka topics
# ============================================

library(jsonlite)

# ============================================
# KAFKA CONSUMER WRAPPER
# ============================================

KafkaConsumer <- list(
  
  process = NULL,
  buffer = list(),
  
  # Initialize consumer
  init = function(topics, group_id = "r-consumer-group") {
    cat("\n=== KAFKA CONSUMER INITIALIZATION ===\n")
    cat("Topics:", paste(topics, collapse = ", "), "\n")
    cat("Group ID:", group_id, "\n")
    cat("Bootstrap server: localhost:9092\n\n")
    
    KafkaConsumer$topics <<- topics
    KafkaConsumer$group_id <<- group_id
    
    cat("✓ Consumer initialized\n")
  },
  
  # Consume messages using Python bridge
  consume_batch = function(topic, max_messages = 10, timeout = 5) {
    
    # Use Python bridge for reliable consumption
    cmd <- sprintf("python3 kafka_consumer_bridge.py %s %d", topic, max_messages)
    
    # Execute and capture output
    output <- tryCatch({
      system(cmd, intern = TRUE)
    }, error = function(e) {
      character(0)
    })
    
    if (length(output) == 0) {
      return(list())
    }
    
    # Parse JSON messages
    messages <- list()
    for (line in output) {
      if (nchar(line) > 0 && !grepl("^ERROR:", line)) {
        msg <- tryCatch({
          fromJSON(line)
        }, error = function(e) {
          NULL
        })
        
        if (!is.null(msg)) {
          messages[[length(messages) + 1]] <- msg
        }
      }
    }
    
    return(messages)
  },
  
  # Consume with offset management
  consume_latest = function(topic, count = 1) {
    
    cmd <- sprintf("python3 kafka_consumer_bridge.py %s %d", topic, count)
    
    output <- tryCatch({
      system(cmd, intern = TRUE)
    }, error = function(e) {
      character(0)
    })
    
    if (length(output) == 0) {
      return(list())
    }
    
    messages <- list()
    for (line in output) {
      if (nchar(line) > 0 && !grepl("^ERROR:", line)) {
        msg <- tryCatch({
          fromJSON(line)
        }, error = function(e) {
          NULL
        })
        
        if (!is.null(msg)) {
          messages[[length(messages) + 1]] <- msg
        }
      }
    }
    
    return(messages)
  },
  
  # Poll for new messages
  poll = function(topics, timeout = 2) {
    all_messages <- list()
    
    for (topic in topics) {
      messages <- KafkaConsumer$consume_latest(topic, count = 100)
      
      if (length(messages) > 0) {
        for (msg in messages) {
          msg$topic <- topic
          all_messages[[length(all_messages) + 1]] <- msg
        }
      }
    }
    
    return(all_messages)
  },
  
  # Convert message to data frame
  message_to_df = function(message) {
    df <- as.data.frame(message, stringsAsFactors = FALSE)
    
    # Ensure timestamp is POSIXct
    if ("timestamp" %in% names(df)) {
      df$timestamp <- as.POSIXct(df$timestamp, format = "%Y-%m-%dT%H:%M:%OS")
    }
    
    return(df)
  },
  
  # Get consumer stats
  get_stats = function() {
    stats <- list(
      buffer_size = length(KafkaConsumer$buffer),
      topics = KafkaConsumer$topics,
      group_id = KafkaConsumer$group_id
    )
    
    return(stats)
  }
)

# ============================================
# KAFKA STREAM PROCESSOR
# ============================================

KafkaStreamProcessor <- list(
  
  consumer = NULL,
  feature_engine = NULL,
  detection_engine = NULL,
  message_count = 0,
  anomaly_count = 0,
  
  # Initialize processor
  init = function(topics, feature_engine, detection_engine) {
    cat("\n=== KAFKA STREAM PROCESSOR ===\n")
    
    KafkaStreamProcessor$consumer <<- KafkaConsumer
    KafkaStreamProcessor$consumer$init(topics)
    
    KafkaStreamProcessor$feature_engine <<- feature_engine
    KafkaStreamProcessor$detection_engine <<- detection_engine
    
    cat("✓ Stream processor initialized\n\n")
  },
  
  # Process single message
  process_message = function(message) {
    
    # Transform Kafka message to feature engine format
    data <- tryCatch({
      data.frame(
        timestamp = as.POSIXct(message$timestamp, format = "%Y-%m-%dT%H:%M:%OS"),
        symbol = as.character(message$symbol),
        price = as.numeric(message$price),
        volume = as.numeric(message$volume),
        open = as.numeric(message$open),
        high = as.numeric(message$day_high),
        low = as.numeric(message$day_low),
        close = as.numeric(message$price),
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      return(NULL)
    })
    
    if (is.null(data)) {
      return(NULL)
    }
    
    # Extract source
    source <- if (!is.null(message$source)) message$source else "unknown"
    
    # Compute features (with error handling for insufficient data)
    features <- tryCatch({
      KafkaStreamProcessor$feature_engine$process(data, source)
    }, error = function(e) {
      # Silently skip if not enough data yet
      return(list())
    }, warning = function(w) {
      # Suppress warnings about insufficient data
      suppressWarnings(KafkaStreamProcessor$feature_engine$process(data, source))
    })
    
    if (length(features) == 0 || is.null(features[[1]])) {
      return(NULL)
    }
    
    # Detect anomalies
    detection <- tryCatch({
      KafkaStreamProcessor$detection_engine$detect(features[[1]])
    }, error = function(e) {
      return(NULL)
    })
    
    KafkaStreamProcessor$message_count <<- KafkaStreamProcessor$message_count + 1
    
    if (!is.null(detection) && detection$is_anomaly) {
      KafkaStreamProcessor$anomaly_count <<- KafkaStreamProcessor$anomaly_count + 1
    }
    
    return(detection)
  },
  
  # Process batch of messages
  process_batch = function(messages) {
    results <- list()
    
    for (message in messages) {
      result <- KafkaStreamProcessor$process_message(message)
      if (!is.null(result)) {
        results[[length(results) + 1]] <- result
      }
    }
    
    return(results)
  },
  
  # Main processing loop
  run = function(topics, duration = 60, poll_interval = 2) {
    cat("╔════════════════════════════════════════════════════════════╗\n")
    cat("║  KAFKA STREAM PROCESSING - RUNNING                         ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat("Configuration:\n")
    cat("  Topics:", paste(topics, collapse = ", "), "\n")
    cat("  Duration:", duration, "seconds\n")
    cat("  Poll interval:", poll_interval, "seconds\n\n")
    
    start_time <- Sys.time()
    iteration <- 0
    
    while (as.numeric(difftime(Sys.time(), start_time, units = "secs")) < duration) {
      iteration <- iteration + 1
      
      cat(sprintf("[ %s ] Iteration %d\n", format(Sys.time(), "%H:%M:%S"), iteration))
      cat("─────────────────────────────────────────────────────────────\n")
      
      # Poll for messages
      messages <- KafkaStreamProcessor$consumer$poll(topics, timeout = poll_interval)
      
      if (length(messages) > 0) {
        cat(sprintf("  Received %d messages\n", length(messages)))
        
        # Process messages
        results <- KafkaStreamProcessor$process_batch(messages)
        
        # Display results (filter out NULLs)
        valid_results <- Filter(Negate(is.null), results)
        
        if (length(valid_results) > 0) {
          anomalies <- sum(sapply(valid_results, function(r) {
            if (!is.null(r$is_anomaly)) r$is_anomaly else FALSE
          }))
          
          if (anomalies > 0) {
            cat(sprintf("  ⚠ ANOMALIES DETECTED: %d\n", anomalies))
            
            for (result in valid_results) {
              if (!is.null(result$is_anomaly) && result$is_anomaly) {
                cat(sprintf("    • %s: Score=%.4f Risk=%s\n", 
                           result$symbol, result$score, result$risk_level))
              }
            }
          } else {
            cat(sprintf("  ✓ Processed %d messages - All normal\n", length(valid_results)))
          }
        } else {
          cat("  ⚠ No valid results (warming up...)\n")
        }
      } else {
        cat("  No new messages\n")
      }
      
      cat("\n")
      Sys.sleep(poll_interval)
    }
    
    # Summary
    cat("╔════════════════════════════════════════════════════════════╗\n")
    cat("║  PROCESSING COMPLETE                                       ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat("Statistics:\n")
    cat("  Messages processed:", KafkaStreamProcessor$message_count, "\n")
    cat("  Anomalies detected:", KafkaStreamProcessor$anomaly_count, "\n")
    cat("  Anomaly rate:", sprintf("%.1f%%", 
        (KafkaStreamProcessor$anomaly_count / max(1, KafkaStreamProcessor$message_count)) * 100), "\n")
  },
  
  # Get statistics
  get_stats = function() {
    stats <- list(
      message_count = KafkaStreamProcessor$message_count,
      anomaly_count = KafkaStreamProcessor$anomaly_count,
      anomaly_rate = KafkaStreamProcessor$anomaly_count / max(1, KafkaStreamProcessor$message_count)
    )
    
    return(stats)
  }
)
