# ============================================
# REAL-TIME DATA BINDING LAYER
# Connects streaming pipeline to UI
# ============================================

library(data.table)

RealtimeDataLayer <- list(
  
  # Data buffers
  market_data = data.table(),
  anomaly_data = data.table(),
  alert_log = data.table(),
  
  # Initialize
  init = function() {
    RealtimeDataLayer$market_data <<- data.table(
      timestamp = as.POSIXct(character()),
      symbol = character(),
      price = numeric(),
      volume = numeric(),
      change_pct = numeric()
    )
    
    RealtimeDataLayer$anomaly_data <<- data.table(
      timestamp = as.POSIXct(character()),
      symbol = character(),
      score = numeric(),
      is_anomaly = logical(),
      risk_level = character()
    )
    
    RealtimeDataLayer$alert_log <<- data.table(
      timestamp = as.POSIXct(character()),
      symbol = character(),
      risk_level = character(),
      score = numeric(),
      reason = character()
    )
    
    cat("✓ Real-time data layer initialized\n")
  },
  
  # Add market data
  add_market_data = function(data) {
    if (nrow(data) > 0) {
      RealtimeDataLayer$market_data <<- rbindlist(list(
        RealtimeDataLayer$market_data,
        data
      ), fill = TRUE)
      
      # Keep last 1000 records
      if (nrow(RealtimeDataLayer$market_data) > 1000) {
        RealtimeDataLayer$market_data <<- tail(RealtimeDataLayer$market_data, 1000)
      }
    }
  },
  
  # Add anomaly detection
  add_anomaly = function(detection) {
    if (!is.null(detection)) {
      new_row <- data.table(
        timestamp = detection$timestamp,
        symbol = detection$symbol,
        score = detection$score,
        is_anomaly = detection$is_anomaly,
        risk_level = detection$risk_level
      )
      
      RealtimeDataLayer$anomaly_data <<- rbindlist(list(
        RealtimeDataLayer$anomaly_data,
        new_row
      ), fill = TRUE)
      
      # Keep last 1000
      if (nrow(RealtimeDataLayer$anomaly_data) > 1000) {
        RealtimeDataLayer$anomaly_data <<- tail(RealtimeDataLayer$anomaly_data, 1000)
      }
      
      # Add to alert log if anomaly
      if (detection$is_anomaly) {
        RealtimeDataLayer$add_alert(detection)
      }
    }
  },
  
  # Add alert
  add_alert = function(detection) {
    reason <- if (detection$risk_level == "HIGH") {
      "Critical anomaly detected"
    } else if (detection$risk_level == "MEDIUM") {
      "Moderate anomaly detected"
    } else {
      "Low risk anomaly"
    }
    
    new_alert <- data.table(
      timestamp = detection$timestamp,
      symbol = detection$symbol,
      risk_level = detection$risk_level,
      score = detection$score,
      reason = reason
    )
    
    RealtimeDataLayer$alert_log <<- rbindlist(list(
      RealtimeDataLayer$alert_log,
      new_alert
    ), fill = TRUE)
    
    # Keep last 500 alerts
    if (nrow(RealtimeDataLayer$alert_log) > 500) {
      RealtimeDataLayer$alert_log <<- tail(RealtimeDataLayer$alert_log, 500)
    }
  },
  
  # Get latest data for symbol
  get_latest = function(symbol = NULL, limit = 100) {
    if (is.null(symbol)) {
      return(tail(RealtimeDataLayer$market_data, limit))
    } else {
      data <- RealtimeDataLayer$market_data[symbol == symbol]
      return(tail(data, limit))
    }
  },
  
  # Get anomalies for symbol
  get_anomalies = function(symbol = NULL, limit = 100) {
    if (is.null(symbol)) {
      return(tail(RealtimeDataLayer$anomaly_data, limit))
    } else {
      data <- RealtimeDataLayer$anomaly_data[symbol == symbol]
      return(tail(data, limit))
    }
  },
  
  # Get recent alerts
  get_alerts = function(limit = 50) {
    return(tail(RealtimeDataLayer$alert_log, limit))
  },
  
  # Get top risky assets
  get_top_risks = function(limit = 5) {
    if (nrow(RealtimeDataLayer$anomaly_data) == 0) {
      return(data.table())
    }
    
    # Get recent anomalies (last 100)
    recent <- tail(RealtimeDataLayer$anomaly_data, 100)
    
    # Aggregate by symbol
    risks <- recent[, .(
      avg_score = mean(score, na.rm = TRUE),
      anomaly_count = sum(is_anomaly, na.rm = TRUE),
      high_risk = sum(risk_level == "HIGH", na.rm = TRUE)
    ), by = symbol]
    
    # Sort by risk
    risks <- risks[order(-high_risk, -avg_score)]
    
    return(head(risks, limit))
  },
  
  # Get statistics
  get_stats = function() {
    list(
      total_records = nrow(RealtimeDataLayer$market_data),
      total_anomalies = sum(RealtimeDataLayer$anomaly_data$is_anomaly, na.rm = TRUE),
      total_alerts = nrow(RealtimeDataLayer$alert_log),
      symbols = unique(RealtimeDataLayer$market_data$symbol)
    )
  }
)
