#!/usr/bin/env Rscript
# ============================================
# REAL-TIME KAFKA DETECTION SYSTEM - FIXED
# Event-driven pipeline with full debugging
# ============================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(data.table)
library(jsonlite)

cat("\n╔════════════════════════════════════════════════════════════╗\n")
cat("║  REAL-TIME KAFKA DETECTION SYSTEM                          ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

# ============================================
# STEP 1: KAFKA CONSUMER (NON-BLOCKING)
# ============================================

RealTimeKafkaConsumer <- list(
  
  last_poll = Sys.time(),
  message_count = 0,
  error_count = 0,
  
  # Fast non-blocking poll
  poll_messages = function(topic = "market_data_crypto", max_msgs = 5) {
    
    cat(sprintf("[%s] Polling Kafka topic: %s\n", format(Sys.time(), "%H:%M:%S"), topic))
    
    # Use original consumer bridge (reads from beginning, more reliable)
    cmd <- sprintf("python3 kafka_consumer_bridge.py %s %d 2>/dev/null", topic, max_msgs)
    
    output <- tryCatch({
      system(cmd, intern = TRUE, timeout = 5)
    }, error = function(e) {
      RealTimeKafkaConsumer$error_count <<- RealTimeKafkaConsumer$error_count + 1
      cat("  ✗ Kafka poll error\n")
      return(character(0))
    })
    
    if (length(output) == 0) {
      cat("  ⚠ No messages\n")
      return(list())
    }
    
    # Parse messages
    messages <- list()
    for (line in output) {
      if (nchar(line) > 0 && !grepl("^ERROR:", line)) {
        msg <- tryCatch({
          fromJSON(line)
        }, error = function(e) NULL)
        
        if (!is.null(msg)) {
          messages[[length(messages) + 1]] <- msg
          RealTimeKafkaConsumer$message_count <<- RealTimeKafkaConsumer$message_count + 1
        }
      }
    }
    
    cat(sprintf("  ✓ Received %d messages (Total: %d)\n", length(messages), RealTimeKafkaConsumer$message_count))
    RealTimeKafkaConsumer$last_poll <<- Sys.time()
    
    return(messages)
  }
)

# ============================================
# STEP 2: FEATURE ENGINEERING (FAST)
# ============================================

FastFeatureEngine <- list(
  
  buffer = data.table(),
  
  # Add message to buffer
  add_message = function(msg) {
    
    cat(sprintf("  [FEATURE] Processing: %s @ $%.2f\n", msg$symbol, msg$price))
    
    # Convert to data.table row
    row <- data.table(
      timestamp = as.POSIXct(msg$timestamp, format = "%Y-%m-%dT%H:%M:%OS"),
      symbol = msg$symbol,
      price = as.numeric(msg$price),
      volume = as.numeric(msg$volume),
      change_pct = as.numeric(msg$change_pct),
      day_high = as.numeric(msg$day_high),
      day_low = as.numeric(msg$day_low)
    )
    
    # Add to buffer
    FastFeatureEngine$buffer <<- rbindlist(list(FastFeatureEngine$buffer, row), fill = TRUE)
    
    # Keep last 100 records
    if (nrow(FastFeatureEngine$buffer) > 100) {
      FastFeatureEngine$buffer <<- tail(FastFeatureEngine$buffer, 100)
    }
    
    return(row)
  },
  
  # Compute features for latest record
  compute_features = function(row) {
    
    # Get symbol history
    symbol_data <- FastFeatureEngine$buffer[symbol == row$symbol]
    
    if (nrow(symbol_data) < 2) {
      cat("    ⚠ Insufficient data for features\n")
      return(NULL)
    }
    
    # Compute simple features
    features <- list(
      symbol = row$symbol,
      timestamp = row$timestamp,
      price = row$price,
      volume = row$volume,
      change_pct = row$change_pct,
      
      # Price features
      price_volatility = sd(tail(symbol_data$price, 10), na.rm = TRUE),
      price_range = row$day_high - row$day_low,
      
      # Volume features
      volume_spike = row$volume / mean(tail(symbol_data$volume, 10), na.rm = TRUE),
      
      # Momentum
      momentum = row$change_pct
    )
    
    cat(sprintf("    ✓ Features: vol_spike=%.2f, volatility=%.4f\n", 
                features$volume_spike, features$price_volatility))
    
    return(features)
  }
)

# ============================================
# STEP 3: ANOMALY DETECTION (RULE-BASED)
# ============================================

FastAnomalyDetector <- list(
  
  detection_count = 0,
  anomaly_count = 0,
  
  # Detect anomalies using rules
  detect = function(features) {
    
    if (is.null(features)) return(NULL)
    
    FastAnomalyDetector$detection_count <<- FastAnomalyDetector$detection_count + 1
    
    # Rule-based scoring
    score <- 0.3
    reasons <- c()
    
    # Rule 1: High volatility
    if (!is.na(features$price_volatility) && features$price_volatility > 10) {
      score <- score + 0.2
      reasons <- c(reasons, "High volatility")
    }
    
    # Rule 2: Volume spike
    if (!is.na(features$volume_spike) && features$volume_spike > 2.0) {
      score <- score + 0.3
      reasons <- c(reasons, "Volume spike")
    }
    
    # Rule 3: Large price change
    if (!is.na(features$change_pct) && abs(features$change_pct) > 5) {
      score <- score + 0.2
      reasons <- c(reasons, "Large price change")
    }
    
    is_anomaly <- score > 0.6
    risk_level <- ifelse(score > 0.75, "HIGH", ifelse(score > 0.55, "MEDIUM", "LOW"))
    
    if (is_anomaly) {
      FastAnomalyDetector$anomaly_count <<- FastAnomalyDetector$anomaly_count + 1
      cat(sprintf("    🚨 ANOMALY: %s | Score=%.3f | Risk=%s | Reasons: %s\n", 
                  features$symbol, score, risk_level, paste(reasons, collapse = ", ")))
    } else {
      cat(sprintf("    ✓ Normal: %s | Score=%.3f\n", features$symbol, score))
    }
    
    result <- list(
      symbol = features$symbol,
      timestamp = features$timestamp,
      price = features$price,
      score = score,
      is_anomaly = is_anomaly,
      risk_level = risk_level,
      reasons = paste(reasons, collapse = ", "),
      volume_spike = features$volume_spike,
      volatility = features$price_volatility
    )
    
    return(result)
  }
)

# ============================================
# STEP 4: ALERT SYSTEM
# ============================================

AlertSystem <- list(
  
  alerts = data.table(),
  alert_count = 0,
  
  # Trigger alert
  trigger = function(detection) {
    
    if (!detection$is_anomaly) return(FALSE)
    
    AlertSystem$alert_count <<- AlertSystem$alert_count + 1
    
    alert <- data.table(
      alert_id = AlertSystem$alert_count,
      timestamp = detection$timestamp,
      symbol = detection$symbol,
      price = detection$price,
      score = detection$score,
      risk_level = detection$risk_level,
      reasons = detection$reasons
    )
    
    AlertSystem$alerts <<- rbindlist(list(AlertSystem$alerts, alert), fill = TRUE)
    
    # Keep last 50 alerts
    if (nrow(AlertSystem$alerts) > 50) {
      AlertSystem$alerts <<- tail(AlertSystem$alerts, 50)
    }
    
    cat(sprintf("    📢 ALERT #%d: %s at $%.2f (Risk: %s)\n", 
                alert$alert_id, alert$symbol, alert$price, alert$risk_level))
    
    return(TRUE)
  },
  
  # Get recent alerts
  get_alerts = function(n = 10) {
    if (nrow(AlertSystem$alerts) == 0) return(data.table())
    return(tail(AlertSystem$alerts, n))
  }
)

# ============================================
# STEP 5: REAL-TIME PIPELINE
# ============================================

RealTimePipeline <- list(
  
  results = data.table(),
  
  # Process one cycle
  process_cycle = function() {
    
    cat("\n" + paste(rep("=", 60), collapse = "") + "\n")
    cat(sprintf("CYCLE: %s\n", format(Sys.time(), "%H:%M:%S")))
    cat(paste(rep("=", 60), collapse = "") + "\n")
    
    # STEP 1: Poll Kafka
    messages <- RealTimeKafkaConsumer$poll_messages("market_data_crypto", max_msgs = 3)
    
    if (length(messages) == 0) {
      cat("No messages to process\n")
      return(NULL)
    }
    
    # STEP 2-5: Process each message
    for (msg in messages) {
      
      # STEP 2: Add to feature buffer
      row <- FastFeatureEngine$add_message(msg)
      
      # STEP 3: Compute features
      features <- FastFeatureEngine$compute_features(row)
      
      if (is.null(features)) next
      
      # STEP 4: Detect anomaly
      detection <- FastAnomalyDetector$detect(features)
      
      if (is.null(detection)) next
      
      # STEP 5: Trigger alert if anomaly
      AlertSystem$trigger(detection)
      
      # Store result
      result_row <- as.data.table(detection)
      RealTimePipeline$results <<- rbindlist(list(RealTimePipeline$results, result_row), fill = TRUE)
    }
    
    # Keep last 200 results
    if (nrow(RealTimePipeline$results) > 200) {
      RealTimePipeline$results <<- tail(RealTimePipeline$results, 200)
    }
    
    return(TRUE)
  },
  
  # Get statistics
  get_stats = function() {
    list(
      messages = RealTimeKafkaConsumer$message_count,
      detections = FastAnomalyDetector$detection_count,
      anomalies = FastAnomalyDetector$anomaly_count,
      alerts = AlertSystem$alert_count,
      anomaly_rate = ifelse(FastAnomalyDetector$detection_count > 0,
                            FastAnomalyDetector$anomaly_count / FastAnomalyDetector$detection_count * 100,
                            0)
    )
  }
)

# ============================================
# STEP 6: SHINY DASHBOARD (REAL-TIME UI)
# ============================================

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(title = "🚨 Real-Time Kafka Detection System", titleWidth = 400),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem("📊 Live Monitor", tabName = "live", icon = icon("chart-line")),
      menuItem("🚨 Alerts", tabName = "alerts", icon = icon("bell")),
      menuItem("📈 Statistics", tabName = "stats", icon = icon("dashboard"))
    ),
    hr(),
    div(style = "padding: 15px; background: #1a1a1a; margin: 10px; border-radius: 5px;",
        h4("System Status", style = "color: #00c0ef;"),
        htmlOutput("system_status"))
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background: #0f0f0f; }
      .box { background: linear-gradient(135deg, #1a1a1a, #2d2d2d); border: 1px solid #333; }
      .small-box { background: linear-gradient(135deg, #1a1a1a, #2d2d2d) !important; }
      .alert-high { background: #ff4444 !important; color: white !important; }
      .alert-medium { background: #ff9944 !important; color: white !important; }
    "))),
    
    tabItems(
      # LIVE MONITOR
      tabItem(tabName = "live",
        fluidRow(
          valueBoxOutput("msg_count", 3),
          valueBoxOutput("anomaly_count", 3),
          valueBoxOutput("alert_count", 3),
          valueBoxOutput("anomaly_rate", 3)
        ),
        fluidRow(
          box(title = "🔴 LIVE DETECTION STREAM", status = "danger", solidHeader = TRUE,
              width = 12, height = 550,
              plotlyOutput("live_chart", height = 480))
        ),
        fluidRow(
          box(title = "📊 Recent Detections", status = "primary", solidHeader = TRUE,
              width = 12,
              DTOutput("recent_detections"))
        )
      ),
      
      # ALERTS
      tabItem(tabName = "alerts",
        fluidRow(
          box(title = "🚨 ACTIVE ALERTS", status = "danger", solidHeader = TRUE,
              width = 12, height = 600,
              DTOutput("alerts_table"))
        )
      ),
      
      # STATISTICS
      tabItem(tabName = "stats",
        fluidRow(
          box(title = "📈 Pipeline Statistics", status = "info", solidHeader = TRUE,
              width = 6, height = 400,
              htmlOutput("pipeline_stats")),
          box(title = "📊 Detection Breakdown", status = "success", solidHeader = TRUE,
              width = 6, height = 400,
              plotlyOutput("detection_breakdown", height = 330))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive timer - poll every 10 seconds
  autoInvalidate <- reactiveTimer(10000)
  
  # Process pipeline on timer
  observe({
    autoInvalidate()
    
    isolate({
      tryCatch({
        RealTimePipeline$process_cycle()
      }, error = function(e) {
        cat("Pipeline error:", e$message, "\n")
      })
    })
  })
  
  # System status
  output$system_status <- renderUI({
    autoInvalidate()
    
    stats <- RealTimePipeline$get_stats()
    
    HTML(sprintf("
      <p style='color: #fff; margin: 5px 0;'><b>Messages:</b> %d</p>
      <p style='color: #fff; margin: 5px 0;'><b>Detections:</b> %d</p>
      <p style='color: #fff; margin: 5px 0;'><b>Anomalies:</b> %d</p>
      <p style='color: #fff; margin: 5px 0;'><b>Alerts:</b> %d</p>
      <p style='color: %s; margin: 5px 0;'><b>Rate:</b> %.1f%%</p>
    ", stats$messages, stats$detections, stats$anomalies, stats$alerts,
       ifelse(stats$anomaly_rate > 50, "#ff4444", "#00c0ef"),
       stats$anomaly_rate))
  })
  
  # Value boxes
  output$msg_count <- renderValueBox({
    autoInvalidate()
    valueBox(RealTimeKafkaConsumer$message_count, "Messages", icon = icon("envelope"), color = "blue")
  })
  
  output$anomaly_count <- renderValueBox({
    autoInvalidate()
    valueBox(FastAnomalyDetector$anomaly_count, "Anomalies", icon = icon("exclamation-triangle"), color = "red")
  })
  
  output$alert_count <- renderValueBox({
    autoInvalidate()
    valueBox(AlertSystem$alert_count, "Alerts", icon = icon("bell"), color = "orange")
  })
  
  output$anomaly_rate <- renderValueBox({
    autoInvalidate()
    stats <- RealTimePipeline$get_stats()
    valueBox(sprintf("%.1f%%", stats$anomaly_rate), "Anomaly Rate", icon = icon("percent"), color = "yellow")
  })
  
  # Live chart
  output$live_chart <- renderPlotly({
    autoInvalidate()
    
    data <- RealTimePipeline$results
    
    if (nrow(data) == 0) {
      plot_ly() %>%
        layout(title = "Waiting for data...",
               paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
               font = list(color = "#fff"))
    } else {
      
      plot_ly(data, x = ~timestamp, y = ~score, color = ~is_anomaly,
              colors = c("#00c0ef", "#ff4444"),
              type = "scatter", mode = "markers+lines",
              text = ~paste(symbol, "<br>Score:", round(score, 3), "<br>Risk:", risk_level),
              hoverinfo = "text") %>%
        layout(title = "Real-Time Anomaly Scores",
               xaxis = list(title = "Time", gridcolor = "#333"),
               yaxis = list(title = "Anomaly Score", gridcolor = "#333"),
               paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
               font = list(color = "#fff"),
               showlegend = TRUE)
    }
  })
  
  # Recent detections table
  output$recent_detections <- renderDT({
    autoInvalidate()
    
    data <- tail(RealTimePipeline$results, 20)
    
    if (nrow(data) == 0) {
      datatable(data.frame(Message = "No detections yet"))
    } else {
      datatable(data[, .(timestamp, symbol, price, score, risk_level, reasons)],
                options = list(pageLength = 10, dom = 't'),
                rownames = FALSE) %>%
        formatStyle('risk_level',
                    backgroundColor = styleEqual(c('HIGH', 'MEDIUM', 'LOW'),
                                                c('#ff4444', '#ff9944', '#44ff44')))
    }
  })
  
  # Alerts table
  output$alerts_table <- renderDT({
    autoInvalidate()
    
    alerts <- AlertSystem$get_alerts(50)
    
    if (nrow(alerts) == 0) {
      datatable(data.frame(Message = "No alerts yet"))
    } else {
      datatable(alerts,
                options = list(pageLength = 20, order = list(list(0, 'desc'))),
                rownames = FALSE) %>%
        formatStyle('risk_level',
                    backgroundColor = styleEqual(c('HIGH', 'MEDIUM'),
                                                c('#ff4444', '#ff9944')))
    }
  })
  
  # Pipeline stats
  output$pipeline_stats <- renderUI({
    autoInvalidate()
    
    stats <- RealTimePipeline$get_stats()
    
    HTML(sprintf("
      <div style='padding: 20px; color: #fff;'>
        <h4 style='color: #00c0ef;'>Pipeline Performance</h4>
        <hr style='border-color: #333;'>
        <p><b>Total Messages:</b> %d</p>
        <p><b>Total Detections:</b> %d</p>
        <p><b>Total Anomalies:</b> %d</p>
        <p><b>Total Alerts:</b> %d</p>
        <p><b>Anomaly Rate:</b> %.1f%%</p>
        <hr style='border-color: #333;'>
        <p><b>Buffer Size:</b> %d records</p>
        <p><b>Results Stored:</b> %d records</p>
        <p><b>Kafka Errors:</b> %d</p>
      </div>
    ", stats$messages, stats$detections, stats$anomalies, stats$alerts,
       stats$anomaly_rate,
       nrow(FastFeatureEngine$buffer),
       nrow(RealTimePipeline$results),
       RealTimeKafkaConsumer$error_count))
  })
  
  # Detection breakdown
  output$detection_breakdown <- renderPlotly({
    autoInvalidate()
    
    data <- RealTimePipeline$results
    
    if (nrow(data) == 0) {
      plot_ly() %>%
        layout(title = "No data yet",
               paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
               font = list(color = "#fff"))
    } else {
      
      breakdown <- data[, .N, by = .(risk_level)]
      
      plot_ly(breakdown, labels = ~risk_level, values = ~N, type = "pie",
              marker = list(colors = c("#44ff44", "#ff9944", "#ff4444"))) %>%
        layout(title = "Risk Level Distribution",
               paper_bgcolor = "#1a1a1a", plot_bgcolor = "#1a1a1a",
               font = list(color = "#fff"))
    }
  })
}

# ============================================
# LAUNCH
# ============================================

cat("\n✅ Real-Time Kafka Detection System ready\n")
cat("🌐 Starting dashboard...\n\n")

shinyApp(ui, server)
