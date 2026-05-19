#!/usr/bin/env Rscript
# ============================================
# REAL-TIME MANIPULATION DETECTION SYSTEM
# Complete pipeline: Kafka → Features → ML → Alerts → Dashboard
# ============================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(data.table)
library(jsonlite)

cat("\n╔════════════════════════════════════════════════════════════╗\n")
cat("║  REAL-TIME MANIPULATION DETECTION SYSTEM                   ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

# Load modules
suppressMessages({
  source("R/streaming_features.R")
  source("R/anomaly_detection.R")
  source("R/kafka_consumer.R")
})

# ============================================
# ALERT SYSTEM
# ============================================

AlertSystem <- list(
  alerts = data.frame(),
  callback = NULL,
  
  init = function(callback = NULL) {
    AlertSystem$callback <<- callback
    AlertSystem$alerts <<- data.frame(
      timestamp = as.POSIXct(character()),
      symbol = character(),
      price = numeric(),
      score = numeric(),
      risk_level = character(),
      message = character(),
      stringsAsFactors = FALSE
    )
    cat("✓ Alert system initialized\n")
  },
  
  trigger = function(detection) {
    alert <- data.frame(
      timestamp = detection$timestamp,
      symbol = detection$symbol,
      price = detection$price,
      score = detection$score,
      risk_level = detection$risk_level,
      message = sprintf("ANOMALY DETECTED: %s at $%.2f (Score: %.3f, Risk: %s)",
                       detection$symbol, detection$price, detection$score, detection$risk_level),
      stringsAsFactors = FALSE
    )
    
    AlertSystem$alerts <<- rbind(AlertSystem$alerts, alert)
    
    # Keep last 100 alerts
    if (nrow(AlertSystem$alerts) > 100) {
      AlertSystem$alerts <<- tail(AlertSystem$alerts, 100)
    }
    
    # Print to console
    cat(sprintf("\n🚨 ALERT: %s\n", alert$message))
    cat(sprintf("   Time: %s\n", format(alert$timestamp, "%Y-%m-%d %H:%M:%S")))
    cat(sprintf("   Threshold: %.3f\n\n", detection$threshold))
    
    # Callback
    if (!is.null(AlertSystem$callback)) {
      AlertSystem$callback(alert)
    }
    
    return(alert)
  },
  
  get_recent = function(n = 10) {
    if (nrow(AlertSystem$alerts) == 0) return(data.frame())
    tail(AlertSystem$alerts, n)
  },
  
  get_count = function() {
    nrow(AlertSystem$alerts)
  },
  
  clear = function() {
    AlertSystem$alerts <<- data.frame()
  }
)

# ============================================
# REAL-TIME DETECTION PIPELINE
# ============================================

RealtimeDetectionPipeline <- list(
  
  feature_engine = NULL,
  detection_model = NULL,
  alert_system = NULL,
  kafka_consumer = NULL,
  
  stats = list(
    messages_received = 0,
    features_computed = 0,
    predictions_made = 0,
    anomalies_detected = 0,
    alerts_triggered = 0
  ),
  
  detection_history = data.frame(),
  
  init = function() {
    cat("\n=== INITIALIZING DETECTION PIPELINE ===\n\n")
    
    # 1. Initialize feature engine
    cat("1. Initializing feature engine...\n")
    StreamingFeatureEngine$init(max_size = 1000, window_seconds = 3600)
    RealtimeDetectionPipeline$feature_engine <<- StreamingFeatureEngine
    
    # 2. Load or train detection model
    cat("2. Loading detection model...\n")
    if (file.exists("models/isolation_forest.rds")) {
      AnomalyDetectionModel$load_model("models/isolation_forest.rds")
    } else {
      cat("   ⚠ No trained model found. Please train model first.\n")
      cat("   Run: Rscript train_model.R\n")
      stop("Model not found")
    }
    RealtimeDetectionPipeline$detection_model <<- AnomalyDetectionModel
    
    # 3. Initialize alert system
    cat("3. Initializing alert system...\n")
    AlertSystem$init()
    RealtimeDetectionPipeline$alert_system <<- AlertSystem
    
    # 4. Initialize Kafka consumer
    cat("4. Initializing Kafka consumer...\n")
    KafkaConsumer$init(c("market_data_stock", "market_data_crypto"))
    RealtimeDetectionPipeline$kafka_consumer <<- KafkaConsumer
    
    cat("\n✅ Pipeline initialized successfully\n\n")
  },
  
  process_message = function(message) {
    # Step 1: Receive message
    RealtimeDetectionPipeline$stats$messages_received <<- 
      RealtimeDetectionPipeline$stats$messages_received + 1
    
    cat(sprintf("[DEBUG] Message received: %s\n", message$symbol))
    
    # Step 2: Transform to data frame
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
      cat(sprintf("[ERROR] Data transformation failed: %s\n", e$message))
      return(NULL)
    })
    
    if (is.null(data)) return(NULL)
    
    # Step 3: Compute features
    features <- tryCatch({
      result <- RealtimeDetectionPipeline$feature_engine$process(data, message$source)
      if (length(result) > 0) {
        RealtimeDetectionPipeline$stats$features_computed <<- 
          RealtimeDetectionPipeline$stats$features_computed + 1
        cat(sprintf("[DEBUG] Features computed: %d features\n", length(result[[1]])))
        result[[1]]
      } else {
        NULL
      }
    }, error = function(e) {
      cat(sprintf("[ERROR] Feature computation failed: %s\n", e$message))
      return(NULL)
    })
    
    if (is.null(features)) return(NULL)
    
    # Step 4: Run ML prediction
    detection <- tryCatch({
      result <- RealtimeDetectionPipeline$detection_model$score_fast(features)
      if (!is.null(result)) {
        RealtimeDetectionPipeline$stats$predictions_made <<- 
          RealtimeDetectionPipeline$stats$predictions_made + 1
        cat(sprintf("[DEBUG] Prediction: Score=%.4f, Anomaly=%s\n", 
                   result$score, result$is_anomaly))
        result
      } else {
        NULL
      }
    }, error = function(e) {
      cat(sprintf("[ERROR] Prediction failed: %s\n", e$message))
      return(NULL)
    })
    
    if (is.null(detection)) return(NULL)
    
    # Step 5: Create detection record
    detection_record <- list(
      timestamp = Sys.time(),
      symbol = features$symbol,
      price = features$price,
      score = detection$score,
      is_anomaly = detection$is_anomaly,
      risk_level = detection$risk_level,
      threshold = detection$threshold
    )
    
    # Store in history
    RealtimeDetectionPipeline$detection_history <<- rbind(
      RealtimeDetectionPipeline$detection_history,
      as.data.frame(detection_record)
    )
    
    # Keep last 1000
    if (nrow(RealtimeDetectionPipeline$detection_history) > 1000) {
      RealtimeDetectionPipeline$detection_history <<- 
        tail(RealtimeDetectionPipeline$detection_history, 1000)
    }
    
    # Step 6: Trigger alert if anomaly
    if (detection$is_anomaly) {
      RealtimeDetectionPipeline$stats$anomalies_detected <<- 
        RealtimeDetectionPipeline$stats$anomalies_detected + 1
      
      alert <- RealtimeDetectionPipeline$alert_system$trigger(detection_record)
      
      RealtimeDetectionPipeline$stats$alerts_triggered <<- 
        RealtimeDetectionPipeline$stats$alerts_triggered + 1
    }
    
    return(detection_record)
  },
  
  run_continuous = function(topics = c("market_data_crypto", "market_data_stock"), 
                           poll_interval = 5) {
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  STARTING CONTINUOUS DETECTION                             ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat("Topics:", paste(topics, collapse = ", "), "\n")
    cat("Poll interval:", poll_interval, "seconds\n")
    cat("Press Ctrl+C to stop\n\n")
    
    iteration <- 0
    
    while (TRUE) {
      iteration <- iteration + 1
      timestamp <- format(Sys.time(), "%H:%M:%S")
      
      cat(sprintf("\n[ %s ] Iteration %d\n", timestamp, iteration))
      cat("─────────────────────────────────────────────────────────────\n")
      
      # Poll Kafka
      messages <- RealtimeDetectionPipeline$kafka_consumer$poll(topics, timeout = 2)
      
      if (length(messages) > 0) {
        cat(sprintf("Received %d messages\n", length(messages)))
        
        # Process each message
        for (message in messages) {
          detection <- RealtimeDetectionPipeline$process_message(message)
        }
        
        # Print stats
        cat("\nPipeline Stats:\n")
        cat(sprintf("  Messages: %d\n", RealtimeDetectionPipeline$stats$messages_received))
        cat(sprintf("  Features: %d\n", RealtimeDetectionPipeline$stats$features_computed))
        cat(sprintf("  Predictions: %d\n", RealtimeDetectionPipeline$stats$predictions_made))
        cat(sprintf("  Anomalies: %d\n", RealtimeDetectionPipeline$stats$anomalies_detected))
        cat(sprintf("  Alerts: %d\n", RealtimeDetectionPipeline$stats$alerts_triggered))
        
      } else {
        cat("No new messages\n")
      }
      
      Sys.sleep(poll_interval)
    }
  },
  
  get_stats = function() {
    return(RealtimeDetectionPipeline$stats)
  },
  
  get_detection_history = function(n = 100) {
    if (nrow(RealtimeDetectionPipeline$detection_history) == 0) {
      return(data.frame())
    }
    tail(RealtimeDetectionPipeline$detection_history, n)
  }
)

# ============================================
# REAL-TIME DASHBOARD WITH ALERTS
# ============================================

create_realtime_dashboard <- function() {
  
  ui <- dashboardPage(
    skin = "red",
    
    dashboardHeader(title = "🚨 Real-Time Detection System", titleWidth = 350),
    
    dashboardSidebar(
      width = 250,
      sidebarMenu(
        menuItem("🎯 Live Monitor", tabName = "monitor", icon = icon("radar")),
        menuItem("🚨 Alerts", tabName = "alerts", icon = icon("bell")),
        menuItem("📊 Statistics", tabName = "stats", icon = icon("chart-bar"))
      ),
      hr(),
      div(style = "padding: 15px; color: #ffffff;",
          h4("System Status"),
          htmlOutput("system_status"))
    ),
    
    dashboardBody(
      tags$head(tags$style(HTML("
        .content-wrapper { background-color: #0a0a0a; }
        .box { background-color: #1a1a1a; border-top: 3px solid #dd4b39; }
        .box-header { color: #dd4b39; font-weight: bold; }
        .alert-box { background-color: #dd4b39 !important; }
        .anomaly-row { background-color: #ff6b6b !important; }
      "))),
      
      tabItems(
        # LIVE MONITOR
        tabItem(tabName = "monitor",
          fluidRow(
            valueBoxOutput("messages_box", width = 3),
            valueBoxOutput("anomalies_box", width = 3),
            valueBoxOutput("alerts_box", width = 3),
            valueBoxOutput("rate_box", width = 3)
          ),
          
          fluidRow(
            box(title = "📈 Real-Time Anomaly Scores", status = "danger", solidHeader = TRUE,
                width = 12, height = 500,
                plotlyOutput("score_chart", height = 450))
          ),
          
          fluidRow(
            box(title = "🔍 Recent Detections", status = "warning", solidHeader = TRUE,
                width = 12, height = 400,
                DTOutput("detections_table"))
          )
        ),
        
        # ALERTS
        tabItem(tabName = "alerts",
          fluidRow(
            box(title = "🚨 ACTIVE ALERTS", status = "danger", solidHeader = TRUE,
                width = 12, height = 600,
                DTOutput("alerts_table"))
          ),
          
          fluidRow(
            box(title = "📊 Alert Distribution", status = "warning", solidHeader = TRUE,
                width = 6, height = 400,
                plotlyOutput("alert_dist"))
          ,
            box(title = "⏱ Alert Timeline", status = "info", solidHeader = TRUE,
                width = 6, height = 400,
                plotlyOutput("alert_timeline"))
          )
        ),
        
        # STATISTICS
        tabItem(tabName = "stats",
          fluidRow(
            box(title = "📊 Pipeline Statistics", status = "primary", solidHeader = TRUE,
                width = 6, height = 400,
                div(style = "padding: 20px; color: #ffffff;",
                    htmlOutput("pipeline_stats")))
          ,
            box(title = "🎯 Detection Performance", status = "success", solidHeader = TRUE,
                width = 6, height = 400,
                plotlyOutput("performance_chart"))
          )
        )
      )
    )
  )
  
  server <- function(input, output, session) {
    
    # Initialize pipeline
    RealtimeDetectionPipeline$init()
    
    # Reactive values
    detection_data <- reactiveVal(data.frame())
    alert_data <- reactiveVal(data.frame())
    
    # Background processing
    observe({
      invalidateLater(5000)  # Every 5 seconds
      
      isolate({
        # Poll Kafka
        messages <- RealtimeDetectionPipeline$kafka_consumer$poll(
          c("market_data_crypto", "market_data_stock"), 
          timeout = 2
        )
        
        if (length(messages) > 0) {
          for (message in messages) {
            RealtimeDetectionPipeline$process_message(message)
          }
          
          # Update reactive data
          detection_data(RealtimeDetectionPipeline$get_detection_history(100))
          alert_data(AlertSystem$get_recent(50))
        }
      })
    })
    
    # Value boxes
    output$messages_box <- renderValueBox({
      stats <- RealtimeDetectionPipeline$get_stats()
      valueBox(stats$messages_received, "Messages", icon = icon("envelope"), color = "blue")
    })
    
    output$anomalies_box <- renderValueBox({
      stats <- RealtimeDetectionPipeline$get_stats()
      valueBox(stats$anomalies_detected, "Anomalies", icon = icon("exclamation-triangle"), 
               color = "red")
    })
    
    output$alerts_box <- renderValueBox({
      stats <- RealtimeDetectionPipeline$get_stats()
      valueBox(stats$alerts_triggered, "Alerts", icon = icon("bell"), color = "orange")
    })
    
    output$rate_box <- renderValueBox({
      stats <- RealtimeDetectionPipeline$get_stats()
      rate <- if (stats$messages_received > 0) {
        (stats$anomalies_detected / stats$messages_received * 100)
      } else 0
      valueBox(sprintf("%.1f%%", rate), "Anomaly Rate", icon = icon("percent"), color = "purple")
    })
    
    # Score chart
    output$score_chart <- renderPlotly({
      df <- detection_data()
      
      if (nrow(df) > 0) {
        df$color <- ifelse(df$is_anomaly, "red", "green")
        
        plot_ly(df, x = ~timestamp, y = ~score, type = 'scatter', mode = 'lines+markers',
                marker = list(size = 8, color = ~color),
                line = list(color = '#00c0ef', width = 2),
                text = ~paste("Symbol:", symbol, "<br>Score:", round(score, 4))) %>%
          add_trace(y = ~threshold, mode = 'lines', name = 'Threshold',
                   line = list(color = 'red', dash = 'dash', width = 2)) %>%
          layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a',
                 font = list(color = '#ffffff'),
                 xaxis = list(title = "Time", gridcolor = '#333333'),
                 yaxis = list(title = "Anomaly Score", gridcolor = '#333333'),
                 showlegend = TRUE)
      } else {
        plot_ly() %>% layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a')
      }
    })
    
    # Detections table
    output$detections_table <- renderDT({
      df <- tail(detection_data(), 20)
      if (nrow(df) > 0) {
        display <- df[, c("timestamp", "symbol", "price", "score", "risk_level", "is_anomaly")]
        display$timestamp <- format(display$timestamp, "%H:%M:%S")
        display$score <- round(display$score, 4)
        display$price <- round(display$price, 2)
        
        datatable(display, options = list(pageLength = 10, dom = 't'), rownames = FALSE) %>%
          formatStyle('is_anomaly', target = 'row',
                     backgroundColor = styleEqual(c(TRUE, FALSE), c('#ff6b6b', 'transparent')))
      }
    })
    
    # Alerts table
    output$alerts_table <- renderDT({
      df <- alert_data()
      if (nrow(df) > 0) {
        display <- df[, c("timestamp", "symbol", "price", "score", "risk_level", "message")]
        display$timestamp <- format(display$timestamp, "%Y-%m-%d %H:%M:%S")
        display$score <- round(display$score, 4)
        display$price <- round(display$price, 2)
        
        datatable(display, options = list(pageLength = 15), rownames = FALSE,
                 class = 'alert-box')
      }
    })
    
    # System status
    output$system_status <- renderUI({
      stats <- RealtimeDetectionPipeline$get_stats()
      HTML(paste(
        sprintf("<p><b>Messages:</b> %d</p>", stats$messages_received),
        sprintf("<p><b>Anomalies:</b> %d</p>", stats$anomalies_detected),
        sprintf("<p><b>Alerts:</b> %d</p>", stats$alerts_triggered),
        sprintf("<p><b>Updated:</b> %s</p>", format(Sys.time(), "%H:%M:%S"))
      ))
    })
    
    # Pipeline stats
    output$pipeline_stats <- renderUI({
      stats <- RealtimeDetectionPipeline$get_stats()
      HTML(paste(
        "<h4>Pipeline Metrics</h4>",
        sprintf("<p>📨 Messages Received: <b>%d</b></p>", stats$messages_received),
        sprintf("<p>🔧 Features Computed: <b>%d</b></p>", stats$features_computed),
        sprintf("<p>🤖 Predictions Made: <b>%d</b></p>", stats$predictions_made),
        sprintf("<p>⚠️ Anomalies Detected: <b>%d</b></p>", stats$anomalies_detected),
        sprintf("<p>🚨 Alerts Triggered: <b>%d</b></p>", stats$alerts_triggered),
        "<hr>",
        sprintf("<p>Detection Rate: <b>%.1f%%</b></p>", 
                if (stats$messages_received > 0) 
                  (stats$anomalies_detected / stats$messages_received * 100) else 0)
      ))
    })
  }
  
  return(shinyApp(ui, server))
}

# ============================================
# MAIN
# ============================================

cat("✅ Real-time detection system loaded\n\n")
cat("Usage:\n")
cat("  1. Run continuous detection:\n")
cat("     RealtimeDetectionPipeline$init()\n")
cat("     RealtimeDetectionPipeline$run_continuous()\n\n")
cat("  2. Launch dashboard:\n")
cat("     app <- create_realtime_dashboard()\n")
cat("     runApp(app)\n\n")

# Auto-start dashboard
cat("🚀 Starting real-time dashboard...\n\n")
app <- create_realtime_dashboard()
runApp(app, port = 8888, host = "0.0.0.0")
