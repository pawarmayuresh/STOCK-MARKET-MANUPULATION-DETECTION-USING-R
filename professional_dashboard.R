#!/usr/bin/env Rscript
# ============================================
# PROFESSIONAL REAL-TIME DETECTION DASHBOARD
# Production-ready with reliable data flow
# ============================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(data.table)
library(jsonlite)

cat("\n╔════════════════════════════════════════════════════════════╗\n")
cat("║  PROFESSIONAL REAL-TIME DETECTION SYSTEM                   ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

# Load modules
suppressMessages({
  source("R/streaming_features.R")
  source("R/anomaly_detection.R")
})

# Initialize
cat("Initializing system...\n")
StreamingFeatureEngine$init(max_size = 1000, window_seconds = 3600)

if (file.exists("models/isolation_forest.rds")) {
  AnomalyDetectionModel$load_model("models/isolation_forest.rds")
  cat("✓ ML Model loaded\n")
} else {
  AnomalyDetectionModel$threshold <- 0.6
  cat("⚠ Using default threshold\n")
}

# Kafka consumer with better error handling
fetch_kafka_messages <- function() {
  result <- tryCatch({
    # Use system2 for better control
    output <- system2("python3", 
                     args = c("kafka_consumer_bridge.py", "market_data_crypto", "10"),
                     stdout = TRUE, stderr = FALSE, timeout = 8)
    
    if (length(output) > 0) {
      messages <- list()
      for (line in output) {
        if (nchar(line) > 0 && grepl("^\\{", line)) {
          msg <- tryCatch(fromJSON(line), error = function(e) NULL)
          if (!is.null(msg) && !is.null(msg$symbol) && msg$symbol != "TEST") {
            messages[[length(messages) + 1]] <- msg
          }
        }
      }
      return(messages)
    }
  }, error = function(e) NULL, warning = function(w) NULL)
  
  return(list())
}

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = "🚨 Stock Market Manipulation Detection", 
    titleWidth = 400
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      menuItem("📊 Live Detection", tabName = "live", icon = icon("chart-line")),
      menuItem("🚨 Alerts", tabName = "alerts", icon = icon("bell")),
      menuItem("📈 Analytics", tabName = "analytics", icon = icon("chart-bar")),
      menuItem("⚙️ System", tabName = "system", icon = icon("cog"))
    ),
    hr(),
    div(style = "padding: 20px; color: #ffffff; background: #1a1a1a; margin: 10px; border-radius: 5px;",
        h4("System Status", style = "color: #00c0ef; margin-top: 0;"),
        htmlOutput("system_status"))
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #0f0f0f; }
      .box { 
        background: linear-gradient(135deg, #1a1a1a 0%, #2d2d2d 100%);
        border: 1px solid #333;
        border-radius: 8px;
        box-shadow: 0 4px 6px rgba(0,0,0,0.3);
      }
      .box-header { 
        color: #00c0ef; 
        font-weight: bold;
        font-size: 16px;
        border-bottom: 2px solid #00c0ef;
        padding: 15px;
      }
      .small-box { 
        background: linear-gradient(135deg, #1a1a1a 0%, #2d2d2d 100%) !important;
        border: 1px solid #333 !important;
        border-radius: 8px !important;
        box-shadow: 0 4px 6px rgba(0,0,0,0.3) !important;
      }
      .small-box h3, .small-box p { color: #ffffff !important; }
      .small-box .icon { color: rgba(255,255,255,0.15) !important; }
      .anomaly-row { 
        background: linear-gradient(90deg, #ff4444 0%, #cc0000 100%) !important;
        color: white !important;
        font-weight: bold !important;
      }
      .sidebar-menu > li.active > a {
        border-left: 3px solid #00c0ef !important;
      }
      .main-header .logo {
        background: linear-gradient(135deg, #1a1a1a 0%, #2d2d2d 100%) !important;
        border-bottom: 2px solid #00c0ef !important;
      }
    "))),
    
    tabItems(
      # LIVE DETECTION
      tabItem(tabName = "live",
        fluidRow(
          valueBoxOutput("messages_vbox", width = 3),
          valueBoxOutput("predictions_vbox", width = 3),
          valueBoxOutput("anomalies_vbox", width = 3),
          valueBoxOutput("rate_vbox", width = 3)
        ),
        
        fluidRow(
          box(
            title = "📈 Real-Time Anomaly Detection", 
            status = "primary", 
            solidHeader = TRUE,
            width = 12, 
            height = 550,
            plotlyOutput("anomaly_chart", height = 480)
          )
        ),
        
        fluidRow(
          box(
            title = "🔍 Live Detection Stream", 
            status = "info", 
            solidHeader = TRUE,
            width = 8, 
            height = 450,
            DTOutput("detections_table")
          ),
          box(
            title = "📊 Detection Statistics", 
            status = "success", 
            solidHeader = TRUE,
            width = 4, 
            height = 450,
            div(style = "padding: 20px; color: #ffffff;",
                htmlOutput("detection_stats"))
          )
        )
      ),
      
      # ALERTS
      tabItem(tabName = "alerts",
        fluidRow(
          box(
            title = "🚨 ACTIVE MANIPULATION ALERTS", 
            status = "danger", 
            solidHeader = TRUE,
            width = 12, 
            height = 650,
            DTOutput("alerts_table")
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Alert Distribution by Symbol", 
            status = "warning", 
            solidHeader = TRUE,
            width = 6, 
            height = 400,
            plotlyOutput("alert_distribution")
          ),
          box(
            title = "⏱ Alert Timeline", 
            status = "info", 
            solidHeader = TRUE,
            width = 6, 
            height = 400,
            plotlyOutput("alert_timeline")
          )
        )
      ),
      
      # ANALYTICS
      tabItem(tabName = "analytics",
        fluidRow(
          box(
            title = "📈 Score Distribution", 
            status = "primary", 
            solidHeader = TRUE,
            width = 6, 
            height = 450,
            plotlyOutput("score_distribution")
          ),
          box(
            title = "🎯 Risk Level Breakdown", 
            status = "warning", 
            solidHeader = TRUE,
            width = 6, 
            height = 450,
            plotlyOutput("risk_breakdown")
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Detection Performance Over Time", 
            status = "success", 
            solidHeader = TRUE,
            width = 12, 
            height = 450,
            plotlyOutput("performance_chart")
          )
        )
      ),
      
      # SYSTEM
      tabItem(tabName = "system",
        fluidRow(
          box(
            title = "⚙️ System Configuration", 
            status = "primary", 
            solidHeader = TRUE,
            width = 6, 
            height = 400,
            div(style = "padding: 20px; color: #ffffff;",
                htmlOutput("system_config"))
          ),
          box(
            title = "📊 Pipeline Metrics", 
            status = "info", 
            solidHeader = TRUE,
            width = 6, 
            height = 400,
            div(style = "padding: 20px; color: #ffffff;",
                htmlOutput("pipeline_metrics"))
          )
        ),
        
        fluidRow(
          box(
            title = "🔧 Model Information", 
            status = "success", 
            solidHeader = TRUE,
            width = 12, 
            height = 400,
            div(style = "padding: 20px; color: #ffffff;",
                htmlOutput("model_info"))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive values
  detections_data <- reactiveVal(data.frame(
    timestamp = as.POSIXct(character()),
    symbol = character(),
    price = numeric(),
    score = numeric(),
    is_anomaly = logical(),
    risk_level = character(),
    threshold = numeric(),
    stringsAsFactors = FALSE
  ))
  
  alerts_data <- reactiveVal(data.frame(
    timestamp = as.POSIXct(character()),
    symbol = character(),
    price = numeric(),
    score = numeric(),
    risk_level = character(),
    message = character(),
    stringsAsFactors = FALSE
  ))
  
  stats <- reactiveValues(
    messages = 0,
    features = 0,
    predictions = 0,
    anomalies = 0,
    alerts = 0,
    last_update = Sys.time()
  )
  
  # Background data processing
  observe({
    invalidateLater(5000)
    
    isolate({
      messages <- fetch_kafka_messages()
      
      if (length(messages) > 0) {
        current_detections <- detections_data()
        current_alerts <- alerts_data()
        
        for (message in messages) {
          stats$messages <- stats$messages + 1
          
          # Transform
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
          }, error = function(e) NULL)
          
          if (is.null(data)) next
          
          # Features
          features <- tryCatch({
            result <- StreamingFeatureEngine$process(data, message$source)
            if (length(result) > 0) {
              stats$features <- stats$features + 1
              result[[1]]
            } else NULL
          }, error = function(e) NULL)
          
          if (is.null(features)) next
          
          # Predict
          detection <- tryCatch({
            if (!is.null(AnomalyDetectionModel$model)) {
              result <- AnomalyDetectionModel$score_fast(features)
              stats$predictions <- stats$predictions + 1
              result
            } else NULL
          }, error = function(e) NULL)
          
          if (!is.null(detection)) {
            # Store detection
            new_detection <- data.frame(
              timestamp = Sys.time(),
              symbol = features$symbol,
              price = features$price,
              score = detection$score,
              is_anomaly = detection$is_anomaly,
              risk_level = detection$risk_level,
              threshold = detection$threshold,
              stringsAsFactors = FALSE
            )
            
            current_detections <- rbind(current_detections, new_detection)
            
            # Alert if anomaly
            if (detection$is_anomaly) {
              stats$anomalies <- stats$anomalies + 1
              stats$alerts <- stats$alerts + 1
              
              alert <- data.frame(
                timestamp = Sys.time(),
                symbol = features$symbol,
                price = features$price,
                score = detection$score,
                risk_level = detection$risk_level,
                message = sprintf("MANIPULATION DETECTED: %s at $%.2f (Score: %.3f)",
                                 features$symbol, features$price, detection$score),
                stringsAsFactors = FALSE
              )
              
              current_alerts <- rbind(current_alerts, alert)
              
              cat(sprintf("\n🚨 ALERT: %s\n", alert$message))
            }
          }
        }
        
        # Keep last 200 detections, 100 alerts
        if (nrow(current_detections) > 200) {
          current_detections <- tail(current_detections, 200)
        }
        if (nrow(current_alerts) > 100) {
          current_alerts <- tail(current_alerts, 100)
        }
        
        detections_data(current_detections)
        alerts_data(current_alerts)
        stats$last_update <- Sys.time()
      }
    })
  })
  
  # Value boxes
  output$messages_vbox <- renderValueBox({
    valueBox(
      format(stats$messages, big.mark = ","),
      "Messages Received",
      icon = icon("envelope"),
      color = "blue"
    )
  })
  
  output$predictions_vbox <- renderValueBox({
    valueBox(
      format(stats$predictions, big.mark = ","),
      "Predictions Made",
      icon = icon("brain"),
      color = "purple"
    )
  })
  
  output$anomalies_vbox <- renderValueBox({
    valueBox(
      format(stats$anomalies, big.mark = ","),
      "Anomalies Detected",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
  })
  
  output$rate_vbox <- renderValueBox({
    rate <- if (stats$predictions > 0) (stats$anomalies / stats$predictions * 100) else 0
    valueBox(
      sprintf("%.1f%%", rate),
      "Detection Rate",
      icon = icon("percent"),
      color = "orange"
    )
  })
  
  # Anomaly chart
  output$anomaly_chart <- renderPlotly({
    df <- detections_data()
    
    if (nrow(df) > 0) {
      df$color <- ifelse(df$is_anomaly, "#ff4444", "#00ff00")
      df$size <- ifelse(df$is_anomaly, 12, 6)
      
      plot_ly(df, x = ~timestamp, y = ~score) %>%
        add_trace(type = 'scatter', mode = 'lines+markers',
                 marker = list(size = ~size, color = ~color, line = list(color = '#ffffff', width = 1)),
                 line = list(color = '#00c0ef', width = 2),
                 text = ~paste0("<b>", symbol, "</b><br>",
                               "Score: ", round(score, 4), "<br>",
                               "Price: $", round(price, 2), "<br>",
                               "Risk: ", risk_level),
                 hoverinfo = 'text',
                 name = 'Anomaly Score') %>%
        add_trace(y = ~threshold, type = 'scatter', mode = 'lines',
                 line = list(color = '#ff0000', dash = 'dash', width = 2),
                 name = 'Threshold',
                 hoverinfo = 'skip') %>%
        layout(
          plot_bgcolor = '#0f0f0f',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff', family = 'Arial', size = 12),
          xaxis = list(
            title = "Time",
            gridcolor = '#333333',
            showgrid = TRUE,
            zeroline = FALSE
          ),
          yaxis = list(
            title = "Anomaly Score",
            gridcolor = '#333333',
            showgrid = TRUE,
            zeroline = FALSE
          ),
          legend = list(
            bgcolor = 'rgba(0,0,0,0.5)',
            bordercolor = '#333333',
            borderwidth = 1
          ),
          hovermode = 'closest'
        )
    } else {
      plot_ly() %>%
        layout(
          plot_bgcolor = '#0f0f0f',
          paper_bgcolor = '#1a1a1a',
          annotations = list(list(
            x = 0.5, y = 0.5,
            text = "Waiting for real-time data...<br>System is processing Kafka stream",
            showarrow = FALSE,
            font = list(color = '#666666', size = 18)
          ))
        )
    }
  })
  
  # Detections table
  output$detections_table <- renderDT({
    df <- tail(detections_data(), 30)
    if (nrow(df) > 0) {
      display <- df[, c("timestamp", "symbol", "price", "score", "risk_level", "is_anomaly")]
      display$timestamp <- format(display$timestamp, "%H:%M:%S")
      display$score <- round(display$score, 4)
      display$price <- sprintf("$%.2f", display$price)
      names(display) <- c("Time", "Symbol", "Price", "Score", "Risk", "Anomaly")
      
      datatable(
        display,
        options = list(
          pageLength = 15,
          dom = 't',
          ordering = FALSE,
          scrollY = '350px',
          scrollCollapse = TRUE
        ),
        rownames = FALSE,
        class = 'cell-border stripe'
      ) %>%
        formatStyle(
          'Anomaly',
          target = 'row',
          backgroundColor = styleEqual(c(TRUE, FALSE), c('#ff4444', 'transparent'))
        )
    }
  })
  
  # Alerts table
  output$alerts_table <- renderDT({
    df <- alerts_data()
    if (nrow(df) > 0) {
      display <- df[order(df$timestamp, decreasing = TRUE), ]
      display$timestamp <- format(display$timestamp, "%Y-%m-%d %H:%M:%S")
      display$score <- round(display$score, 4)
      display$price <- sprintf("$%.2f", display$price)
      names(display) <- c("Timestamp", "Symbol", "Price", "Score", "Risk Level", "Alert Message")
      
      datatable(
        display,
        options = list(pageLength = 20, scrollY = '500px'),
        rownames = FALSE,
        class = 'cell-border stripe hover'
      )
    }
  })
  
  # System status
  output$system_status <- renderUI({
    HTML(paste0(
      "<p style='margin: 5px 0;'><b>Messages:</b> ", format(stats$messages, big.mark = ","), "</p>",
      "<p style='margin: 5px 0;'><b>Predictions:</b> ", format(stats$predictions, big.mark = ","), "</p>",
      "<p style='margin: 5px 0;'><b>Anomalies:</b> ", format(stats$anomalies, big.mark = ","), "</p>",
      "<p style='margin: 5px 0;'><b>Alerts:</b> ", format(stats$alerts, big.mark = ","), "</p>",
      "<hr style='border-color: #333;'>",
      "<p style='margin: 5px 0; font-size: 11px;'><b>Last Update:</b><br/>",
      format(stats$last_update, "%H:%M:%S"), "</p>"
    ))
  })
  
  # Detection stats
  output$detection_stats <- renderUI({
    df <- detections_data()
    if (nrow(df) > 0) {
      high_risk <- sum(df$risk_level == "HIGH")
      medium_risk <- sum(df$risk_level == "MEDIUM")
      low_risk <- sum(df$risk_level == "LOW")
      avg_score <- mean(df$score)
      
      HTML(paste0(
        "<h4 style='color: #00c0ef; margin-top: 0;'>Risk Distribution</h4>",
        "<div style='margin: 20px 0;'>",
        "<p style='font-size: 24px; color: #ff4444; margin: 10px 0;'>",
        "<b>HIGH:</b> ", high_risk, "</p>",
        "<p style='font-size: 24px; color: #ff9900; margin: 10px 0;'>",
        "<b>MEDIUM:</b> ", medium_risk, "</p>",
        "<p style='font-size: 24px; color: #00ff00; margin: 10px 0;'>",
        "<b>LOW:</b> ", low_risk, "</p>",
        "</div>",
        "<hr style='border-color: #333;'>",
        "<p style='margin: 10px 0;'><b>Average Score:</b> ", sprintf("%.4f", avg_score), "</p>",
        "<p style='margin: 10px 0;'><b>Total Detections:</b> ", nrow(df), "</p>"
      ))
    } else {
      HTML("<p style='color: #666; text-align: center; padding: 50px 0;'>No data yet</p>")
    }
  })
  
  # Model info
  output$model_info <- renderUI({
    info <- AnomalyDetectionModel$get_info()
    if (!is.null(info)) {
      HTML(paste0(
        "<h4 style='color: #00c0ef;'>ML Model Configuration</h4>",
        "<p><b>Algorithm:</b> Isolation Forest</p>",
        "<p><b>Features:</b> ", info$n_features, "</p>",
        "<p><b>Threshold:</b> ", sprintf("%.4f", info$threshold), "</p>",
        "<p><b>Adaptive:</b> ", ifelse(info$adaptive, "Yes", "No"), "</p>",
        "<p><b>Score History:</b> ", info$score_history_size, " records</p>"
      ))
    } else {
      HTML("<p>Model not loaded</p>")
    }
  })
}

cat("✅ Professional dashboard ready\n")
cat("🌐 Starting on port 9999...\n\n")

shinyApp(ui, server)
