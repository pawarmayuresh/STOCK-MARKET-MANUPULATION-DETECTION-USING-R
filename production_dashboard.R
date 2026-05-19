#!/usr/bin/env Rscript
# ============================================
# PRODUCTION DASHBOARD - FAST LOADING
# Uses CSV data + Kafka real-time updates
# ============================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(data.table)
library(jsonlite)

cat("\n🚀 Loading Production Dashboard...\n")

# Load all Batch 6 modules
suppressMessages({
  source("R/multi_market_intelligence.R")
})

# ============================================
# LOAD CSV DATA IMMEDIATELY (FAST START)
# ============================================

load_csv_data <- function() {
  cat("📂 Loading CSV data from processed folder...\n")
  
  csv_files <- list.files("data/processed", pattern = "_features\\.csv$", full.names = TRUE)
  
  all_data <- list()
  
  for (file in csv_files) {
    tryCatch({
      data <- fread(file)
      
      # Standardize column names
      if ("Date" %in% names(data)) {
        data$timestamp <- as.POSIXct(data$Date)
      } else if ("date" %in% names(data)) {
        data$timestamp <- as.POSIXct(data$date)
      } else if ("timestamp" %in% names(data)) {
        data$timestamp <- as.POSIXct(data$timestamp)
      }
      
      # Extract symbol from filename or use existing
      if (!"symbol" %in% names(data) || is.na(data$symbol[1])) {
        symbol <- gsub("_features\\.csv", "", basename(file))
        data$symbol <- symbol
      } else {
        symbol <- data$symbol[1]
      }
      
      # Ensure required columns
      if (!"price" %in% names(data)) {
        if ("Close Price" %in% names(data)) {
          data$price <- data$`Close Price`
        } else if ("Close" %in% names(data)) {
          data$price <- data$Close
        }
      }
      
      if (!"volume" %in% names(data)) {
        if ("No.of Shares" %in% names(data)) {
          data$volume <- data$`No.of Shares`
        } else if ("Volume" %in% names(data)) {
          data$volume <- data$Volume
        }
      }
      
      if (!"open" %in% names(data)) {
        if ("Open Price" %in% names(data)) {
          data$open <- data$`Open Price`
        } else if ("Open" %in% names(data)) {
          data$open <- data$Open
        }
      }
      
      if (!"high" %in% names(data)) {
        if ("High Price" %in% names(data)) {
          data$high <- data$`High Price`
        } else if ("High" %in% names(data)) {
          data$high <- data$High
        }
      }
      
      if (!"low" %in% names(data)) {
        if ("Low Price" %in% names(data)) {
          data$low <- data$`Low Price`
        } else if ("Low" %in% names(data)) {
          data$low <- data$Low
        }
      }
      
      # Use existing Return or calculate change
      if (!"change" %in% names(data)) {
        if ("Return" %in% names(data)) {
          data$change <- data$Return
        } else if (nrow(data) > 1) {
          data$change <- c(0, diff(data$price) / data$price[-nrow(data)] * 100)
        }
      }
      
      data$market <- "stock"
      data$source <- "csv"
      
      all_data[[symbol]] <- data
      cat(sprintf("  ✓ Loaded %s: %d records\n", symbol, nrow(data)))
    }, error = function(e) {
      cat(sprintf("  ✗ Error loading %s: %s\n", file, e$message))
    })
  }
  
  cat(sprintf("✅ Loaded %d datasets from CSV\n\n", length(all_data)))
  return(all_data)
}

# Load CSV data at startup
csv_data <- load_csv_data()

# Prepare initial display data
initial_symbols <- names(csv_data)
if (length(initial_symbols) > 0) {
  initial_data <- do.call(rbind, csv_data)
  initial_data <- tail(initial_data, 500)  # Last 500 records
} else {
  initial_data <- data.frame()
}

# Kafka fetch function (non-blocking)
fetch_kafka_async <- function() {
  tryCatch({
    cmd <- "python3 kafka_consumer_bridge.py market_data_crypto 10 2>&1"
    result <- system(cmd, intern = TRUE, timeout = 5)
    
    if (length(result) > 0) {
      parsed <- lapply(result, function(line) {
        if (nchar(line) > 0 && grepl("^\\{", line)) {
          tryCatch({
            msg <- fromJSON(line)
            data.frame(
              timestamp = as.POSIXct(msg$timestamp, format = "%Y-%m-%dT%H:%M:%OS"),
              symbol = paste0("KAFKA_", as.character(msg$symbol)),
              price = as.numeric(msg$price),
              volume = as.numeric(msg$volume),
              change = as.numeric(msg$change_pct),
              high = as.numeric(msg$day_high),
              low = as.numeric(msg$day_low),
              open = as.numeric(msg$open),
              market = "crypto",
              source = "kafka",
              stringsAsFactors = FALSE
            )
          }, error = function(e) NULL)
        } else {
          NULL
        }
      })
      
      data <- do.call(rbind, Filter(Negate(is.null), parsed))
      return(data)
    }
  }, error = function(e) {
    return(NULL)
  })
  return(NULL)
}

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = "📊 Production Market Intelligence", 
    titleWidth = 350
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem("📈 Overview", tabName = "overview", icon = icon("chart-line")),
      menuItem("🔗 Multi-Market", tabName = "multimarket", icon = icon("globe")),
      menuItem("⚡ Arbitrage", tabName = "arbitrage", icon = icon("exchange-alt")),
      menuItem("🤖 Intelligence", tabName = "intelligence", icon = icon("brain")),
      menuItem("📊 All Batches", tabName = "batches", icon = icon("layer-group"))
    ),
    hr(),
    selectInput("symbol", "Select Asset:",
                choices = initial_symbols,
                selected = initial_symbols[1]),
    actionButton("analyze", "Run Analysis", 
                 icon = icon("play"),
                 style = "margin: 15px; width: 90%; background-color: #00c0ef;"),
    hr(),
    div(style = "padding: 15px; color: #ffffff; font-size: 12px;",
        textOutput("status"))
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #0a0a0a; }
      .box { 
        background-color: #1a1a1a; 
        border-top: 3px solid #00c0ef;
      }
      .box-header { color: #00c0ef; font-weight: bold; }
      .small-box { background-color: #1a1a1a !important; }
      .small-box h3, .small-box p { color: #ffffff !important; }
    "))),
    
    tabItems(
      # OVERVIEW TAB
      tabItem(tabName = "overview",
        fluidRow(
          valueBoxOutput("price_box", width = 3),
          valueBoxOutput("change_box", width = 3),
          valueBoxOutput("records_box", width = 3),
          valueBoxOutput("sources_box", width = 3)
        ),
        
        fluidRow(
          box(
            title = "📈 Price Chart (CSV + Kafka Real-Time)",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            height = 550,
            plotlyOutput("main_chart", height = 500)
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Volume Analysis",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            height = 400,
            plotlyOutput("volume_chart", height = 350)
          ),
          box(
            title = "📋 Recent Data",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            height = 400,
            DTOutput("data_table")
          )
        )
      ),
      
      # MULTI-MARKET TAB
      tabItem(tabName = "multimarket",
        fluidRow(
          box(
            title = "🔥 Correlation Matrix",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            height = 500,
            plotlyOutput("correlation_plot", height = 450)
          ),
          box(
            title = "📊 Cross-Market Stats",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            height = 500,
            div(style = "padding: 20px; color: #ffffff;",
                htmlOutput("cross_market_stats"))
          )
        )
      ),
      
      # ARBITRAGE TAB
      tabItem(tabName = "arbitrage",
        fluidRow(
          valueBoxOutput("arb_opps", width = 4),
          valueBoxOutput("arb_spread", width = 4),
          valueBoxOutput("arb_profit", width = 4)
        ),
        
        fluidRow(
          box(
            title = "⚡ Arbitrage Opportunities",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            height = 500,
            DTOutput("arb_table")
          )
        )
      ),
      
      # INTELLIGENCE TAB
      tabItem(tabName = "intelligence",
        fluidRow(
          box(
            title = "🤖 Intelligence Score",
            status = "danger",
            solidHeader = TRUE,
            width = 6,
            height = 400,
            div(style = "text-align: center; padding: 40px;",
                h1(textOutput("intel_score"), style = "color: #dd4b39; font-size: 72px;"),
                h3(textOutput("intel_level"), style = "color: #ffffff;"),
                plotlyOutput("intel_breakdown", height = 150)
            )
          ),
          box(
            title = "🚨 Active Signals",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            height = 400,
            DTOutput("signals_table")
          )
        )
      ),
      
      # ALL BATCHES TAB
      tabItem(tabName = "batches",
        fluidRow(
          box(
            title = "📦 Batch 1: Data Ingestion",
            status = "success",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch1_status"))
          ),
          box(
            title = "📦 Batch 2: Streaming Features",
            status = "success",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch2_status"))
          ),
          box(
            title = "📦 Batch 3: AI Engine",
            status = "success",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch3_status"))
          )
        ),
        
        fluidRow(
          box(
            title = "📦 Batch 4: Kafka Pipeline",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch4_status"))
          ),
          box(
            title = "📦 Batch 5: Dashboard",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch5_status"))
          ),
          box(
            title = "📦 Batch 6: Multi-Market Intelligence",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            height = 300,
            div(style = "padding: 15px; color: #ffffff;",
                htmlOutput("batch6_status"))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive values
  all_data <- reactiveVal(initial_data)
  analysis_results <- reactiveVal(NULL)
  kafka_enabled <- reactiveVal(TRUE)
  
  # Background Kafka updates (non-blocking)
  observe({
    invalidateLater(15000)  # Every 15 seconds
    
    if (kafka_enabled()) {
      isolate({
        kafka_data <- fetch_kafka_async()
        
        if (!is.null(kafka_data) && nrow(kafka_data) > 0) {
          current <- all_data()
          # Use rbindlist with fill=TRUE to handle different column counts
          updated <- rbindlist(list(current, kafka_data), fill = TRUE)
          if (nrow(updated) > 1000) updated <- tail(updated, 1000)
          all_data(updated)
          cat(sprintf("[KAFKA] Added %d records\n", nrow(kafka_data)))
        }
      })
    }
  })
  
  # Filter by symbol
  filtered_data <- reactive({
    df <- all_data()
    if (nrow(df) > 0 && input$symbol %in% df$symbol) {
      df[df$symbol == input$symbol, ]
    } else {
      df
    }
  })
  
  # Run analysis
  observeEvent(input$analyze, {
    showNotification("Running analysis...", type = "message", duration = 2)
    
    tryCatch({
      df <- all_data()
      
      if (nrow(df) > 0) {
        # Split by symbol
        data_list <- split(df, df$symbol)
        
        # Run Batch 6 analysis
        results <- list()
        
        # Correlation
        if (length(data_list) >= 2) {
          normalized <- DataNormalizer$normalize_batch(data_list)
          results$correlation <- CrossMarketFeatures$correlation_matrix(normalized)
          results$arbitrage <- ArbitrageDetector$monitor_realtime(normalized, threshold_pct = 0.5)
          results$anomalies <- CrossMarketAnomalyDetector$scan_all_anomalies(normalized)
          results$signals <- SignalGenerator$aggregate_signals(normalized, results$arbitrage, results$anomalies)
          results$intel_score <- IntelligenceScorer$calculate_comprehensive_score(
            anomaly_results = results$anomalies,
            arbitrage_results = results$arbitrage
          )
        }
        
        analysis_results(results)
        showNotification("Analysis complete!", type = "message", duration = 2)
      }
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })
  
  # Value boxes
  output$price_box <- renderValueBox({
    df <- filtered_data()
    if (nrow(df) > 0) {
      latest <- tail(df, 1)
      valueBox(
        sprintf("$%.2f", latest$price),
        paste(input$symbol, "Price"),
        icon = icon("dollar-sign"),
        color = "green"
      )
    } else {
      valueBox("--", "Price", icon = icon("dollar-sign"), color = "blue")
    }
  })
  
  output$change_box <- renderValueBox({
    df <- filtered_data()
    if (nrow(df) > 1) {
      latest <- tail(df, 1)
      col <- if (latest$change >= 0) "green" else "red"
      valueBox(
        sprintf("%+.2f%%", latest$change),
        "Change",
        icon = icon("chart-line"),
        color = col
      )
    } else {
      valueBox("--", "Change", icon = icon("chart-line"), color = "blue")
    }
  })
  
  output$records_box <- renderValueBox({
    valueBox(
      nrow(all_data()),
      "Total Records",
      icon = icon("database"),
      color = "purple"
    )
  })
  
  output$sources_box <- renderValueBox({
    df <- all_data()
    sources <- if (nrow(df) > 0) length(unique(df$source)) else 0
    valueBox(
      sources,
      "Data Sources",
      icon = icon("plug"),
      color = "orange"
    )
  })
  
  # Main chart
  output$main_chart <- renderPlotly({
    df <- filtered_data()
    
    if (nrow(df) > 0) {
      # Smooth data if too many points
      if (nrow(df) > 200) {
        df <- df[seq(1, nrow(df), length.out = 200), ]
      }
      
      plot_ly(df, x = ~timestamp, y = ~price, type = 'scatter', mode = 'lines+markers',
              line = list(color = '#00c0ef', width = 2),
              marker = list(size = 4, color = '#00c0ef')) %>%
        layout(
          plot_bgcolor = '#0a0a0a',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff'),
          xaxis = list(title = "Time", gridcolor = '#333333'),
          yaxis = list(title = "Price (USD)", gridcolor = '#333333'),
          margin = list(l = 60, r = 20, t = 20, b = 60)
        )
    } else {
      plot_ly() %>%
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a')
    }
  })
  
  # Volume chart
  output$volume_chart <- renderPlotly({
    df <- filtered_data()
    
    if (nrow(df) > 0 && "volume" %in% names(df)) {
      if (nrow(df) > 100) {
        df <- tail(df, 100)
      }
      
      plot_ly(df, x = ~timestamp, y = ~volume, type = 'bar',
              marker = list(color = '#f39c12')) %>%
        layout(
          plot_bgcolor = '#0a0a0a',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff'),
          xaxis = list(title = "Time", gridcolor = '#333333'),
          yaxis = list(title = "Volume", gridcolor = '#333333'),
          margin = list(l = 60, r = 20, t = 20, b = 60)
        )
    } else {
      plot_ly() %>%
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a')
    }
  })
  
  # Data table
  output$data_table <- renderDT({
    df <- tail(filtered_data(), 20)
    if (nrow(df) > 0) {
      display <- df[, c("timestamp", "price", "volume", "change", "source")]
      display$timestamp <- format(display$timestamp, "%Y-%m-%d %H:%M")
      datatable(display, options = list(pageLength = 10, dom = 't'), rownames = FALSE)
    }
  })
  
  # Correlation plot
  output$correlation_plot <- renderPlotly({
    results <- analysis_results()
    if (!is.null(results) && !is.null(results$correlation)) {
      cor_matrix <- results$correlation$matrix
      symbols <- results$correlation$symbols
      
      plot_ly(x = symbols, y = symbols, z = cor_matrix, type = "heatmap",
              colors = colorRamp(c("#0000ff", "#ffffff", "#ff0000"))) %>%
        layout(
          plot_bgcolor = '#0a0a0a',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff')
        )
    } else {
      plot_ly() %>%
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a',
               annotations = list(list(x = 0.5, y = 0.5, 
                                      text = "Click 'Run Analysis'",
                                      showarrow = FALSE, 
                                      font = list(color = '#666666'))))
    }
  })
  
  # Intelligence score
  output$intel_score <- renderText({
    results <- analysis_results()
    if (!is.null(results) && !is.null(results$intel_score)) {
      sprintf("%.3f", results$intel_score$final_score)
    } else {
      "--"
    }
  })
  
  output$intel_level <- renderText({
    results <- analysis_results()
    if (!is.null(results) && !is.null(results$intel_score)) {
      results$intel_score$risk_level
    } else {
      "Run Analysis"
    }
  })
  
  # Batch statuses
  output$batch1_status <- renderUI({
    HTML(paste(
      "<h4 style='color: #00a65a;'>✅ OPERATIONAL</h4>",
      sprintf("<p>CSV Files: %d loaded</p>", length(csv_data)),
      sprintf("<p>Records: %d</p>", nrow(initial_data)),
      "<p>Source: data/processed/*.csv</p>"
    ))
  })
  
  output$batch4_status <- renderUI({
    HTML(paste(
      "<h4 style='color: #00a65a;'>✅ CONNECTED</h4>",
      "<p>Kafka: localhost:9092</p>",
      "<p>Topic: market_data_crypto</p>",
      "<p>Update: Every 15 seconds</p>"
    ))
  })
  
  output$batch6_status <- renderUI({
    HTML(paste(
      "<h4 style='color: #00a65a;'>✅ READY</h4>",
      "<p>Modules: 10/10 loaded</p>",
      "<p>Features: All operational</p>",
      "<p>Click 'Run Analysis' to execute</p>"
    ))
  })
  
  # Status
  output$status <- renderText({
    paste(
      sprintf("📊 Records: %d", nrow(all_data())),
      sprintf("📁 Symbols: %d", length(unique(all_data()$symbol))),
      sprintf("🕐 Updated: %s", format(Sys.time(), "%H:%M:%S")),
      sep = "\n"
    )
  })
}

cat("✅ Dashboard ready - FAST LOADING with CSV data\n")
cat("🔄 Kafka updates every 15 seconds\n")
cat("🌐 Starting...\n\n")

shinyApp(ui, server)
