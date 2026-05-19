#!/usr/bin/env Rscript
# LIVE KAFKA-INTEGRATED DASHBOARD
# Real-time data from Kafka producer

library(shiny)
library(shinydashboard)
library(plotly)
library(jsonlite)

cat("\n🚀 Starting Live Kafka Dashboard...\n")
cat("📡 Connecting to Kafka at localhost:9092\n\n")

# Function to fetch from Kafka
fetch_kafka_data <- function(max_messages = 20) {
  tryCatch({
    cmd <- sprintf("python3 kafka_consumer_bridge.py market_data_crypto %d 2>&1", max_messages)
    result <- system(cmd, intern = TRUE, timeout = 3)
    
    if (length(result) > 0) {
      parsed <- lapply(result, function(line) {
        if (nchar(line) > 0 && grepl("^\\{", line)) {
          tryCatch({
            msg <- fromJSON(line)
            data.frame(
              time = as.POSIXct(msg$timestamp, format = "%Y-%m-%dT%H:%M:%OS"),
              symbol = as.character(msg$symbol),
              price = as.numeric(msg$price),
              volume = as.numeric(msg$volume),
              change = as.numeric(msg$change_pct),
              high = as.numeric(msg$day_high),
              low = as.numeric(msg$day_low),
              stringsAsFactors = FALSE
            )
          }, error = function(e) NULL)
        } else {
          NULL
        }
      })
      
      data <- do.call(rbind, Filter(Negate(is.null), parsed))
      if (!is.null(data) && nrow(data) > 0) {
        cat(sprintf("[%s] ✓ Fetched %d records\n", format(Sys.time(), "%H:%M:%S"), nrow(data)))
        return(data)
      }
    }
    return(NULL)
  }, error = function(e) {
    cat(sprintf("[%s] ✗ Kafka error: %s\n", format(Sys.time(), "%H:%M:%S"), e$message))
    return(NULL)
  })
}

# Generate order book
generate_order_book <- function(price) {
  spread <- price * 0.0002
  bids <- data.frame(
    price = seq(price - spread * 10, price - spread, length.out = 15),
    volume = abs(rnorm(15, 1500, 500)),
    side = "bid"
  )
  asks <- data.frame(
    price = seq(price + spread, price + spread * 10, length.out = 15),
    volume = abs(rnorm(15, 1500, 500)),
    side = "ask"
  )
  rbind(bids, asks)
}

ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "🚀 Live Market Monitor", titleWidth = 300),
  dashboardSidebar(
    width = 250,
    selectInput("symbol", "Asset:", 
                choices = c("BTCUSDT", "ETHUSDT", "BNBUSDT"),
                selected = "BTCUSDT"),
    sliderInput("refresh", "Refresh (sec):", min = 3, max = 15, value = 5),
    hr(),
    div(style = "padding: 15px; color: #00c0ef;",
        h4("System Status"),
        textOutput("status"))
  ),
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #0a0a0a; }
      .box { background-color: #1a1a1a; border-top: 3px solid #00c0ef; }
      .box-header { color: #00c0ef; font-weight: bold; }
      .small-box { background-color: #1a1a1a !important; }
      .small-box h3, .small-box p { color: #ffffff !important; }
    "))),
    
    fluidRow(
      valueBoxOutput("price_box", width = 3),
      valueBoxOutput("change_box", width = 3),
      valueBoxOutput("volume_box", width = 3),
      valueBoxOutput("count_box", width = 3)
    ),
    
    fluidRow(
      box(title = "📈 Live Price Chart", status = "primary", solidHeader = TRUE,
          width = 8, height = 500,
          plotlyOutput("price_chart", height = 450)),
      box(title = "📊 Order Book", status = "info", solidHeader = TRUE,
          width = 4, height = 500,
          plotlyOutput("order_book", height = 450))
    ),
    
    fluidRow(
      box(title = "💹 Trade Flow", status = "success", solidHeader = TRUE,
          width = 6, height = 400,
          plotlyOutput("trade_flow", height = 350)),
      box(title = "📋 Live Data Stream", status = "warning", solidHeader = TRUE,
          width = 6, height = 400,
          div(style = "height: 330px; overflow-y: auto; font-family: monospace; font-size: 11px; color: #00ff00; background: #000; padding: 10px;",
              verbatimTextOutput("data_stream")))
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive values
  market_data <- reactiveVal(data.frame())
  fetch_count <- reactiveVal(0)
  
  # Auto-refresh from Kafka
  observe({
    invalidateLater(input$refresh * 1000)
    
    new_data <- fetch_kafka_data(20)
    
    if (!is.null(new_data) && nrow(new_data) > 0) {
      current <- market_data()
      updated <- rbind(current, new_data)
      if (nrow(updated) > 500) updated <- tail(updated, 500)
      market_data(updated)
      fetch_count(fetch_count() + 1)
    }
  })
  
  # Filter by symbol
  filtered_data <- reactive({
    df <- market_data()
    if (nrow(df) > 0) {
      df[df$symbol == input$symbol, ]
    } else {
      df
    }
  })
  
  # Value boxes
  output$price_box <- renderValueBox({
    df <- filtered_data()
    if (nrow(df) > 0) {
      latest <- tail(df, 1)
      valueBox(sprintf("$%.2f", latest$price), paste(input$symbol, "Price"),
               icon = icon("dollar-sign"), color = "green")
    } else {
      valueBox("Loading...", "Price", icon = icon("dollar-sign"), color = "blue")
    }
  })
  
  output$change_box <- renderValueBox({
    df <- filtered_data()
    if (nrow(df) > 0) {
      latest <- tail(df, 1)
      col <- if (latest$change >= 0) "green" else "red"
      valueBox(sprintf("%+.2f%%", latest$change), "24h Change",
               icon = icon("chart-line"), color = col)
    } else {
      valueBox("--", "Change", icon = icon("chart-line"), color = "blue")
    }
  })
  
  output$volume_box <- renderValueBox({
    df <- filtered_data()
    if (nrow(df) > 0) {
      latest <- tail(df, 1)
      valueBox(sprintf("%.1fM", latest$volume / 1e6), "Volume",
               icon = icon("chart-bar"), color = "purple")
    } else {
      valueBox("--", "Volume", icon = icon("chart-bar"), color = "blue")
    }
  })
  
  output$count_box <- renderValueBox({
    valueBox(nrow(market_data()), "Total Records",
             icon = icon("database"), color = "orange")
  })
  
  # Price chart
  output$price_chart <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) > 0) {
      plot_ly(df, x = ~time, y = ~price, type = 'scatter', mode = 'lines+markers',
              line = list(color = '#00c0ef', width = 2),
              marker = list(size = 6, color = '#00c0ef')) %>%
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
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a',
               annotations = list(list(x = 0.5, y = 0.5, 
                                      text = "Waiting for Kafka data...",
                                      showarrow = FALSE, 
                                      font = list(color = '#666666', size = 16))))
    }
  })
  
  # Order book
  output$order_book <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) > 0) {
      latest_price <- tail(df$price, 1)
      ob <- generate_order_book(latest_price)
      bids <- ob[ob$side == "bid", ]
      asks <- ob[ob$side == "ask", ]
      
      plot_ly() %>%
        add_bars(data = bids, x = ~volume, y = ~price, orientation = 'h',
                name = "Bids", marker = list(color = '#00ff00')) %>%
        add_bars(data = asks, x = ~-volume, y = ~price, orientation = 'h',
                name = "Asks", marker = list(color = '#ff0000')) %>%
        layout(
          plot_bgcolor = '#0a0a0a',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff', size = 10),
          xaxis = list(title = "Volume", gridcolor = '#333333'),
          yaxis = list(title = "Price", gridcolor = '#333333'),
          barmode = 'overlay',
          showlegend = TRUE,
          margin = list(l = 60, r = 20, t = 20, b = 40)
        )
    } else {
      plot_ly() %>%
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a')
    }
  })
  
  # Trade flow
  output$trade_flow <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) >= 2) {
      df$side <- ifelse(df$change > 0, "buy", "sell")
      df$size <- abs(df$volume) / 1e6
      
      plot_ly(df, x = ~time, y = ~price, type = 'scatter', mode = 'markers',
              marker = list(
                size = ~size * 5,
                color = ~ifelse(side == "buy", '#00ff00', '#ff0000'),
                opacity = 0.7
              ),
              text = ~paste('Price: $', round(price, 2), '<br>Volume:', round(size, 2), 'M'),
              hoverinfo = 'text') %>%
        layout(
          plot_bgcolor = '#0a0a0a',
          paper_bgcolor = '#1a1a1a',
          font = list(color = '#ffffff', size = 10),
          xaxis = list(title = "Time", gridcolor = '#333333'),
          yaxis = list(title = "Price", gridcolor = '#333333'),
          margin = list(l = 60, r = 20, t = 20, b = 40)
        )
    } else {
      plot_ly() %>%
        layout(plot_bgcolor = '#0a0a0a', paper_bgcolor = '#1a1a1a')
    }
  })
  
  # Data stream
  output$data_stream <- renderText({
    df <- tail(market_data(), 20)
    if (nrow(df) > 0) {
      paste(apply(df, 1, function(row) {
        sprintf("[%s] %s: $%.2f | Vol: %.1fM | Chg: %+.2f%%",
                format(as.POSIXct(row["time"]), "%H:%M:%S"),
                row["symbol"],
                as.numeric(row["price"]),
                as.numeric(row["volume"]) / 1e6,
                as.numeric(row["change"]))
      }), collapse = "\n")
    } else {
      "Connecting to Kafka...\nWaiting for data stream..."
    }
  })
  
  # Status
  output$status <- renderText({
    paste(
      sprintf("📊 Records: %d", nrow(market_data())),
      sprintf("🔄 Fetches: %d", fetch_count()),
      sprintf("🕐 Updated: %s", format(Sys.time(), "%H:%M:%S")),
      sep = "\n"
    )
  })
}

cat("✅ Dashboard ready\n")
cat("🌐 Open in browser: http://localhost:3838\n\n")

shinyApp(ui, server)
