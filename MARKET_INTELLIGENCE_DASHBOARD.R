#!/usr/bin/env Rscript
# ============================================
# MARKET INTELLIGENCE DASHBOARD
# Candlesticks + All 10 Manipulation Factors
# + AI Agent with Stake Recommendations
# ============================================

suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(plotly)
  library(DT); library(data.table); library(jsonlite); library(xgboost)
})

source("R/manipulation_features.R")
source("R/ai_agent.R")
source("R/realtime_pipeline.R")

cat("\n╔════════════════════════════════════════════════════════════╗\n")
cat("║  MARKET INTELLIGENCE DASHBOARD                             ║\n")
cat("║  Candlesticks + AI Agent + Manipulation Detection          ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

RealtimePipeline$init()

# Boot: load initial Kafka data
cmd     <- "python3 kafka_live_consumer.py market_data_crypto 200 2>/dev/null"
raw_out <- system(cmd, intern=TRUE, timeout=8)

boot_dt <- data.table(
  timestamp  = as.POSIXct(character(0)),
  symbol     = character(0),
  open       = numeric(0),
  high       = numeric(0),
  low        = numeric(0),
  close      = numeric(0),
  volume     = numeric(0),
  change_pct = numeric(0)
)
if (length(raw_out) > 0) {
  rows <- lapply(raw_out, function(l) {
    m <- tryCatch(fromJSON(l), error=function(e) NULL)
    if (is.null(m)) return(NULL)
    data.table(
      timestamp  = as.POSIXct(m$timestamp, format="%Y-%m-%dT%H:%M:%OS"),
      symbol     = m$symbol,
      open       = as.numeric(m$open),
      high       = as.numeric(m$day_high),
      low        = as.numeric(m$day_low),
      close      = as.numeric(m$price),
      volume     = as.numeric(m$volume),
      change_pct = as.numeric(m$change_pct)
    )
  })
  boot_dt <- rbindlist(Filter(Negate(is.null), rows), fill=TRUE)
  RealtimePipeline$update_buffer(boot_dt[, .(timestamp, symbol,
    price=close, volume, change_pct, day_high=high, day_low=low, open)])
}

cat(sprintf("✓ Boot: %d records | %d symbols\n\n", nrow(boot_dt), length(unique(boot_dt$symbol))))

# ── Colours ──────────────────────────────────────────────────
C_BG    <- "#0d1117"; C_PANEL <- "#161b22"; C_GRID  <- "#30363d"
C_TEXT  <- "#c9d1d9"; C_DIM   <- "#8b949e"
C_UP    <- "#3fb950"; C_DOWN  <- "#f85149"
C_BLUE  <- "#58a6ff"; C_WARN  <- "#d29922"
C_PURP  <- "#bc8cff"; C_ORNG  <- "#ffa657"

dl <- function(p, title="") p %>% layout(
  title=list(text=title, font=list(color="#f0f6fc",size=13)),
  paper_bgcolor=C_BG, plot_bgcolor=C_PANEL,
  font=list(color=C_DIM),
  xaxis=list(gridcolor=C_GRID, zerolinecolor=C_GRID),
  yaxis=list(gridcolor=C_GRID, zerolinecolor=C_GRID),
  legend=list(bgcolor=C_PANEL, font=list(color=C_TEXT))
)

# ── UI ───────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title="🤖 AI Market Intelligence — Manipulation Detection", titleWidth=520),

  dashboardSidebar(width=270,
    sidebarMenu(
      menuItem("🕯️ Live Candlesticks",  tabName="candles",  icon=icon("chart-bar")),
      menuItem("🤖 AI Agent",           tabName="agent",    icon=icon("robot")),
      menuItem("🚨 Manipulation Radar", tabName="radar",    icon=icon("radiation")),
      menuItem("📊 Factor Analysis",    tabName="factors",  icon=icon("microscope")),
      menuItem("📈 Signals & Alerts",   tabName="signals",  icon=icon("bell")),
      menuItem("📋 Decision History",   tabName="history",  icon=icon("history"))
    ),
    hr(),
    selectInput("sym", "Symbol:", choices=c("BTCUSDT","ETHUSDT","BNBUSDT"), selected="BTCUSDT"),
    sliderInput("candle_n", "Candles:", min=20, max=200, value=60, step=10),
    hr(),
    div(style="padding:12px;background:#161b22;margin:8px;border-radius:6px;",
        h5("🤖 AI Decision", style="color:#58a6ff;margin:0 0 6px 0;"),
        htmlOutput("sidebar_decision"))
  ),

  dashboardBody(
    tags$head(tags$style(HTML(sprintf("
      .content-wrapper,.main-sidebar,.wrapper{background:%s!important}
      .box{background:%s!important;border:1px solid %s!important;border-radius:8px!important}
      .box-header{color:#f0f6fc!important;border-bottom:1px solid %s!important}
      .small-box{background:%s!important;border:1px solid %s!important;border-radius:8px!important}
      .small-box h3,.small-box p{color:#f0f6fc!important}
      .action-BUY{color:#3fb950;font-weight:bold;font-size:18px}
      .action-SELL{color:#f85149;font-weight:bold;font-size:18px}
      .action-HOLD{color:#d29922;font-weight:bold;font-size:18px}
      .action-AVOID{color:#f85149;font-weight:bold;font-size:18px}
      .action-WATCH{color:#bc8cff;font-weight:bold;font-size:18px}
      table.dataTable{background:%s!important;color:%s!important}
      .dataTables_wrapper,.dataTables_info,.dataTables_paginate{color:%s!important}
    ", C_BG, C_PANEL, C_GRID, C_GRID, C_PANEL, C_GRID, C_PANEL, C_TEXT, C_DIM)))),

    tabItems(

      # ── CANDLESTICKS ─────────────────────────────────────────
      tabItem(tabName="candles",
        fluidRow(
          valueBoxOutput("vb_price",  3), valueBoxOutput("vb_change", 3),
          valueBoxOutput("vb_volume", 3), valueBoxOutput("vb_manip",  3)
        ),
        fluidRow(
          box(title="🕯️ Live Candlestick Chart", status="primary", solidHeader=TRUE,
              width=12, height=580,
              plotlyOutput("candlestick_chart", height=520))
        ),
        fluidRow(
          box(title="📊 Volume Bars", status="info", solidHeader=TRUE, width=6, height=300,
              plotlyOutput("volume_chart", height=240)),
          box(title="📈 RSI (14)", status="warning", solidHeader=TRUE, width=6, height=300,
              plotlyOutput("rsi_chart", height=240))
        )
      ),

      # ── AI AGENT ─────────────────────────────────────────────
      tabItem(tabName="agent",
        fluidRow(
          box(title="🤖 AI Agent Decision Panel", status="danger", solidHeader=TRUE,
              width=12,
              fluidRow(
                column(4, div(style="padding:20px;text-align:center;",
                  h2(htmlOutput("agent_action"), style="margin:0"),
                  h4(htmlOutput("agent_stake"), style="color:#c9d1d9;margin:10px 0"),
                  hr(style="border-color:#30363d"),
                  htmlOutput("agent_metrics")
                )),
                column(8,
                  h4("🧠 AI Reasoning", style="color:#58a6ff;padding:10px 0 5px 0"),
                  htmlOutput("agent_reasoning"),
                  hr(style="border-color:#30363d"),
                  h4("📊 Factor Breakdown", style="color:#58a6ff;padding:10px 0 5px 0"),
                  plotlyOutput("agent_factors", height=280)
                )
              ))
        ),
        fluidRow(
          box(title="📈 Manipulation Score Timeline", status="warning", solidHeader=TRUE,
              width=8, height=380,
              plotlyOutput("manip_timeline", height=320)),
          box(title="🎯 Risk Gauge", status="danger", solidHeader=TRUE,
              width=4, height=380,
              plotlyOutput("risk_gauge", height=320))
        )
      ),

      # ── MANIPULATION RADAR ───────────────────────────────────
      tabItem(tabName="radar",
        fluidRow(
          box(title="🕸️ Manipulation Factor Radar", status="danger", solidHeader=TRUE,
              width=6, height=500,
              plotlyOutput("radar_chart", height=440)),
          box(title="🔥 Factor Heatmap (All Symbols)", status="warning", solidHeader=TRUE,
              width=6, height=500,
              plotlyOutput("factor_heatmap", height=440))
        ),
        fluidRow(
          box(title="📊 10-Factor Score Breakdown", status="primary", solidHeader=TRUE,
              width=12, height=350,
              plotlyOutput("factor_bars", height=290))
        )
      ),

      # ── FACTOR ANALYSIS ──────────────────────────────────────
      tabItem(tabName="factors",
        fluidRow(
          box(title="💹 Price Factors", status="primary", solidHeader=TRUE, width=4, height=350,
              plotlyOutput("pf_price", height=290)),
          box(title="📦 Volume Factors", status="info", solidHeader=TRUE, width=4, height=350,
              plotlyOutput("pf_volume", height=290)),
          box(title="📐 Order Book Proxy", status="warning", solidHeader=TRUE, width=4, height=350,
              plotlyOutput("pf_orderbook", height=290))
        ),
        fluidRow(
          box(title="🔵 Behavioral Factors", status="success", solidHeader=TRUE, width=6, height=350,
              plotlyOutput("pf_behavioral", height=290)),
          box(title="📌 Statistical Factors", status="danger", solidHeader=TRUE, width=6, height=350,
              plotlyOutput("pf_statistical", height=290))
        )
      ),

      # ── SIGNALS ──────────────────────────────────────────────
      tabItem(tabName="signals",
        fluidRow(
          valueBoxOutput("sig_buy",   3), valueBoxOutput("sig_sell",  3),
          valueBoxOutput("sig_avoid", 3), valueBoxOutput("sig_hold",  3)
        ),
        fluidRow(
          box(title="🚨 Active Alerts", status="danger", solidHeader=TRUE, width=12,
              DTOutput("alerts_dt"))
        )
      ),

      # ── HISTORY ──────────────────────────────────────────────
      tabItem(tabName="history",
        fluidRow(
          box(title="📋 AI Decision History", status="info", solidHeader=TRUE, width=12,
              DTOutput("history_dt"))
        )
      )
    )
  )
)

# ── SERVER ───────────────────────────────────────────────────
server <- function(input, output, session) {

  rv <- reactiveValues(
    ohlcv    = boot_dt,
    decision = NULL,
    manip_history = data.table(),
    last_upd = Sys.time()
  )

  timer <- reactiveTimer(5000)   # 5-second refresh

  # ── Fetch + process cycle ───────────────────────────────────
  observe({
    timer()
    isolate({
      cmd <- "python3 kafka_live_consumer.py market_data_crypto 15 2>/dev/null"
      out <- system(cmd, intern=TRUE, timeout=4)
      if (length(out) == 0) return()

      rows <- lapply(out, function(l) {
        m <- tryCatch(fromJSON(l), error=function(e) NULL)
        if (is.null(m)) return(NULL)
        data.table(
          timestamp  = as.POSIXct(m$timestamp, format="%Y-%m-%dT%H:%M:%OS"),
          symbol     = m$symbol,
          open       = as.numeric(m$open),
          high       = as.numeric(m$day_high),
          low        = as.numeric(m$day_low),
          close      = as.numeric(m$price),
          volume     = as.numeric(m$volume),
          change_pct = as.numeric(m$change_pct)
        )
      })
      new_rows <- rbindlist(Filter(Negate(is.null), rows), fill=TRUE)
      if (nrow(new_rows) == 0) return()

      rv$ohlcv <- tail(rbindlist(list(rv$ohlcv, new_rows), fill=TRUE), 500)
      rv$last_upd <- Sys.time()

      # Update pipeline buffer
      RealtimePipeline$update_buffer(new_rows[, .(timestamp, symbol,
        price=close, volume, change_pct, day_high=high, day_low=low, open)])

      # Run manipulation detection + AI agent for selected symbol
      sym <- input$sym
      buf <- RealtimePipeline$buffers[[sym]]
      if (!is.null(buf) && nrow(buf) >= 10) {
        manip <- ManipulationFeatures$compute_score(buf)
        dec   <- AIAgent$decide(sym, buf, manip)

        if (!is.null(dec)) {
          rv$decision <- dec
          rv$manip_history <- rbindlist(list(rv$manip_history,
            data.table(timestamp=Sys.time(), symbol=sym,
                       score=manip$score, risk=manip$risk)), fill=TRUE)
          if (nrow(rv$manip_history) > 500)
            rv$manip_history <- tail(rv$manip_history, 500)
        }
      }
    })
  })

  # ── Helper: get OHLCV for selected symbol ───────────────────
  sym_ohlcv <- reactive({
    ohlcv <- rv$ohlcv
    if (is.null(ohlcv) || nrow(ohlcv) == 0 || !"symbol" %in% names(ohlcv))
      return(data.table())
    df <- ohlcv[symbol == input$sym]
    tail(df[order(timestamp)], input$candle_n)
  })

  # ── Value boxes ─────────────────────────────────────────────
  output$vb_price <- renderValueBox({
    df <- sym_ohlcv()
    p  <- if (nrow(df)>0) tail(df$close,1) else 0
    valueBox(sprintf("$%.2f", p), input$sym, icon=icon("dollar-sign"), color="blue")
  })
  output$vb_change <- renderValueBox({
    df  <- sym_ohlcv()
    chg <- if (nrow(df)>0) tail(df$change_pct,1) else 0
    valueBox(sprintf("%+.2f%%", chg), "24h Change",
             icon=icon(if(chg>=0)"arrow-up" else "arrow-down"),
             color=if(chg>=0)"green" else "red")
  })
  output$vb_volume <- renderValueBox({
    df <- sym_ohlcv()
    v  <- if (nrow(df)>0) tail(df$volume,1) else 0
    valueBox(sprintf("%.0f", v), "Volume", icon=icon("chart-bar"), color="yellow")
  })
  output$vb_manip <- renderValueBox({
    d <- rv$decision
    s <- if (!is.null(d)) d$manip_score else 0
    valueBox(sprintf("%.3f", s), "Manip Score",
             icon=icon("exclamation-triangle"),
             color=if(s>0.75)"red" else if(s>0.45)"orange" else "green")
  })

  # ── Candlestick chart ────────────────────────────────────────
  output$candlestick_chart <- renderPlotly({
    df <- sym_ohlcv()
    if (nrow(df) < 3) return(plot_ly() %>% dl("Waiting for data..."))

    p <- plot_ly(df, x=~timestamp, type="candlestick",
                 open=~open, high=~high, low=~low, close=~close,
                 name=input$sym,
                 increasing=list(line=list(color=C_UP), fillcolor=C_UP),
                 decreasing=list(line=list(color=C_DOWN), fillcolor=C_DOWN))

    # Add MA lines
    if (nrow(df) >= 5) {
      df[, ma5  := frollmean(close, 5,  align="right")]
      df[, ma20 := frollmean(close, 20, align="right")]
      p <- p %>%
        add_lines(data=df, x=~timestamp, y=~ma5,  name="MA5",
                  line=list(color=C_WARN, width=1.5, dash="dot"), inherit=FALSE) %>%
        add_lines(data=df, x=~timestamp, y=~ma20, name="MA20",
                  line=list(color=C_PURP, width=1.5, dash="dot"), inherit=FALSE)
    }

    # Mark manipulation events
    d <- rv$decision
    if (!is.null(d) && d$manip_score > 0.5) {
      p <- p %>% add_annotations(
        x=tail(df$timestamp,1), y=tail(df$high,1)*1.002,
        text=sprintf("⚠️ %.0f%%", d$manip_score*100),
        showarrow=TRUE, arrowcolor=C_DOWN,
        font=list(color=C_DOWN, size=12)
      )
    }

    p %>% dl(sprintf("%s — Live Candlestick | Updated %s",
                      input$sym, format(rv$last_upd,"%H:%M:%S"))) %>%
      layout(xaxis=list(rangeslider=list(visible=FALSE)),
             yaxis=list(title="Price (USD)"))
  })

  # ── Volume chart ─────────────────────────────────────────────
  output$volume_chart <- renderPlotly({
    df <- sym_ohlcv()
    if (nrow(df)==0) return(plot_ly() %>% dl())
    colors <- ifelse(df$close >= df$open, C_UP, C_DOWN)
    plot_ly(df, x=~timestamp, y=~volume, type="bar",
            marker=list(color=colors), name="Volume") %>%
      dl("Volume")
  })

  # ── RSI chart ────────────────────────────────────────────────
  output$rsi_chart <- renderPlotly({
    df <- sym_ohlcv()
    if (nrow(df) < 15) return(plot_ly() %>% dl("Need 15+ candles"))

    rets <- diff(df$close) / head(df$close,-1)
    rsi_vals <- sapply(14:length(rets), function(i) {
      r <- rets[max(1,i-13):i]
      up <- mean(pmax(r,0)); dn <- mean(pmax(-r,0))
      if (dn>0) 100-100/(1+up/dn) else 100
    })
    ts <- df$timestamp[(14+1):nrow(df)]

    plot_ly(x=ts, y=rsi_vals, type="scatter", mode="lines",
            line=list(color=C_BLUE, width=2), name="RSI") %>%
      add_lines(x=range(ts), y=c(70,70), line=list(color=C_DOWN,dash="dash"),
                name="Overbought", inherit=FALSE) %>%
      add_lines(x=range(ts), y=c(30,30), line=list(color=C_UP,dash="dash"),
                name="Oversold", inherit=FALSE) %>%
      dl("RSI (14)") %>%
      layout(yaxis=list(range=c(0,100)))
  })

  # ── Sidebar decision ─────────────────────────────────────────
  output$sidebar_decision <- renderUI({
    d <- rv$decision
    if (is.null(d)) return(HTML("<p style='color:#8b949e'>Waiting...</p>"))
    col <- switch(gsub("[^A-Z]","",d$action),
                  BUY="#3fb950", SELL="#f85149", HOLD="#d29922",
                  AVOID="#f85149", WATCH="#bc8cff", "#8b949e")
    HTML(sprintf(
      "<p style='color:%s;font-size:20px;font-weight:bold;margin:0'>%s</p>
       <p style='color:#c9d1d9;font-size:11px;margin:4px 0'>%s</p>
       <p style='color:#8b949e;font-size:10px;margin:2px 0'>Score: %.3f | %s</p>
       <p style='color:#8b949e;font-size:10px;margin:2px 0'>RSI: %.0f | %s</p>",
      col, d$action, d$stake, d$manip_score, d$risk_level, d$rsi, d$trend))
  })

  # ── AI Agent panel ───────────────────────────────────────────
  output$agent_action <- renderUI({
    d <- rv$decision
    if (is.null(d)) return(HTML("<span style='color:#8b949e'>—</span>"))
    col <- switch(gsub("[^A-Z]","",d$action),
                  BUY="#3fb950",SELL="#f85149",HOLD="#d29922",
                  AVOID="#f85149",WATCH="#bc8cff","#8b949e")
    HTML(sprintf("<span style='color:%s;font-size:32px'>%s</span>", col, d$action))
  })

  output$agent_stake <- renderUI({
    d <- rv$decision
    if (is.null(d)) return(HTML(""))
    HTML(sprintf("<b>Stake:</b> %s", d$stake))
  })

  output$agent_metrics <- renderUI({
    d <- rv$decision
    if (is.null(d)) return(HTML(""))
    risk_col <- switch(d$risk_level, HIGH=C_DOWN, MEDIUM=C_WARN, LOW=C_UP, C_DIM)
    HTML(sprintf("
      <table style='width:100%%;color:#c9d1d9;font-size:12px;'>
        <tr><td>Manip Score</td><td style='text-align:right;color:%s'><b>%.3f</b></td></tr>
        <tr><td>Risk Level</td><td style='text-align:right;color:%s'><b>%s</b></td></tr>
        <tr><td>RSI</td><td style='text-align:right'>%.1f</td></tr>
        <tr><td>Trend</td><td style='text-align:right'>%s</td></tr>
        <tr><td>Bull Points</td><td style='text-align:right;color:%s'>%d/5</td></tr>
        <tr><td>Bear Points</td><td style='text-align:right;color:%s'>%d/5</td></tr>
        <tr><td>Price</td><td style='text-align:right'>$%.2f</td></tr>
      </table>",
      risk_col, d$manip_score, risk_col, d$risk_level,
      d$rsi, d$trend,
      C_UP, d$bull_pts, C_DOWN, d$bear_pts, d$price))
  })

  output$agent_reasoning <- renderUI({
    d <- rv$decision
    if (is.null(d)) return(HTML("<p style='color:#8b949e'>No decision yet</p>"))
    reasons <- strsplit(d$reasoning, " \\| ")[[1]]
    items   <- paste(sapply(reasons, function(r)
      sprintf("<li style='color:#c9d1d9;margin:4px 0'>%s</li>", r)), collapse="")
    HTML(sprintf("<ul style='padding-left:20px;margin:0'>%s</ul>", items))
  })

  output$agent_factors <- renderPlotly({
    d <- rv$decision
    if (is.null(d)) return(plot_ly() %>% dl("No data"))
    factors <- c("Price Spike","Volume Spike","Pump & Dump","Volatility","BB Breach")
    values  <- c(d$price_spike, d$volume_spike, d$pump_dump, d$volatility, d$bb_breach)
    colors  <- ifelse(values > 0.5, C_DOWN, ifelse(values > 0.25, C_WARN, C_UP))
    plot_ly(x=factors, y=values, type="bar",
            marker=list(color=colors)) %>%
      dl("Factor Scores") %>%
      layout(yaxis=list(range=c(0,1)))
  })

  # ── Manipulation timeline ────────────────────────────────────
  output$manip_timeline <- renderPlotly({
    mh <- rv$manip_history
    if (is.null(mh) || nrow(mh) == 0 || !"symbol" %in% names(mh))
      return(plot_ly() %>% dl("No history yet"))
    df <- mh[symbol == input$sym]
    if (nrow(df)==0) return(plot_ly() %>% dl("No history yet"))
    colors <- ifelse(df$score>0.75, C_DOWN, ifelse(df$score>0.45, C_WARN, C_UP))
    plot_ly(df, x=~timestamp, y=~score, type="scatter", mode="lines+markers",
            line=list(color=C_BLUE, width=2),
            marker=list(color=colors, size=8)) %>%
      add_lines(x=range(df$timestamp), y=c(0.75,0.75),
                line=list(color=C_DOWN,dash="dash"), name="HIGH threshold", inherit=FALSE) %>%
      add_lines(x=range(df$timestamp), y=c(0.45,0.45),
                line=list(color=C_WARN,dash="dash"), name="MEDIUM threshold", inherit=FALSE) %>%
      dl("Manipulation Score Over Time") %>%
      layout(yaxis=list(range=c(0,1.05)))
  })

  # ── Risk gauge ───────────────────────────────────────────────
  output$risk_gauge <- renderPlotly({
    d <- rv$decision
    s <- if (!is.null(d)) d$manip_score else 0
    plot_ly(type="indicator", mode="gauge+number+delta",
            value=round(s*100,1),
            delta=list(reference=45, valueformat=".1f"),
            gauge=list(
              axis=list(range=c(0,100), tickcolor=C_DIM),
              bar=list(color=if(s>0.75)C_DOWN else if(s>0.45)C_WARN else C_UP),
              bgcolor=C_PANEL,
              bordercolor=C_GRID,
              steps=list(
                list(range=c(0,45),  color="#0a1f0a"),
                list(range=c(45,75), color="#3d2e0a"),
                list(range=c(75,100),color="#3d1a1a")
              ),
              threshold=list(line=list(color=C_DOWN,width=3), value=75)
            ),
            number=list(suffix="%", font=list(color=C_TEXT))) %>%
      layout(paper_bgcolor=C_BG, font=list(color=C_TEXT),
             title=list(text="Manipulation Risk", font=list(color=C_TEXT)))
  })

  # ── Radar chart ──────────────────────────────────────────────
  output$radar_chart <- renderPlotly({
    sym <- input$sym
    buf <- RealtimePipeline$buffers[[sym]]
    if (is.null(buf) || nrow(buf)<10) return(plot_ly() %>% dl("Need more data"))

    manip <- ManipulationFeatures$compute_score(buf)
    f     <- manip$factors

    cats   <- c("Price Spike","Volume Spike","Volatility","Pump & Dump",
                "BB Breach","Spread","Vol-Price Div","Autocorr","Z-Score","MA Dev")
    vals   <- c(f$price_spike, f$volume_spike, f$volatility_score, f$pump_dump_score,
                f$bb_breach, f$spread_score, f$volume_price_divergence,
                f$autocorr_break, f$zscore_price, f$ma_deviation)
    vals   <- pmin(1, pmax(0, replace(vals, is.na(vals), 0)))

    plot_ly(type="scatterpolar", mode="lines+markers",
            r=c(vals, vals[1]), theta=c(cats, cats[1]),
            fill="toself",
            fillcolor=paste0(C_DOWN,"44"),
            line=list(color=C_DOWN, width=2),
            marker=list(color=C_DOWN, size=8)) %>%
      layout(polar=list(
               radialaxis=list(visible=TRUE, range=c(0,1), color=C_DIM,
                               gridcolor=C_GRID),
               angularaxis=list(color=C_TEXT)),
             paper_bgcolor=C_BG, plot_bgcolor=C_PANEL,
             font=list(color=C_TEXT),
             title=list(text=sprintf("%s — Manipulation Radar", sym),
                        font=list(color="#f0f6fc")))
  })

  # ── Factor heatmap ───────────────────────────────────────────
  output$factor_heatmap <- renderPlotly({
    syms <- names(RealtimePipeline$buffers)
    if (length(syms)==0) return(plot_ly() %>% dl("No data"))

    factor_names <- c("price_spike","volume_spike","volatility_score",
                      "pump_dump_score","bb_breach","spread_score")
    mat <- do.call(rbind, lapply(syms, function(s) {
      buf <- RealtimePipeline$buffers[[s]]
      if (is.null(buf)||nrow(buf)<5) return(rep(0, length(factor_names)))
      f <- ManipulationFeatures$compute_score(buf)$factors
      sapply(factor_names, function(fn) {
        v <- f[[fn]]; if(is.null(v)||is.na(v)) 0 else min(1,max(0,v))
      })
    }))
    rownames(mat) <- syms

    plot_ly(z=mat, x=factor_names, y=syms, type="heatmap",
            colorscale=list(c(0,C_PANEL),c(0.5,C_WARN),c(1,C_DOWN)),
            text=round(mat,3), texttemplate="%{text}") %>%
      dl("Factor Heatmap — All Symbols")
  })

  # ── Factor bars ──────────────────────────────────────────────
  output$factor_bars <- renderPlotly({
    sym <- input$sym
    buf <- RealtimePipeline$buffers[[sym]]
    if (is.null(buf)||nrow(buf)<5) return(plot_ly() %>% dl("No data"))

    f      <- ManipulationFeatures$compute_score(buf)$factors
    labels <- names(f)
    vals   <- sapply(f, function(v) if(is.null(v)||is.na(v)) 0 else min(1,max(0,v)))
    colors <- ifelse(vals>0.6, C_DOWN, ifelse(vals>0.3, C_WARN, C_UP))

    plot_ly(x=labels, y=vals, type="bar", marker=list(color=colors)) %>%
      dl(sprintf("%s — All Factor Scores", sym)) %>%
      layout(yaxis=list(range=c(0,1.05)),
             xaxis=list(tickangle=-30))
  })

  # ── Per-category factor plots ────────────────────────────────
  make_factor_plot <- function(names_vec, title) {
    renderPlotly({
      sym <- input$sym
      buf <- RealtimePipeline$buffers[[sym]]
      if (is.null(buf)||nrow(buf)<5) return(plot_ly() %>% dl("No data"))
      f    <- ManipulationFeatures$compute_score(buf)$factors
      vals <- sapply(names_vec, function(n) {
        v <- f[[n]]; if(is.null(v)||is.na(v)) 0 else min(1,max(0,v))
      })
      colors <- ifelse(vals>0.5, C_DOWN, ifelse(vals>0.25, C_WARN, C_UP))
      plot_ly(x=names_vec, y=vals, type="bar", marker=list(color=colors)) %>%
        dl(title) %>% layout(yaxis=list(range=c(0,1.05)))
    })
  }

  output$pf_price     <- make_factor_plot(c("price_spike","price_crash","volatility_score","ma_deviation","price_acceleration"), "Price Factors")
  output$pf_volume    <- make_factor_plot(c("volume_spike","volume_trend","volume_price_divergence"), "Volume Factors")
  output$pf_orderbook <- make_factor_plot(c("spread_score","shadow_ratio","body_ratio"), "Order Book Proxy")
  output$pf_behavioral<- make_factor_plot(c("pump_dump_score","trend_reversal","momentum_score"), "Behavioral Factors")
  output$pf_statistical<-make_factor_plot(c("zscore_price","bb_breach","autocorr_break"), "Statistical Factors")

  # ── Signals value boxes ──────────────────────────────────────
  count_action <- function(a) reactive({
    d <- AIAgent$history()
    if (nrow(d)==0) return(0)
    sum(grepl(a, d$action))
  })

  output$sig_buy   <- renderValueBox(valueBox(count_action("BUY")(),   "BUY",   icon=icon("arrow-up"),    color="green"))
  output$sig_sell  <- renderValueBox(valueBox(count_action("SELL")(),  "SELL",  icon=icon("arrow-down"),  color="red"))
  output$sig_avoid <- renderValueBox(valueBox(count_action("AVOID")(), "AVOID", icon=icon("ban"),         color="red"))
  output$sig_hold  <- renderValueBox(valueBox(count_action("HOLD")(),  "HOLD",  icon=icon("pause"),       color="yellow"))

  output$alerts_dt <- renderDT({
    d <- AIAgent$history()
    if (nrow(d)==0) return(datatable(data.frame(Message="No signals yet")))
    high <- d[risk_level %in% c("HIGH","MEDIUM")]
    if (nrow(high)==0) return(datatable(data.frame(Message="No alerts")))
    datatable(high[, .(timestamp, symbol, price, action, stake, manip_score, risk_level, rsi, reasoning)],
              options=list(pageLength=15, scrollX=TRUE, order=list(list(0,"desc"))),
              rownames=FALSE) %>%
      formatStyle("action",
                  color=styleEqual(c("🟢 BUY","🔴 SELL","⚠️ AVOID","🟡 HOLD","👀 WATCH"),
                                   c(C_UP,C_DOWN,C_DOWN,C_WARN,C_PURP)),
                  fontWeight="bold") %>%
      formatStyle("risk_level",
                  backgroundColor=styleEqual(c("HIGH","MEDIUM"),c("#3d1a1a","#3d2e0a")))
  })

  output$history_dt <- renderDT({
    d <- AIAgent$history(100)
    if (nrow(d)==0) return(datatable(data.frame(Message="No history")))
    datatable(d[, .(timestamp, symbol, price, action, manip_score, risk_level,
                    rsi, trend, bull_pts, bear_pts, reasoning)],
              options=list(pageLength=20, scrollX=TRUE, order=list(list(0,"desc"))),
              rownames=FALSE) %>%
      formatStyle("action",
                  color=styleEqual(c("🟢 BUY","🔴 SELL","⚠️ AVOID","🟡 HOLD","👀 WATCH"),
                                   c(C_UP,C_DOWN,C_DOWN,C_WARN,C_PURP)),
                  fontWeight="bold")
  })
}

# ── Launch ───────────────────────────────────────────────────
cat("✅ Market Intelligence Dashboard ready\n")
cat("🌐 Starting on localhost...\n\n")
shinyApp(ui, server)
