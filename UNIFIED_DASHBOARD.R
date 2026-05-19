#!/usr/bin/env Rscript
# ============================================
# UNIFIED DASHBOARD — ALL BATCHES 1-9
# + Candlesticks + AI Agent + Manipulation
# ============================================

suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(plotly)
  library(DT); library(data.table); library(jsonlite); library(xgboost)
  library(ggplot2); library(scales); library(pROC); library(zoo)
})

source("R/regression_engine.R")
source("R/classification_engine.R")
source("R/realtime_pipeline.R")
source("R/signal_engine.R")
source("R/manipulation_features.R")
source("R/ai_agent.R")
source("R/candle_engine.R")

cat("\n╔════════════════════════════════════════════════════════════╗\n")
cat("║  UNIFIED DASHBOARD — ALL BATCHES + AI AGENT               ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

RealtimePipeline$init()
cls_metrics <- tryCatch(fread("models/classification/metrics_summary.csv"),
                        error = function(e) data.table())

# Boot Kafka
cmd     <- "python3 kafka_live_consumer.py market_data_crypto 600 2>/dev/null"
raw_out <- system(cmd, intern=TRUE, timeout=12)
kafka_dt <- data.table(
  timestamp  = as.POSIXct(character(0)),
  symbol     = character(0),
  price      = numeric(0),
  volume     = numeric(0),
  change_pct = numeric(0),
  day_high   = numeric(0),
  day_low    = numeric(0),
  open       = numeric(0)
)
if (length(raw_out) > 0) {
  rows <- lapply(raw_out, function(l) {
    m <- tryCatch(fromJSON(l), error=function(e) NULL)
    if (is.null(m)) return(NULL)
    data.table(timestamp=as.POSIXct(m$timestamp, format="%Y-%m-%dT%H:%M:%OS"),
               symbol=m$symbol, price=as.numeric(m$price),
               volume=as.numeric(m$volume), change_pct=as.numeric(m$change_pct),
               day_high=as.numeric(m$day_high), day_low=as.numeric(m$day_low),
               open=as.numeric(m$open))
  })
  kafka_dt <- rbindlist(Filter(Negate(is.null), rows), fill=TRUE)
  RealtimePipeline$update_buffer(kafka_dt)
}
cat(sprintf("✓ Kafka: %d records | %d symbols\n\n",
            nrow(kafka_dt), length(unique(kafka_dt$symbol))))

# ── Run AI agent immediately on boot for all symbols ─────────
cat("Running initial AI analysis...\n")
for (sym in names(RealtimePipeline$buffers)) {
  buf <- RealtimePipeline$buffers[[sym]]
  if (!is.null(buf) && nrow(buf) >= 10) {
    manip <- ManipulationFeatures$compute_score(buf)
    dec   <- AIAgent$decide(sym, buf, manip)
    if (!is.null(dec)) {
      cat(sprintf("  ✓ %s: %s | Score=%.3f | Risk=%s\n",
                  sym, dec$action, dec$manip_score, dec$risk_level))
    }
  }
}

# Inject demo scenarios to showcase all possibilities
cat("Injecting demo scenarios...\n")
AIAgent$inject_demo_scenarios()

# ── Colours ──────────────────────────────────────────────────
C_BG   <- "#0d1117"; C_PANEL <- "#161b22"; C_GRID <- "#30363d"
C_TEXT <- "#c9d1d9"; C_DIM   <- "#8b949e"
C_UP   <- "#3fb950"; C_DOWN  <- "#f85149"
C_BLUE <- "#58a6ff"; C_WARN  <- "#d29922"
C_PURP <- "#bc8cff"; C_ORNG  <- "#ffa657"

dl <- function(p, title="") p %>% layout(
  title=list(text=title, font=list(color="#f0f6fc", size=13)),
  paper_bgcolor=C_BG, plot_bgcolor=C_PANEL,
  font=list(color=C_DIM),
  xaxis=list(gridcolor=C_GRID, zerolinecolor=C_GRID),
  yaxis=list(gridcolor=C_GRID, zerolinecolor=C_GRID),
  legend=list(bgcolor=C_PANEL, font=list(color=C_TEXT))
)

# ── UI ───────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title="🚀 Market Manipulation Detection — Full System", titleWidth=500),

  dashboardSidebar(width=260,
    sidebarMenu(
      menuItem("🏠 Overview",           tabName="overview",  icon=icon("home")),
      menuItem("🕯️ Candlesticks",       tabName="candles",   icon=icon("chart-bar")),
      menuItem("🤖 AI Agent",           tabName="agent",     icon=icon("robot")),
      menuItem("🚨 Manipulation Radar", tabName="radar",     icon=icon("radiation")),
      menuItem("📊 Batch 1-3: Data",    tabName="data",      icon=icon("database")),
      menuItem("🤖 Batch 4-5: Models",  tabName="models",    icon=icon("brain")),
      menuItem("🏆 Batch 6: Compare",   tabName="compare",   icon=icon("trophy")),
      menuItem("⚡ Batch 7: Live",      tabName="live",      icon=icon("bolt")),
      menuItem("🎯 Signals & Alerts",   tabName="signals",   icon=icon("bell")),
      menuItem("📋 Decision History",   tabName="history",   icon=icon("history")),
      menuItem("🖼️ Plots Gallery",      tabName="plots",     icon=icon("images"))
    ),
    hr(),
    selectInput("sym", "Symbol:", 
                choices=c("BTCUSDT","ETHUSDT","BNBUSDT","SOLUSDT","ADAUSDT"), 
                selected="BTCUSDT"),
    sliderInput("candle_n", "Candles:", min=20, max=100, value=40, step=5),
    hr(),
    actionButton("sim_btn", "🎭 Simulate Manipulation", width="90%",
                 style="background:#f85149;color:white;border:none;margin:5px 10px;"),
    actionButton("demo_btn", "🔄 Refresh Demo Signals", width="90%",
                 style="background:#58a6ff;color:white;border:none;margin:5px 10px;"),
    hr(),
    div(style="padding:10px;background:#161b22;margin:6px;border-radius:6px;",
        h5("🤖 AI Decision", style="color:#58a6ff;margin:0 0 5px 0;"),
        htmlOutput("sidebar_decision")),
    hr(),
    div(style="padding:10px;background:#161b22;margin:6px;border-radius:6px;",
        h5("System Status", style="color:#58a6ff;margin:0 0 5px 0;"),
        htmlOutput("sidebar_status"))
  ),

  dashboardBody(
    tags$head(tags$style(HTML(sprintf("
      .content-wrapper,.main-sidebar,.wrapper{background:%s!important}
      .box{background:%s!important;border:1px solid %s!important;border-radius:8px!important}
      .box-header{color:#f0f6fc!important;border-bottom:1px solid %s!important}
      .small-box{background:%s!important;border:1px solid %s!important;border-radius:8px!important}
      .small-box h3,.small-box p{color:#f0f6fc!important}
      table.dataTable{background:%s!important;color:%s!important}
      .dataTables_wrapper,.dataTables_info,.dataTables_paginate{color:%s!important}
    ", C_BG,C_PANEL,C_GRID,C_GRID,C_PANEL,C_GRID,C_PANEL,C_TEXT,C_DIM)))),

    tabItems(

      # ── OVERVIEW ─────────────────────────────────────────────
      tabItem(tabName="overview",
        fluidRow(
          valueBoxOutput("vb_records",3), valueBoxOutput("vb_symbols",3),
          valueBoxOutput("vb_alerts",3),  valueBoxOutput("vb_manip",3)
        ),
        fluidRow(
          box(title="📈 Live Price Feed", status="primary", solidHeader=TRUE, width=8, height=480,
              plotlyOutput("overview_price", height=420)),
          box(title="🎯 Signal Distribution", status="warning", solidHeader=TRUE, width=4, height=480,
              plotlyOutput("overview_signals", height=420))
        ),
        fluidRow(
          box(title="🏗️ Pipeline Architecture", status="info", solidHeader=TRUE, width=12,
              div(style="padding:15px;",
                HTML("<div style='display:flex;align-items:center;gap:8px;flex-wrap:wrap;color:#c9d1d9;'>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #58a6ff;text-align:center;'>📦<br><small>Batch 1<br>Generator</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #3fb950;text-align:center;'>📊<br><small>Batch 2<br>Stats</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #d29922;text-align:center;'>⚙️<br><small>Batch 3<br>Features</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #bc8cff;text-align:center;'>🤖<br><small>Batch 4<br>Regression</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #ffa657;text-align:center;'>🏷️<br><small>Batch 5<br>Classify</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #ff7b72;text-align:center;'>🏆<br><small>Batch 6<br>Compare</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #58a6ff;text-align:center;'>⚡<br><small>Batch 7<br>Real-Time</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #f85149;text-align:center;'>🎯<br><small>Batch 8<br>Signals</small></span><span style='color:#58a6ff'>→</span>
                  <span style='background:#21262d;padding:6px 12px;border-radius:6px;border:1px solid #3fb950;text-align:center;'>🤖<br><small>AI Agent<br>Decisions</small></span>
                </div>")))
        )
      ),

      # ── CANDLESTICKS ─────────────────────────────────────────
      tabItem(tabName="candles",
        # ── Top ticker bar ──────────────────────────────────────
        fluidRow(
          div(style="background:#161b22;border-bottom:1px solid #30363d;padding:8px 15px;margin:0 -15px 10px -15px;display:flex;align-items:center;gap:20px;flex-wrap:wrap;",
              htmlOutput("ticker_bar"))
        ),
        # ── Main chart area + watchlist ──────────────────────────
        fluidRow(
          # Main chart (9 cols)
          column(9,
            div(style="background:#0d1117;border:1px solid #30363d;border-radius:6px;padding:0;",
              # Chart controls row
              div(style="padding:8px 12px;border-bottom:1px solid #21262d;display:flex;align-items:center;gap:10px;",
                  htmlOutput("chart_controls")),
              # Candlestick chart
              plotlyOutput("candlestick_chart", height="480px"),
              # Volume below
              div(style="border-top:1px solid #21262d;"),
              plotlyOutput("volume_chart", height="120px")
            ),
            # RSI below
            div(style="background:#0d1117;border:1px solid #30363d;border-radius:6px;margin-top:8px;",
              plotlyOutput("rsi_chart", height="120px")
            )
          ),
          # Watchlist panel (3 cols)
          column(3,
            div(style="background:#0d1117;border:1px solid #30363d;border-radius:6px;height:680px;overflow-y:auto;",
              # AI Decision card
              div(style="padding:12px;border-bottom:1px solid #21262d;",
                  htmlOutput("tv_ai_decision")),
              # Watchlist
              div(style="padding:8px 12px;border-bottom:1px solid #21262d;",
                  span("📋 Watchlist", style="color:#8b949e;font-size:11px;font-weight:bold;")),
              htmlOutput("tv_watchlist"),
              # Key stats
              div(style="padding:8px 12px;border-bottom:1px solid #21262d;margin-top:4px;",
                  span("📊 Key Stats", style="color:#8b949e;font-size:11px;font-weight:bold;")),
              htmlOutput("tv_key_stats")
            )
          )
        )
      ),

      # ── AI AGENT ─────────────────────────────────────────────
      tabItem(tabName="agent",
        fluidRow(
          box(title="🤖 AI Agent Decision Panel", status="danger", solidHeader=TRUE, width=12,
              fluidRow(
                column(4, div(style="padding:20px;text-align:center;",
                  htmlOutput("agent_action_big"),
                  htmlOutput("agent_stake_text"),
                  hr(style="border-color:#30363d"),
                  htmlOutput("agent_metrics_table")
                )),
                column(8,
                  h4("🧠 AI Reasoning", style="color:#58a6ff;padding:10px 0 5px 15px"),
                  div(style="padding:0 15px", htmlOutput("agent_reasoning_list")),
                  hr(style="border-color:#30363d"),
                  h4("📊 Factor Breakdown", style="color:#58a6ff;padding:5px 0 5px 15px"),
                  plotlyOutput("agent_factors_bar", height=260)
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
          box(title="🔥 Factor Heatmap — All Symbols", status="warning", solidHeader=TRUE,
              width=6, height=500,
              plotlyOutput("factor_heatmap", height=440))
        ),
        fluidRow(
          box(title="📊 All 10 Factor Scores", status="primary", solidHeader=TRUE,
              width=12, height=350,
              plotlyOutput("factor_bars_all", height=290))
        )
      ),

      # ── DATA ─────────────────────────────────────────────────
      tabItem(tabName="data",
        fluidRow(
          box(title="📦 Batch 1: Synthetic Data", status="success", solidHeader=TRUE, width=6,
              div(style="padding:15px;color:#c9d1d9;",
                HTML("<p>✅ 3 synthetic datasets (6,000 records)</p>
                      <p>✅ Pump & Dump (9) | Spikes (15) | Volume (12) | Spoofing (9)</p>"))),
          box(title="📊 Batch 2: Statistical Analysis", status="info", solidHeader=TRUE, width=6,
              div(style="padding:15px;color:#c9d1d9;",
                HTML("<p>✅ 6 datasets analyzed | ADF + KPSS + Shapiro-Wilk</p>
                      <p>✅ Correlation matrix | Outlier detection (IQR)</p>")))
        ),
        fluidRow(
          box(title="⚙️ Batch 3: Feature Engineering", status="warning", solidHeader=TRUE, width=12,
              plotlyOutput("feature_counts", height=280))
        )
      ),

      # ── MODELS ───────────────────────────────────────────────
      tabItem(tabName="models",
        fluidRow(
          box(title="🤖 Batch 4: Regression", status="primary", solidHeader=TRUE, width=6,
              div(style="padding:15px;color:#c9d1d9;",
                HTML("<p>✅ Linear + XGBoost | Leakage-free | Time-series split</p>
                      <p>✅ R² range: 0.19–0.99 | RMSE: 0.0005–0.44</p>"))),
          box(title="🏷️ Batch 5: Classification", status="danger", solidHeader=TRUE, width=6,
              div(style="padding:15px;color:#c9d1d9;",
                HTML("<p>✅ 5 models: Logistic | RF | SVM | XGBoost | NB</p>
                      <p>✅ 5-fold CV | Class-weighted | AUC: 0.50–1.00</p>")))
        ),
        fluidRow(
          box(title="📊 Classification Metrics", status="info", solidHeader=TRUE, width=12,
              DTOutput("metrics_table"))
        )
      ),

      # ── COMPARE ──────────────────────────────────────────────
      tabItem(tabName="compare",
        fluidRow(
          box(title="🏆 AUC-ROC — All Models", status="primary", solidHeader=TRUE,
              width=8, height=500,
              plotlyOutput("compare_auc", height=440)),
          box(title="🥇 Best Model per Symbol", status="success", solidHeader=TRUE,
              width=4, height=500,
              DTOutput("best_models"))
        ),
        fluidRow(
          box(title="📊 Precision vs Recall", status="warning", solidHeader=TRUE,
              width=6, height=420,
              plotlyOutput("compare_prec_rec", height=360)),
          box(title="📈 F1 Heatmap", status="danger", solidHeader=TRUE,
              width=6, height=420,
              plotlyOutput("compare_f1", height=360))
        )
      ),

      # ── LIVE ─────────────────────────────────────────────────
      tabItem(tabName="live",
        fluidRow(
          valueBoxOutput("live_msgs",3), valueBoxOutput("live_anomalies",3),
          valueBoxOutput("live_rate",3), valueBoxOutput("live_updated",3)
        ),
        fluidRow(
          box(title="📈 Live Price — Kafka Stream", status="primary", solidHeader=TRUE,
              width=12, height=500,
              plotlyOutput("live_price", height=440))
        ),
        fluidRow(
          box(title="🔴 Anomaly Probability", status="danger", solidHeader=TRUE,
              width=8, height=380,
              plotlyOutput("live_prob", height=320)),
          box(title="📊 Live Feed", status="info", solidHeader=TRUE,
              width=4, height=380,
              div(style="font-family:monospace;font-size:11px;overflow-y:auto;max-height:320px;",
                  htmlOutput("live_feed")))
        )
      ),

      # ── SIGNALS ──────────────────────────────────────────────
      tabItem(tabName="signals",
        fluidRow(
          valueBoxOutput("sig_buy",3), valueBoxOutput("sig_sell",3),
          valueBoxOutput("sig_avoid",3), valueBoxOutput("sig_hold",3)
        ),
        fluidRow(
          box(title="🚨 Active Alerts", status="danger", solidHeader=TRUE, width=12,
              DTOutput("alerts_dt"))
        ),
        fluidRow(
          box(title="📊 Signal Distribution", status="primary", solidHeader=TRUE,
              width=4, height=380,
              plotlyOutput("signal_dist", height=320)),
          box(title="📈 Signal Timeline", status="warning", solidHeader=TRUE,
              width=8, height=380,
              plotlyOutput("signal_timeline", height=320))
        )
      ),

      # ── HISTORY ──────────────────────────────────────────────
      tabItem(tabName="history",
        fluidRow(
          box(title="📋 AI Decision History", status="info", solidHeader=TRUE, width=12,
              DTOutput("history_dt"))
        )
      ),

      # ── PLOTS GALLERY ────────────────────────────────────────
      tabItem(tabName="plots",
        fluidRow(
          box(title="🖼️ Plots Gallery", status="info", solidHeader=TRUE, width=12,
              fluidRow(
                column(6, selectInput("plot_symbol", "Symbol:",
                  choices=c("532215","534060","540821","543341","SYNTHETIC_A","SYNTHETIC_B","SYNTHETIC_C"))),
                column(6, selectInput("plot_type", "Plot Type:",
                  choices=c("ROC Curve"="roc","Confusion Matrix"="confusion_matrix",
                            "PCA Scatter"="pca_scatter","Feature Importance"="feature_importance",
                            "Actual vs Predicted"="actual_vs_pred","Scree Plot"="scree",
                            "Precision-Recall"="precision_recall","Residuals"="residuals")))
              ),
              imageOutput("plot_image", height="550px"))
        )
      )
    )
  )
)
source("server_unified.R")

options(shiny.port = 9999, shiny.host = "127.0.0.1")
shinyApp(ui, server)
