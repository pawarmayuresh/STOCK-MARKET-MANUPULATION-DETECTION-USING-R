# AI-Based Real-Time Stock Market Manipulation Detection System

## Overview
Real-time analytics system using R that detects suspicious trading patterns (market manipulation) and generates alerts.

## Project Structure
```
├── data/
│   ├── raw/              # Raw stock data
│   ├── processed/        # Cleaned data
│   └── features/         # Engineered features
├── logs/                 # System logs
├── models/               # Trained ML models
├── outputs/              # Results and reports
├── setup_environment.R   # Package installation
├── data_ingestion.R      # Data collection module
└── README.md
```

## Batch 1: Data Setup (COMPLETED)

### Tasks Completed:
✅ Environment setup with required R packages
✅ Historical data collection framework
✅ Real-time API integration (Alpha Vantage)
✅ Data storage structure
✅ Load existing CSV data

### Installed Packages:
- Data: quantmod, tidyquant, httr, jsonlite, dplyr, data.table
- ML: caret, isotree, xgboost
- Visualization: ggplot2, plotly, shiny, shinydashboard
- Utilities: cronR, zoo, TTR

### Available Data:
- 532215 - Axis Bank Ltd.
- 534060 - PMC Fincorp Ltd.
- 540821 - Sadhna Broadcast Ltd.
- 543341 - Sharpline Broadcast Ltd.

## Quick Start

### 1. Install Environment
```r
source("setup_environment.R")
```

### 2. Test Data Ingestion
```r
source("data_ingestion.R")
data <- test_data_ingestion()
```

### 3. Fetch Historical Data (Yahoo Finance)
```r
symbols <- c("AAPL", "TSLA", "MSFT", "GOOGL", "AMZN")
historical_data <- fetch_historical_data(symbols, from_date = "2023-01-01")
```

### 4. Real-Time Data (Alpha Vantage)
```r
api_key <- "YOUR_API_KEY"
realtime_data <- fetch_realtime_alphavantage("AAPL", api_key)
```

## Next Steps: Batch 2
- Feature engineering (price changes, volume spikes, volatility)
- Moving averages and technical indicators
- Data preprocessing pipeline

## Tech Stack
- Language: R
- Data: quantmod, httr
- ML: caret, isotree
- UI: Shiny
- Visualization: ggplot2, plotly
