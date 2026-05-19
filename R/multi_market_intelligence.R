# ============================================
# MULTI-MARKET INTELLIGENCE ENGINE
# Complete integration of all Batch 6 modules
# ============================================

# Load all modules
source("R/market_abstraction.R")
source("R/data_normalization.R")
source("R/time_synchronization.R")
source("R/cross_market_features.R")
source("R/arbitrage_detection.R")
source("R/cross_market_anomaly.R")
source("R/signal_generation.R")
source("R/intelligence_scoring.R")
source("R/market_context.R")

# ============================================
# UNIFIED INTELLIGENCE ENGINE
# ============================================

MultiMarketIntelligence <- list(
  
  # Configuration
  config = list(
    symbols = data.frame(
      symbol = c("AAPL", "BTCUSDT", "ETHUSDT"),
      market = c("stock", "crypto", "crypto"),
      stringsAsFactors = FALSE
    ),
    resample_interval = 60,  # seconds
    min_confidence = 0.5
  ),
  
  # Complete pipeline execution
  run_pipeline = function(symbols_config = NULL) {
    cat("\n")
    cat("╔════════════════════════════════════════════════════════════╗\n")
    cat("║                                                            ║\n")
    cat("║     MULTI-MARKET INTELLIGENCE ENGINE - BATCH 6             ║\n")
    cat("║                                                            ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    if (is.null(symbols_config)) {
      symbols_config <- MultiMarketIntelligence$config$symbols
    }
    
    # STEP 1: Fetch data from multiple markets
    cat("STEP 1: FETCHING MULTI-MARKET DATA\n")
    cat("═══════════════════════════════════════════════════════════\n")
    raw_data <- MarketAPI$fetch_batch(symbols_config)
    cat(sprintf("✓ Fetched data for %d symbols\n\n", length(raw_data)))
    
    # STEP 2: Normalize data
    cat("STEP 2: DATA NORMALIZATION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    normalized_data <- DataNormalizer$normalize_batch(raw_data)
    cat(sprintf("✓ Normalized %d datasets\n\n", length(normalized_data)))
    
    # STEP 3: Time synchronization
    cat("STEP 3: TIME SYNCHRONIZATION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    aligned_data <- TimeSynchronizer$align_datasets(
      normalized_data, 
      MultiMarketIntelligence$config$resample_interval
    )
    cat(sprintf("✓ Aligned %d datasets\n\n", length(aligned_data)))
    
    # STEP 4: Data quality check
    cat("STEP 4: DATA QUALITY VALIDATION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    quality_results <- lapply(aligned_data, function(data) {
      if (nrow(data) > 0) {
        DataQuality$quality_check(data)
      }
    })
    cat("✓ Quality checks complete\n\n")
    
    # STEP 5: Cross-market features
    cat("STEP 5: CROSS-MARKET FEATURE EXTRACTION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    
    # Correlation matrix
    cor_matrix <- CrossMarketFeatures$correlation_matrix(aligned_data)
    if (!is.null(cor_matrix)) {
      cat("✓ Correlation matrix computed\n")
    }
    
    # Pairwise features
    cross_features <- list()
    symbols <- names(aligned_data)
    if (length(symbols) >= 2) {
      cross_features <- CrossMarketFeatures$generate_features(
        aligned_data[[symbols[1]]], 
        aligned_data[[symbols[2]]]
      )
      cat("✓ Cross-market features generated\n")
    }
    cat("\n")
    
    # STEP 6: Arbitrage detection
    cat("STEP 6: ARBITRAGE DETECTION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    arbitrage_results <- ArbitrageDetector$monitor_realtime(
      aligned_data, 
      threshold_pct = 0.5
    )
    
    if (!is.null(arbitrage_results)) {
      summary <- ArbitrageDetector$get_summary(arbitrage_results)
      cat(sprintf("✓ Found %d arbitrage opportunities\n", summary$total_opportunities))
    } else {
      cat("✓ No arbitrage opportunities\n")
    }
    cat("\n")
    
    # STEP 7: Cross-market anomaly detection
    cat("STEP 7: CROSS-MARKET ANOMALY DETECTION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    anomaly_results <- CrossMarketAnomalyDetector$scan_all_anomalies(aligned_data)
    cat(sprintf("✓ Detected %d anomaly types\n\n", length(anomaly_results)))
    
    # STEP 8: Market context analysis
    cat("STEP 8: MARKET CONTEXT ANALYSIS\n")
    cat("═══════════════════════════════════════════════════════════\n")
    context <- MarketContext$analyze_context(aligned_data)
    cat("✓ Context analysis complete\n\n")
    
    # STEP 9: Signal generation
    cat("STEP 9: SIGNAL GENERATION\n")
    cat("═══════════════════════════════════════════════════════════\n")
    signals <- SignalGenerator$aggregate_signals(
      aligned_data, 
      arbitrage_results, 
      anomaly_results
    )
    
    if (nrow(signals) > 0) {
      filtered_signals <- SignalGenerator$filter_by_confidence(
        signals, 
        MultiMarketIntelligence$config$min_confidence
      )
      top_signals <- SignalGenerator$get_top_signals(filtered_signals, n = 5)
    } else {
      top_signals <- data.frame()
    }
    cat("\n")
    
    # STEP 10: Intelligence scoring
    cat("STEP 10: INTELLIGENCE SCORING\n")
    cat("═══════════════════════════════════════════════════════════\n")
    intelligence_score <- IntelligenceScorer$calculate_comprehensive_score(
      anomaly_results = anomaly_results,
      arbitrage_results = arbitrage_results,
      correlation_results = anomaly_results$correlation_break,
      contagion_results = anomaly_results$contagion
    )
    
    # Final summary
    cat("\n")
    cat("╔════════════════════════════════════════════════════════════╗\n")
    cat("║                    PIPELINE COMPLETE                       ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat("FINAL RESULTS:\n")
    cat(sprintf("  Intelligence Score: %.3f (%s)\n", 
                intelligence_score$final_score, 
                intelligence_score$risk_level))
    cat(sprintf("  Total Signals: %d\n", nrow(signals)))
    cat(sprintf("  High Priority Signals: %d\n", 
                sum(signals$severity == "HIGH", na.rm = TRUE)))
    cat(sprintf("  Arbitrage Opportunities: %d\n", 
                if (!is.null(arbitrage_results)) nrow(arbitrage_results) else 0))
    cat(sprintf("  Anomalies Detected: %d types\n", length(anomaly_results)))
    cat("\n")
    
    # Return comprehensive results
    return(list(
      raw_data = raw_data,
      normalized_data = normalized_data,
      aligned_data = aligned_data,
      quality_results = quality_results,
      correlation_matrix = cor_matrix,
      cross_features = cross_features,
      arbitrage_results = arbitrage_results,
      anomaly_results = anomaly_results,
      market_context = context,
      signals = signals,
      top_signals = top_signals,
      intelligence_score = intelligence_score,
      timestamp = Sys.time()
    ))
  },
  
  # Quick analysis (simplified)
  quick_analysis = function(symbols_config = NULL) {
    cat("\n🚀 QUICK MULTI-MARKET ANALYSIS\n\n")
    
    if (is.null(symbols_config)) {
      symbols_config <- MultiMarketIntelligence$config$symbols
    }
    
    # Fetch and normalize
    raw_data <- MarketAPI$fetch_batch(symbols_config)
    normalized_data <- DataNormalizer$normalize_batch(raw_data)
    
    # Quick checks
    symbols <- names(normalized_data)
    
    if (length(symbols) >= 2) {
      # Correlation
      cor_result <- CrossMarketFeatures$calculate_correlation(
        normalized_data[[symbols[1]]], 
        normalized_data[[symbols[2]]]
      )
      
      if (!is.null(cor_result)) {
        cat(sprintf("📊 %s vs %s Correlation: %.3f\n", 
                    symbols[1], symbols[2], cor_result$overall))
      }
      
      # Arbitrage
      arb <- ArbitrageDetector$detect_cross_exchange(
        normalized_data[[symbols[1]]], 
        normalized_data[[symbols[2]]]
      )
      
      if (!is.null(arb) && nrow(arb) > 0) {
        cat(sprintf("⚡ Arbitrage: %.2f%% spread detected\n", 
                    max(arb$spread_pct)))
      } else {
        cat("✓ No arbitrage opportunities\n")
      }
    }
    
    cat("\n")
  },
  
  # Real-time monitoring mode
  monitor_realtime = function(symbols_config = NULL, duration = 300, interval = 60) {
    cat("\n")
    cat("╔════════════════════════════════════════════════════════════╗\n")
    cat("║          REAL-TIME MULTI-MARKET MONITORING                ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    if (is.null(symbols_config)) {
      symbols_config <- MultiMarketIntelligence$config$symbols
    }
    
    cat(sprintf("Monitoring %d symbols for %d seconds\n", 
                nrow(symbols_config), duration))
    cat(sprintf("Update interval: %d seconds\n\n", interval))
    
    start_time <- Sys.time()
    iteration <- 0
    
    while (as.numeric(difftime(Sys.time(), start_time, units = "secs")) < duration) {
      iteration <- iteration + 1
      
      cat(sprintf("\n[%s] Iteration %d\n", format(Sys.time(), "%H:%M:%S"), iteration))
      cat("─────────────────────────────────────────────────────────────\n")
      
      # Run quick analysis
      tryCatch({
        MultiMarketIntelligence$quick_analysis(symbols_config)
      }, error = function(e) {
        cat(sprintf("Error: %s\n", e$message))
      })
      
      Sys.sleep(interval)
    }
    
    cat("\n✓ Monitoring complete\n")
  }
)

cat("\n")
cat("╔════════════════════════════════════════════════════════════╗\n")
cat("║                                                            ║\n")
cat("║  ✓ MULTI-MARKET INTELLIGENCE ENGINE LOADED                ║\n")
cat("║                                                            ║\n")
cat("║  Ready to analyze cross-market relationships               ║\n")
cat("║                                                            ║\n")
cat("╚════════════════════════════════════════════════════════════╝\n\n")

cat("Usage:\n")
cat("  • MultiMarketIntelligence$run_pipeline()      - Full analysis\n")
cat("  • MultiMarketIntelligence$quick_analysis()    - Quick check\n")
cat("  • MultiMarketIntelligence$monitor_realtime()  - Live monitoring\n\n")
