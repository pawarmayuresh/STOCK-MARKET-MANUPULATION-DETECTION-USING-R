# ============================================
# SIGNAL GENERATION ENGINE
# Generate actionable trading signals
# ============================================

library(dplyr)

# ============================================
# SIGNAL GENERATOR
# ============================================

SignalGenerator <- list(
  
  # Signal types
  signal_types = c("risk", "arbitrage", "correlation_break", "divergence", "contagion"),
  
  # Generate risk signals
  generate_risk_signals = function(anomaly_results) {
    cat("[SIGNAL] Generating risk signals\n")
    
    signals <- list()
    
    if (!is.null(anomaly_results$divergence)) {
      for (name in names(anomaly_results$divergence)) {
        div <- anomaly_results$divergence[[name]]
        
        if (!is.null(div) && nrow(div) > 0) {
          signals[[paste0("risk_", name)]] <- data.frame(
            timestamp = div$timestamp,
            signal_type = "risk",
            severity = ifelse(abs(div$z_score) > 3, "HIGH", "MEDIUM"),
            description = sprintf("Divergence detected: %s vs %s (z=%.2f)",
                                div$asset1, div$asset2, div$z_score),
            action = "MONITOR",
            confidence = pmin(abs(div$z_score) / 5, 1)
          )
        }
      }
    }
    
    return(signals)
  },
  
  # Generate arbitrage signals
  generate_arbitrage_signals = function(arbitrage_results) {
    cat("[SIGNAL] Generating arbitrage signals\n")
    
    if (is.null(arbitrage_results) || nrow(arbitrage_results) == 0) {
      return(list())
    }
    
    signals <- data.frame(
      timestamp = arbitrage_results$timestamp,
      signal_type = "arbitrage",
      severity = ifelse(arbitrage_results$profit_potential > 1, "HIGH", "MEDIUM"),
      description = sprintf("Arbitrage opportunity: %.2f%% spread", 
                          arbitrage_results$spread_pct),
      action = sprintf("BUY %s, SELL %s", 
                      arbitrage_results$buy_from, 
                      arbitrage_results$sell_to),
      confidence = pmin(arbitrage_results$profit_potential / 2, 1)
    )
    
    return(list(arbitrage = signals))
  },
  
  # Generate correlation breakdown signals
  generate_correlation_signals = function(correlation_results) {
    cat("[SIGNAL] Generating correlation breakdown signals\n")
    
    signals <- list()
    
    if (!is.null(correlation_results)) {
      for (name in names(correlation_results)) {
        cor_break <- correlation_results[[name]]
        
        if (!is.null(cor_break) && nrow(cor_break) > 0) {
          signals[[paste0("cor_break_", name)]] <- data.frame(
            timestamp = cor_break$timestamp,
            signal_type = "correlation_break",
            severity = ifelse(cor_break$severity > 2, "HIGH", "MEDIUM"),
            description = sprintf("Correlation breakdown: %s vs %s (%.2f → %.2f)",
                                cor_break$asset1, cor_break$asset2,
                                cor_break$avg_correlation, cor_break$correlation),
            action = "INVESTIGATE",
            confidence = pmin(cor_break$severity / 3, 1)
          )
        }
      }
    }
    
    return(signals)
  },
  
  # Generate divergence signals
  generate_divergence_signals = function(data1, data2) {
    cat("[SIGNAL] Generating divergence signals\n")
    
    # Detect divergence
    div_result <- CrossMarketFeatures$detect_divergence(data1, data2, threshold = 2)
    
    if (is.null(div_result) || !div_result$is_diverged) {
      return(NULL)
    }
    
    signal <- data.frame(
      timestamp = Sys.time(),
      signal_type = "divergence",
      severity = ifelse(abs(div_result$z_score) > 3, "HIGH", "MEDIUM"),
      description = sprintf("Price divergence: %s direction (z=%.2f)",
                          div_result$direction, div_result$z_score),
      action = ifelse(div_result$direction == "positive", 
                     "CONSIDER SHORT SPREAD", 
                     "CONSIDER LONG SPREAD"),
      confidence = pmin(abs(div_result$z_score) / 4, 1)
    )
    
    return(list(divergence = signal))
  },
  
  # Generate contagion signals
  generate_contagion_signals = function(contagion_results) {
    cat("[SIGNAL] Generating contagion signals\n")
    
    if (is.null(contagion_results) || nrow(contagion_results) == 0) {
      return(list())
    }
    
    signals <- data.frame(
      timestamp = contagion_results$timestamp,
      signal_type = "contagion",
      severity = "HIGH",
      description = sprintf("Contagion: %s → %s (lag=%d)",
                          contagion_results$source_asset,
                          contagion_results$target_asset,
                          contagion_results$lag),
      action = "HEDGE EXPOSURE",
      confidence = ifelse(contagion_results$same_direction, 0.8, 0.6)
    )
    
    return(list(contagion = signals))
  },
  
  # Aggregate all signals
  aggregate_signals = function(data_list, arbitrage_results = NULL, anomaly_results = NULL) {
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  SIGNAL GENERATION                                        ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    all_signals <- list()
    
    # Risk signals
    if (!is.null(anomaly_results)) {
      risk_sigs <- SignalGenerator$generate_risk_signals(anomaly_results)
      all_signals <- c(all_signals, risk_sigs)
    }
    
    # Arbitrage signals
    if (!is.null(arbitrage_results)) {
      arb_sigs <- SignalGenerator$generate_arbitrage_signals(arbitrage_results)
      all_signals <- c(all_signals, arb_sigs)
    }
    
    # Correlation signals
    if (!is.null(anomaly_results$correlation_break)) {
      cor_sigs <- SignalGenerator$generate_correlation_signals(anomaly_results$correlation_break)
      all_signals <- c(all_signals, cor_sigs)
    }
    
    # Contagion signals
    if (!is.null(anomaly_results$contagion)) {
      cont_sigs <- SignalGenerator$generate_contagion_signals(anomaly_results$contagion)
      all_signals <- c(all_signals, cont_sigs)
    }
    
    # Combine all signals
    if (length(all_signals) > 0) {
      combined <- do.call(rbind, all_signals)
      combined <- combined[order(combined$timestamp, decreasing = TRUE), ]
      
      cat(sprintf("✓ Generated %d signals\n", nrow(combined)))
      
      # Summary by type
      summary_table <- table(combined$signal_type, combined$severity)
      cat("\nSignal Summary:\n")
      print(summary_table)
      
      return(combined)
    } else {
      cat("✓ No signals generated\n")
      return(data.frame())
    }
  },
  
  # Filter signals by confidence
  filter_by_confidence = function(signals, min_confidence = 0.5) {
    if (nrow(signals) == 0) {
      return(signals)
    }
    
    filtered <- signals[signals$confidence >= min_confidence, ]
    
    cat(sprintf("[SIGNAL] Filtered: %d → %d signals (min confidence: %.2f)\n",
                nrow(signals), nrow(filtered), min_confidence))
    
    return(filtered)
  },
  
  # Get top signals
  get_top_signals = function(signals, n = 10) {
    if (nrow(signals) == 0) {
      return(signals)
    }
    
    # Sort by confidence and severity
    signals$severity_score <- ifelse(signals$severity == "HIGH", 2, 1)
    signals <- signals[order(-signals$confidence, -signals$severity_score), ]
    
    top <- head(signals, n)
    
    cat(sprintf("[SIGNAL] Top %d signals:\n", nrow(top)))
    for (i in 1:nrow(top)) {
      cat(sprintf("  %d. [%s] %s - %s\n", 
                  i, top$severity[i], top$signal_type[i], top$description[i]))
    }
    
    return(top)
  },
  
  # Generate signal report
  generate_report = function(signals) {
    if (nrow(signals) == 0) {
      return("No signals to report")
    }
    
    report <- sprintf(
      "╔════════════════════════════════════════════════════════════╗\n" +
      "║  SIGNAL REPORT - %s                          ║\n" +
      "╚════════════════════════════════════════════════════════════╝\n\n" +
      "Total Signals: %d\n" +
      "High Severity: %d\n" +
      "Medium Severity: %d\n\n" +
      "By Type:\n" +
      "  Risk: %d\n" +
      "  Arbitrage: %d\n" +
      "  Correlation Break: %d\n" +
      "  Divergence: %d\n" +
      "  Contagion: %d\n\n" +
      "Average Confidence: %.2f\n",
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      nrow(signals),
      sum(signals$severity == "HIGH"),
      sum(signals$severity == "MEDIUM"),
      sum(signals$signal_type == "risk"),
      sum(signals$signal_type == "arbitrage"),
      sum(signals$signal_type == "correlation_break"),
      sum(signals$signal_type == "divergence"),
      sum(signals$signal_type == "contagion"),
      mean(signals$confidence)
    )
    
    return(report)
  }
)

cat("✓ Signal Generation Engine loaded\n")
