# ============================================
# INTELLIGENCE SCORING SYSTEM
# Combine all signals into unified score
# ============================================

library(dplyr)

# ============================================
# INTELLIGENCE SCORER
# ============================================

IntelligenceScorer <- list(
  
  # Scoring weights
  weights = list(
    anomaly_score = 0.4,
    correlation_break = 0.3,
    arbitrage_signal = 0.2,
    contagion_risk = 0.1
  ),
  
  # Calculate composite intelligence score
  calculate_score = function(anomaly_score = 0, correlation_break = 0, 
                            arbitrage_signal = 0, contagion_risk = 0) {
    
    # Normalize inputs to 0-1 range
    anomaly_norm <- pmin(pmax(anomaly_score, 0), 1)
    correlation_norm <- pmin(pmax(correlation_break, 0), 1)
    arbitrage_norm <- pmin(pmax(arbitrage_signal, 0), 1)
    contagion_norm <- pmin(pmax(contagion_risk, 0), 1)
    
    # Weighted sum
    final_score <- 
      IntelligenceScorer$weights$anomaly_score * anomaly_norm +
      IntelligenceScorer$weights$correlation_break * correlation_norm +
      IntelligenceScorer$weights$arbitrage_signal * arbitrage_norm +
      IntelligenceScorer$weights$contagion_risk * contagion_norm
    
    return(final_score)
  },
  
  # Score from anomaly results
  score_from_anomalies = function(anomaly_results) {
    if (is.null(anomaly_results) || length(anomaly_results) == 0) {
      return(0)
    }
    
    # Count anomalies by severity
    total_anomalies <- 0
    high_severity <- 0
    
    for (result in anomaly_results) {
      if (!is.null(result) && is.data.frame(result) && nrow(result) > 0) {
        total_anomalies <- total_anomalies + nrow(result)
        
        if ("severity" %in% names(result)) {
          high_severity <- high_severity + sum(result$severity > 2, na.rm = TRUE)
        }
      }
    }
    
    # Normalize to 0-1
    anomaly_score <- pmin(total_anomalies / 10, 1)
    severity_boost <- pmin(high_severity / 5, 0.3)
    
    return(pmin(anomaly_score + severity_boost, 1))
  },
  
  # Score from correlation breakdown
  score_from_correlation = function(correlation_results) {
    if (is.null(correlation_results) || length(correlation_results) == 0) {
      return(0)
    }
    
    total_breaks <- 0
    avg_severity <- 0
    
    for (result in correlation_results) {
      if (!is.null(result) && is.data.frame(result) && nrow(result) > 0) {
        total_breaks <- total_breaks + nrow(result)
        
        if ("severity" %in% names(result)) {
          avg_severity <- avg_severity + mean(result$severity, na.rm = TRUE)
        }
      }
    }
    
    if (length(correlation_results) > 0) {
      avg_severity <- avg_severity / length(correlation_results)
    }
    
    # Normalize
    break_score <- pmin(total_breaks / 5, 0.7)
    severity_score <- pmin(avg_severity / 3, 0.3)
    
    return(pmin(break_score + severity_score, 1))
  },
  
  # Score from arbitrage opportunities
  score_from_arbitrage = function(arbitrage_results) {
    if (is.null(arbitrage_results) || nrow(arbitrage_results) == 0) {
      return(0)
    }
    
    # Count profitable opportunities
    profitable <- sum(arbitrage_results$profit_potential > 0, na.rm = TRUE)
    
    # Average profit potential
    avg_profit <- mean(arbitrage_results$profit_potential[
      arbitrage_results$profit_potential > 0
    ], na.rm = TRUE)
    
    # Normalize
    opp_score <- pmin(profitable / 10, 0.6)
    profit_score <- pmin(avg_profit / 2, 0.4)
    
    return(pmin(opp_score + profit_score, 1))
  },
  
  # Score from contagion risk
  score_from_contagion = function(contagion_results) {
    if (is.null(contagion_results) || nrow(contagion_results) == 0) {
      return(0)
    }
    
    # Count contagion events
    n_events <- nrow(contagion_results)
    
    # Check if same direction (more concerning)
    same_dir <- sum(contagion_results$same_direction, na.rm = TRUE)
    
    # Normalize
    event_score <- pmin(n_events / 5, 0.7)
    direction_score <- pmin(same_dir / n_events, 0.3)
    
    return(pmin(event_score + direction_score, 1))
  },
  
  # Calculate comprehensive intelligence score
  calculate_comprehensive_score = function(anomaly_results = NULL, 
                                          arbitrage_results = NULL,
                                          correlation_results = NULL,
                                          contagion_results = NULL) {
    
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat("║  INTELLIGENCE SCORING                                     ║\n")
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    # Calculate component scores
    anomaly_score <- IntelligenceScorer$score_from_anomalies(anomaly_results)
    correlation_score <- IntelligenceScorer$score_from_correlation(correlation_results)
    arbitrage_score <- IntelligenceScorer$score_from_arbitrage(arbitrage_results)
    contagion_score <- IntelligenceScorer$score_from_contagion(contagion_results)
    
    # Calculate final score
    final_score <- IntelligenceScorer$calculate_score(
      anomaly_score = anomaly_score,
      correlation_break = correlation_score,
      arbitrage_signal = arbitrage_score,
      contagion_risk = contagion_score
    )
    
    # Determine risk level
    risk_level <- if (final_score > 0.7) {
      "CRITICAL"
    } else if (final_score > 0.5) {
      "HIGH"
    } else if (final_score > 0.3) {
      "MEDIUM"
    } else {
      "LOW"
    }
    
    # Print breakdown
    cat("Component Scores:\n")
    cat(sprintf("  Anomaly Score:      %.3f (weight: %.1f%%)\n", 
                anomaly_score, IntelligenceScorer$weights$anomaly_score * 100))
    cat(sprintf("  Correlation Break:  %.3f (weight: %.1f%%)\n", 
                correlation_score, IntelligenceScorer$weights$correlation_break * 100))
    cat(sprintf("  Arbitrage Signal:   %.3f (weight: %.1f%%)\n", 
                arbitrage_score, IntelligenceScorer$weights$arbitrage_signal * 100))
    cat(sprintf("  Contagion Risk:     %.3f (weight: %.1f%%)\n", 
                contagion_score, IntelligenceScorer$weights$contagion_risk * 100))
    cat("\n")
    cat(sprintf("═══════════════════════════════════════════════════════════\n"))
    cat(sprintf("  FINAL INTELLIGENCE SCORE: %.3f (%s)\n", final_score, risk_level))
    cat(sprintf("═══════════════════════════════════════════════════════════\n\n"))
    
    return(list(
      final_score = final_score,
      risk_level = risk_level,
      components = list(
        anomaly = anomaly_score,
        correlation = correlation_score,
        arbitrage = arbitrage_score,
        contagion = contagion_score
      ),
      timestamp = Sys.time()
    ))
  },
  
  # Update weights dynamically
  update_weights = function(anomaly = NULL, correlation = NULL, 
                           arbitrage = NULL, contagion = NULL) {
    
    if (!is.null(anomaly)) IntelligenceScorer$weights$anomaly_score <<- anomaly
    if (!is.null(correlation)) IntelligenceScorer$weights$correlation_break <<- correlation
    if (!is.null(arbitrage)) IntelligenceScorer$weights$arbitrage_signal <<- arbitrage
    if (!is.null(contagion)) IntelligenceScorer$weights$contagion_risk <<- contagion
    
    # Normalize to sum to 1
    total <- sum(unlist(IntelligenceScorer$weights))
    IntelligenceScorer$weights <<- lapply(IntelligenceScorer$weights, function(w) w / total)
    
    cat("[SCORING] Weights updated and normalized\n")
  },
  
  # Generate scoring history
  track_scores = function(score_history, new_score) {
    score_history <- c(score_history, new_score$final_score)
    
    # Keep last 100 scores
    if (length(score_history) > 100) {
      score_history <- tail(score_history, 100)
    }
    
    return(score_history)
  },
  
  # Analyze score trends
  analyze_trends = function(score_history) {
    if (length(score_history) < 10) {
      return(list(trend = "insufficient_data"))
    }
    
    # Calculate trend
    recent <- tail(score_history, 10)
    older <- head(tail(score_history, 20), 10)
    
    recent_avg <- mean(recent)
    older_avg <- mean(older)
    
    trend <- if (recent_avg > older_avg * 1.2) {
      "increasing"
    } else if (recent_avg < older_avg * 0.8) {
      "decreasing"
    } else {
      "stable"
    }
    
    return(list(
      trend = trend,
      recent_avg = recent_avg,
      older_avg = older_avg,
      change_pct = (recent_avg - older_avg) / older_avg * 100
    ))
  }
)

cat("✓ Intelligence Scoring System loaded\n")
