# ============================================
# ANOMALY DETECTION ENGINE
# Fast real-time scoring with Isolation Forest
# ============================================

library(isotree)
library(dplyr)

# ============================================
# ANOMALY DETECTION MODEL
# ============================================

AnomalyDetectionModel <- list(
  
  model = NULL,
  feature_names = NULL,
  threshold = 0.6,
  adaptive_threshold = TRUE,
  score_history = c(),
  
  # Train Isolation Forest
  train = function(data, contamination = 0.1, ntrees = 100) {
    cat("\n=== TRAINING ISOLATION FOREST ===\n")
    cat("Records:", nrow(data), "\n")
    cat("Features:", ncol(data), "\n")
    cat("Contamination:", contamination, "\n")
    cat("Trees:", ntrees, "\n\n")
    
    # Remove non-numeric columns
    numeric_data <- data[, sapply(data, is.numeric)]
    
    # Remove columns with NA or infinite values
    valid_cols <- sapply(numeric_data, function(x) {
      !any(is.na(x)) && !any(is.infinite(x))
    })
    
    training_data <- numeric_data[, valid_cols]
    AnomalyDetectionModel$feature_names <<- names(training_data)
    
    cat("Training features:", length(AnomalyDetectionModel$feature_names), "\n")
    cat("Features:", paste(head(AnomalyDetectionModel$feature_names, 10), collapse = ", "), "...\n\n")
    
    # Train Isolation Forest
    cat("Training model...\n")
    AnomalyDetectionModel$model <<- isolation.forest(
      training_data,
      ntrees = ntrees,
      sample_size = min(256, nrow(training_data)),
      ndim = 1
    )
    
    # Calculate scores on training data
    scores <- predict(AnomalyDetectionModel$model, training_data, type = "score")
    
    # Set threshold based on contamination
    AnomalyDetectionModel$threshold <<- quantile(scores, 1 - contamination)
    
    cat("✓ Model trained successfully\n")
    cat("  Threshold:", round(AnomalyDetectionModel$threshold, 4), "\n")
    cat("  Score range:", round(min(scores), 4), "-", round(max(scores), 4), "\n\n")
    
    return(AnomalyDetectionModel$model)
  },
  
  # Fast scoring function
  score_fast = function(features) {
    if (is.null(AnomalyDetectionModel$model)) {
      warning("Model not trained. Call train() first.")
      return(NULL)
    }
    
    # Prepare features
    feature_df <- as.data.frame(features)
    
    # Select only training features
    available_features <- intersect(AnomalyDetectionModel$feature_names, names(feature_df))
    
    if (length(available_features) == 0) {
      warning("No matching features found")
      return(NULL)
    }
    
    # Handle missing features
    for (fname in AnomalyDetectionModel$feature_names) {
      if (!(fname %in% names(feature_df))) {
        feature_df[[fname]] <- 0
      }
    }
    
    # Select and order features
    feature_df <- feature_df[, AnomalyDetectionModel$feature_names, drop = FALSE]
    
    # Replace NA/Inf with 0
    feature_df[is.na(feature_df)] <- 0
    feature_df[is.infinite(as.matrix(feature_df))] <- 0
    
    # Predict
    score <- predict(AnomalyDetectionModel$model, feature_df, type = "score")
    
    # Update score history for adaptive threshold
    if (AnomalyDetectionModel$adaptive_threshold) {
      AnomalyDetectionModel$score_history <<- c(AnomalyDetectionModel$score_history, score)
      
      # Keep last 1000 scores
      if (length(AnomalyDetectionModel$score_history) > 1000) {
        AnomalyDetectionModel$score_history <<- tail(AnomalyDetectionModel$score_history, 1000)
      }
      
      # Update threshold (95th percentile)
      if (length(AnomalyDetectionModel$score_history) >= 100) {
        AnomalyDetectionModel$threshold <<- quantile(AnomalyDetectionModel$score_history, 0.95)
      }
    }
    
    # Determine if anomaly
    is_anomaly <- score > AnomalyDetectionModel$threshold
    
    # Risk level
    risk_level <- if (score > AnomalyDetectionModel$threshold * 1.2) {
      "HIGH"
    } else if (score > AnomalyDetectionModel$threshold * 0.8) {
      "MEDIUM"
    } else {
      "LOW"
    }
    
    return(list(
      score = score,
      is_anomaly = is_anomaly,
      risk_level = risk_level,
      threshold = AnomalyDetectionModel$threshold
    ))
  },
  
  # Batch scoring
  score_batch = function(data) {
    if (is.null(AnomalyDetectionModel$model)) {
      warning("Model not trained")
      return(NULL)
    }
    
    # Prepare data
    feature_df <- data[, AnomalyDetectionModel$feature_names, drop = FALSE]
    feature_df[is.na(feature_df)] <- 0
    feature_df[is.infinite(as.matrix(feature_df))] <- 0
    
    # Predict
    scores <- predict(AnomalyDetectionModel$model, feature_df, type = "score")
    
    # Determine anomalies
    is_anomaly <- scores > AnomalyDetectionModel$threshold
    
    return(data.frame(
      score = scores,
      is_anomaly = is_anomaly,
      risk_level = ifelse(scores > AnomalyDetectionModel$threshold * 1.2, "HIGH",
                          ifelse(scores > AnomalyDetectionModel$threshold * 0.8, "MEDIUM", "LOW"))
    ))
  },
  
  # Save model
  save_model = function(filepath = "models/isolation_forest.rds") {
    if (is.null(AnomalyDetectionModel$model)) {
      warning("No model to save")
      return(FALSE)
    }
    
    model_data <- list(
      model = AnomalyDetectionModel$model,
      feature_names = AnomalyDetectionModel$feature_names,
      threshold = AnomalyDetectionModel$threshold,
      adaptive_threshold = AnomalyDetectionModel$adaptive_threshold
    )
    
    saveRDS(model_data, filepath)
    cat("✓ Model saved to:", filepath, "\n")
    return(TRUE)
  },
  
  # Load model
  load_model = function(filepath = "models/isolation_forest.rds") {
    if (!file.exists(filepath)) {
      warning("Model file not found:", filepath)
      return(FALSE)
    }
    
    model_data <- readRDS(filepath)
    
    AnomalyDetectionModel$model <<- model_data$model
    AnomalyDetectionModel$feature_names <<- model_data$feature_names
    AnomalyDetectionModel$threshold <<- model_data$threshold
    AnomalyDetectionModel$adaptive_threshold <<- model_data$adaptive_threshold
    
    cat("✓ Model loaded from:", filepath, "\n")
    cat("  Features:", length(AnomalyDetectionModel$feature_names), "\n")
    cat("  Threshold:", round(AnomalyDetectionModel$threshold, 4), "\n")
    return(TRUE)
  },
  
  # Get model info
  get_info = function() {
    if (is.null(AnomalyDetectionModel$model)) {
      cat("No model trained\n")
      return(NULL)
    }
    
    info <- list(
      trained = !is.null(AnomalyDetectionModel$model),
      n_features = length(AnomalyDetectionModel$feature_names),
      threshold = AnomalyDetectionModel$threshold,
      adaptive = AnomalyDetectionModel$adaptive_threshold,
      score_history_size = length(AnomalyDetectionModel$score_history)
    )
    
    return(info)
  },
  
  # Calibrate threshold
  calibrate_threshold = function(data, target_fpr = 0.05) {
    cat("\n=== CALIBRATING THRESHOLD ===\n")
    cat("Target FPR:", target_fpr, "\n")
    
    if (is.null(AnomalyDetectionModel$model)) {
      warning("Model not trained")
      return(NULL)
    }
    
    # Score data
    scores <- AnomalyDetectionModel$score_batch(data)$score
    
    # Set threshold at (1 - target_fpr) percentile
    new_threshold <- quantile(scores, 1 - target_fpr)
    
    cat("Old threshold:", round(AnomalyDetectionModel$threshold, 4), "\n")
    cat("New threshold:", round(new_threshold, 4), "\n")
    
    AnomalyDetectionModel$threshold <<- new_threshold
    
    cat("✓ Threshold calibrated\n\n")
    return(new_threshold)
  }
)

# ============================================
# REAL-TIME DETECTION ENGINE
# ============================================

RealtimeDetectionEngine <- list(
  
  model = NULL,
  alert_callback = NULL,
  detection_history = data.frame(),
  
  init = function(model = NULL, alert_callback = NULL) {
    RealtimeDetectionEngine$model <<- model
    RealtimeDetectionEngine$alert_callback <<- alert_callback
    cat("✓ Real-time detection engine initialized\n")
  },
  
  detect = function(features) {
    if (is.null(RealtimeDetectionEngine$model)) {
      RealtimeDetectionEngine$model <<- AnomalyDetectionModel
    }
    
    # Score features
    result <- RealtimeDetectionEngine$model$score_fast(features)
    
    if (is.null(result)) {
      return(NULL)
    }
    
    # Add metadata
    detection <- list(
      timestamp = Sys.time(),
      symbol = if (!is.null(features$symbol)) features$symbol else "UNKNOWN",
      price = if (!is.null(features$price)) features$price else NA,
      score = result$score,
      is_anomaly = result$is_anomaly,
      risk_level = result$risk_level,
      threshold = result$threshold
    )
    
    # Log detection
    RealtimeDetectionEngine$detection_history <<- rbind(
      RealtimeDetectionEngine$detection_history,
      as.data.frame(detection)
    )
    
    # Keep last 1000 detections
    if (nrow(RealtimeDetectionEngine$detection_history) > 1000) {
      RealtimeDetectionEngine$detection_history <<- 
        tail(RealtimeDetectionEngine$detection_history, 1000)
    }
    
    # Trigger alert if anomaly
    if (result$is_anomaly && !is.null(RealtimeDetectionEngine$alert_callback)) {
      RealtimeDetectionEngine$alert_callback(detection)
    }
    
    return(detection)
  },
  
  get_stats = function() {
    if (nrow(RealtimeDetectionEngine$detection_history) == 0) {
      cat("No detections yet\n")
      return(NULL)
    }
    
    history <- RealtimeDetectionEngine$detection_history
    
    stats <- list(
      total_detections = nrow(history),
      anomalies = sum(history$is_anomaly),
      anomaly_rate = mean(history$is_anomaly),
      avg_score = mean(history$score),
      high_risk = sum(history$risk_level == "HIGH"),
      medium_risk = sum(history$risk_level == "MEDIUM"),
      low_risk = sum(history$risk_level == "LOW")
    )
    
    return(stats)
  },
  
  print_stats = function() {
    stats <- RealtimeDetectionEngine$get_stats()
    
    if (is.null(stats)) {
      return(NULL)
    }
    
    cat("\n=== DETECTION STATISTICS ===\n")
    cat("Total detections:", stats$total_detections, "\n")
    cat("Anomalies:", stats$anomalies, sprintf("(%.1f%%)\n", stats$anomaly_rate * 100))
    cat("Average score:", round(stats$avg_score, 4), "\n")
    cat("\nRisk Distribution:\n")
    cat("  HIGH:  ", stats$high_risk, "\n")
    cat("  MEDIUM:", stats$medium_risk, "\n")
    cat("  LOW:   ", stats$low_risk, "\n")
  }
)
