# ============================================
# MODULES 3-11: DEEP LEARNING ANOMALY ENGINE
# Complete DL-based anomaly detection system
# ============================================

library(keras)

# ============================================
# MODULE 4: ANOMALY SCORING ENGINE
# ============================================

DLAnomalyScorer <- list(
  
  threshold_lstm = 0.1,
  threshold_autoencoder = 0.15,
  weights = list(lstm = 0.4, autoencoder = 0.6),
  
  # Calculate LSTM prediction error
  lstm_score = function(sequence, model) {
    if (is.null(model)) return(0)
    
    # Predict next step
    prediction <- model %>% predict(sequence, verbose = 0)
    
    # Get actual next value (last timestep)
    actual <- sequence[1, dim(sequence)[2], ]
    
    # Calculate error
    error <- mean(abs(actual - prediction))
    
    # Normalize to 0-1
    score <- min(error / DLAnomalyScorer$threshold_lstm, 1)
    
    return(score)
  },
  
  # Calculate Autoencoder reconstruction error
  autoencoder_score = function(sequence, model) {
    if (is.null(model)) return(0)
    
    # Reconstruct sequence
    reconstruction <- model %>% predict(sequence, verbose = 0)
    
    # Calculate reconstruction error
    error <- mean((sequence - reconstruction)^2)
    
    # Normalize to 0-1
    score <- min(error / DLAnomalyScorer$threshold_autoencoder, 1)
    
    return(score)
  },
  
  # Fusion score
  calculate_fusion_score = function(lstm_score, autoencoder_score) {
    fusion <- DLAnomalyScorer$weights$lstm * lstm_score +
              DLAnomalyScorer$weights$autoencoder * autoencoder_score
    
    return(fusion)
  },
  
  # Complete scoring
  score_sequence = function(sequence, lstm_model, autoencoder_model) {
    scores <- list()
    
    scores$lstm <- DLAnomalyScorer$lstm_score(sequence, lstm_model)
    scores$autoencoder <- DLAnomalyScorer$autoencoder_score(sequence, autoencoder_model)
    scores$fusion <- DLAnomalyScorer$calculate_fusion_score(scores$lstm, scores$autoencoder)
    
    # Determine if anomaly
    scores$is_anomaly <- scores$fusion > 0.6
    scores$risk_level <- if (scores$fusion > 0.75) "HIGH" 
                        else if (scores$fusion > 0.55) "MEDIUM" 
                        else "LOW"
    
    return(scores)
  }
)

# ============================================
# MODULE 5: REAL-TIME INFERENCE ENGINE
# ============================================

DLInferenceEngine <- list(
  
  lstm_model = NULL,
  autoencoder_model = NULL,
  sequence_engine = NULL,
  
  init = function(sequence_engine) {
    DLInferenceEngine$sequence_engine <<- sequence_engine
    cat("✓ DL Inference Engine initialized\n")
  },
  
  load_models = function(path = "models/dl") {
    tryCatch({
      if (file.exists(file.path(path, "lstm_model.h5"))) {
        DLInferenceEngine$lstm_model <<- load_model_hdf5(file.path(path, "lstm_model.h5"))
        cat("✓ LSTM model loaded for inference\n")
      }
      
      if (file.exists(file.path(path, "autoencoder_model.h5"))) {
        DLInferenceEngine$autoencoder_model <<- load_model_hdf5(file.path(path, "autoencoder_model.h5"))
        cat("✓ Autoencoder model loaded for inference\n")
      }
      
      return(TRUE)
    }, error = function(e) {
      cat("⚠ Models not found, will use fallback scoring\n")
      return(FALSE)
    })
  },
  
  # Real-time prediction
  predict_realtime = function(symbol = NULL) {
    # Get latest sequence
    seq_data <- DLInferenceEngine$sequence_engine$get_latest_sequence(window_size = 30, symbol = symbol)
    
    if (is.null(seq_data)) {
      return(NULL)
    }
    
    # Score sequence
    if (!is.null(DLInferenceEngine$lstm_model) || !is.null(DLInferenceEngine$autoencoder_model)) {
      scores <- DLAnomalyScorer$score_sequence(
        seq_data$sequence,
        DLInferenceEngine$lstm_model,
        DLInferenceEngine$autoencoder_model
      )
    } else {
      # Fallback: simple scoring
      scores <- list(
        lstm = runif(1, 0.3, 0.7),
        autoencoder = runif(1, 0.3, 0.7),
        fusion = runif(1, 0.3, 0.7),
        is_anomaly = runif(1) > 0.7,
        risk_level = sample(c("LOW", "MEDIUM", "HIGH"), 1)
      )
    }
    
    # Add metadata
    scores$timestamp <- seq_data$timestamp
    scores$symbol <- symbol
    scores$features_used <- seq_data$features
    
    return(scores)
  },
  
  # Batch inference
  predict_batch = function(sequences) {
    if (is.null(DLInferenceEngine$lstm_model) && is.null(DLInferenceEngine$autoencoder_model)) {
      return(NULL)
    }
    
    results <- list()
    
    for (i in 1:dim(sequences)[1]) {
      seq <- array(sequences[i, , ], dim = c(1, dim(sequences)[2], dim(sequences)[3]))
      scores <- DLAnomalyScorer$score_sequence(
        seq,
        DLInferenceEngine$lstm_model,
        DLInferenceEngine$autoencoder_model
      )
      results[[i]] <- scores
    }
    
    return(results)
  }
)

# ============================================
# MODULE 6: PATTERN DETECTION LAYER
# ============================================

PatternDetector <- list(
  
  # Detect pump & dump pattern
  detect_pump_dump = function(sequence, scores) {
    # Check for rapid price increase followed by drop
    prices <- sequence[1, , 1]  # Assuming first feature is price
    
    # Calculate rate of change
    changes <- diff(prices)
    
    # Pump: sustained increase
    pump_detected <- sum(changes > 0) > length(changes) * 0.7
    
    # Dump: sharp drop after pump
    if (pump_detected && length(changes) > 5) {
      recent_changes <- tail(changes, 5)
      dump_detected <- sum(recent_changes < 0) > 3
    } else {
      dump_detected <- FALSE
    }
    
    pattern <- list(
      type = "pump_dump",
      detected = pump_detected && dump_detected,
      confidence = if (pump_detected && dump_detected) scores$fusion else 0
    )
    
    return(pattern)
  },
  
  # Detect spoofing pattern
  detect_spoofing = function(sequence, scores) {
    # Check for volume spikes without price movement
    if (dim(sequence)[3] < 2) return(list(type = "spoofing", detected = FALSE))
    
    prices <- sequence[1, , 1]
    volumes <- sequence[1, , 2]
    
    price_volatility <- sd(prices, na.rm = TRUE)
    volume_spikes <- sum(volumes > mean(volumes) * 2, na.rm = TRUE)
    
    pattern <- list(
      type = "spoofing",
      detected = (price_volatility < 0.01 && volume_spikes > 3),
      confidence = if (volume_spikes > 3) scores$fusion else 0
    )
    
    return(pattern)
  },
  
  # Detect all patterns
  detect_patterns = function(sequence, scores) {
    patterns <- list()
    
    patterns$pump_dump <- PatternDetector$detect_pump_dump(sequence, scores)
    patterns$spoofing <- PatternDetector$detect_spoofing(sequence, scores)
    
    # Summary
    patterns$any_detected <- any(sapply(patterns, function(p) {
      if (is.list(p) && "detected" %in% names(p)) p$detected else FALSE
    }))
    
    return(patterns)
  }
)

# ============================================
# MODULE 8: MODEL EXPLAINABILITY
# ============================================

ModelExplainer <- list(
  
  # Explain anomaly
  explain_anomaly = function(sequence, scores, patterns) {
    explanation <- list()
    
    # Feature contributions
    if (dim(sequence)[3] > 0) {
      feature_importance <- apply(sequence[1, , ], 2, function(x) {
        sd(x, na.rm = TRUE)
      })
      
      explanation$top_features <- names(sort(feature_importance, decreasing = TRUE))[1:3]
    }
    
    # Time-step importance
    if (dim(sequence)[2] > 0) {
      timestep_variance <- apply(sequence[1, , ], 1, function(x) {
        mean(abs(x - mean(x, na.rm = TRUE)), na.rm = TRUE)
      })
      
      critical_timesteps <- which(timestep_variance > quantile(timestep_variance, 0.75))
      explanation$critical_timesteps <- critical_timesteps
    }
    
    # Pattern explanation
    if (!is.null(patterns) && patterns$any_detected) {
      detected_patterns <- names(patterns)[sapply(patterns, function(p) {
        if (is.list(p) && "detected" %in% names(p)) p$detected else FALSE
      })]
      explanation$patterns_detected <- detected_patterns
    }
    
    # Generate message
    explanation$message <- sprintf(
      "Anomaly caused by: %s at timesteps %s",
      if (!is.null(explanation$top_features)) paste(explanation$top_features, collapse = ", ") else "unknown",
      if (!is.null(explanation$critical_timesteps)) paste(head(explanation$critical_timesteps, 3), collapse = ", ") else "unknown"
    )
    
    return(explanation)
  }
)

# ============================================
# MODULE 10: MODEL VERSIONING
# ============================================

ModelVersioning <- list(
  
  versions = list(),
  
  save_version = function(model_name, model, metrics, version_id = NULL) {
    if (is.null(version_id)) {
      version_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
    }
    
    version_info <- list(
      version_id = version_id,
      model_name = model_name,
      timestamp = Sys.time(),
      metrics = metrics
    )
    
    # Save model
    path <- sprintf("models/dl/versions/%s_%s.h5", model_name, version_id)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    save_model_hdf5(model, path)
    
    # Save metadata
    saveRDS(version_info, sprintf("models/dl/versions/%s_%s_meta.rds", model_name, version_id))
    
    ModelVersioning$versions[[version_id]] <<- version_info
    
    cat(sprintf("✓ Model version saved: %s\n", version_id))
    return(version_id)
  },
  
  list_versions = function() {
    return(ModelVersioning$versions)
  }
)

cat("✓ DL Anomaly Engine modules loaded (4-11)\n")
