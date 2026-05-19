# ============================================
# UTILITY FUNCTIONS
# Helper functions for the system
# ============================================

library(lubridate)

# ============================================
# LOGGING UTILITIES
# ============================================

log_message <- function(message, level = "INFO") {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  log_entry <- paste0("[", timestamp, "] [", level, "] ", message, "\n")
  
  # Print to console
  cat(log_entry)
  
  # Write to log file
  log_dir <- "logs"
  if (!dir.exists(log_dir)) {
    dir.create(log_dir, recursive = TRUE)
  }
  
  log_file <- file.path(log_dir, paste0("system_", Sys.Date(), ".log"))
  cat(log_entry, file = log_file, append = TRUE)
}

# ============================================
# DATA VALIDATION
# ============================================

validate_stock_data <- function(df) {
  required_cols <- c("Date", "Open", "High", "Low", "Close", "Volume")
  
  # Check required columns
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    log_message(paste("Missing columns:", paste(missing_cols, collapse = ", ")), "ERROR")
    return(FALSE)
  }
  
  # Check for NA values
  na_counts <- colSums(is.na(df[, required_cols]))
  if (any(na_counts > 0)) {
    log_message(paste("NA values found:", paste(names(na_counts[na_counts > 0]), collapse = ", ")), "WARNING")
  }
  
  # Check for negative values
  numeric_cols <- c("Open", "High", "Low", "Close", "Volume")
  for (col in numeric_cols) {
    if (any(df[[col]] < 0, na.rm = TRUE)) {
      log_message(paste("Negative values found in", col), "ERROR")
      return(FALSE)
    }
  }
  
  # Check High >= Low
  if (any(df$High < df$Low, na.rm = TRUE)) {
    log_message("High < Low detected", "ERROR")
    return(FALSE)
  }
  
  log_message("Data validation passed", "INFO")
  return(TRUE)
}

# ============================================
# DATE/TIME UTILITIES
# ============================================

is_market_open <- function(timestamp = Sys.time(), market = "US") {
  # Simplified market hours check
  # US Market: 9:30 AM - 4:00 PM EST, Monday-Friday
  
  hour <- hour(timestamp)
  wday <- wday(timestamp)
  
  # Weekend check
  if (wday == 1 || wday == 7) {
    return(FALSE)
  }
  
  # Market hours check (simplified)
  if (hour >= 9 && hour < 16) {
    return(TRUE)
  }
  
  return(FALSE)
}

# ============================================
# PERFORMANCE METRICS
# ============================================

calculate_metrics <- function(actual, predicted) {
  # For anomaly detection evaluation
  
  if (length(actual) != length(predicted)) {
    log_message("Length mismatch in metrics calculation", "ERROR")
    return(NULL)
  }
  
  # Confusion matrix
  tp <- sum(actual == 1 & predicted == 1)
  tn <- sum(actual == 0 & predicted == 0)
  fp <- sum(actual == 0 & predicted == 1)
  fn <- sum(actual == 1 & predicted == 0)
  
  # Metrics
  accuracy <- (tp + tn) / length(actual)
  precision <- ifelse(tp + fp > 0, tp / (tp + fp), 0)
  recall <- ifelse(tp + fn > 0, tp / (tp + fn), 0)
  f1_score <- ifelse(precision + recall > 0, 
                     2 * (precision * recall) / (precision + recall), 0)
  
  metrics <- list(
    accuracy = accuracy,
    precision = precision,
    recall = recall,
    f1_score = f1_score,
    true_positives = tp,
    true_negatives = tn,
    false_positives = fp,
    false_negatives = fn
  )
  
  return(metrics)
}

# ============================================
# DATA EXPORT
# ============================================

export_results <- function(data, filename, format = "csv") {
  output_dir <- "outputs"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  filepath <- file.path(output_dir, filename)
  
  if (format == "csv") {
    write.csv(data, filepath, row.names = FALSE)
  } else if (format == "rds") {
    saveRDS(data, filepath)
  }
  
  log_message(paste("Results exported to", filepath), "INFO")
  return(filepath)
}

# ============================================
# SYSTEM STATUS
# ============================================

get_system_status <- function() {
  status <- list(
    timestamp = Sys.time(),
    r_version = R.version.string,
    memory_used = format(object.size(ls(envir = .GlobalEnv)), units = "MB"),
    data_files = length(list.files("data", pattern = "\\.csv$", recursive = TRUE)),
    log_files = length(list.files("logs", pattern = "\\.log$"))
  )
  
  return(status)
}
