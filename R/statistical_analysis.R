# ============================================
# STATISTICAL ANALYSIS ENGINE
# Comprehensive data analysis before ML
# ============================================

library(data.table)
library(ggplot2)
library(tseries)

StatisticalAnalysis <- list(
  
  # Summary statistics
  compute_summary = function(data) {
    
    numeric_cols <- names(data)[sapply(data, is.numeric)]
    
    summary_list <- list()
    
    for (col in numeric_cols) {
      summary_list[[col]] <- list(
        mean = mean(data[[col]], na.rm = TRUE),
        median = median(data[[col]], na.rm = TRUE),
        sd = sd(data[[col]], na.rm = TRUE),
        min = min(data[[col]], na.rm = TRUE),
        max = max(data[[col]], na.rm = TRUE),
        q25 = quantile(data[[col]], 0.25, na.rm = TRUE),
        q75 = quantile(data[[col]], 0.75, na.rm = TRUE),
        skewness = moments::skewness(data[[col]], na.rm = TRUE),
        kurtosis = moments::kurtosis(data[[col]], na.rm = TRUE),
        na_count = sum(is.na(data[[col]]))
      )
    }
    
    return(summary_list)
  },
  
  # Distribution analysis
  analyze_distribution = function(data, column) {
    
    values <- data[[column]][!is.na(data[[column]])]
    
    # Normality tests
    shapiro_test <- tryCatch({
      if (length(values) <= 5000) {
        shapiro.test(values)
      } else {
        shapiro.test(sample(values, 5000))
      }
    }, error = function(e) NULL)
    
    # Histogram data
    hist_data <- hist(values, plot = FALSE, breaks = 50)
    
    result <- list(
      column = column,
      n = length(values),
      mean = mean(values),
      sd = sd(values),
      shapiro_p = if (!is.null(shapiro_test)) shapiro_test$p.value else NA,
      is_normal = if (!is.null(shapiro_test)) shapiro_test$p.value > 0.05 else NA,
      hist_breaks = hist_data$breaks,
      hist_counts = hist_data$counts
    )
    
    return(result)
  },
  
  # Correlation analysis
  compute_correlations = function(data) {
    
    numeric_cols <- names(data)[sapply(data, is.numeric)]
    numeric_data <- data[, numeric_cols, with = FALSE]
    
    cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs")
    
    # Find high correlations
    high_cor <- which(abs(cor_matrix) > 0.7 & abs(cor_matrix) < 1, arr.ind = TRUE)
    
    high_cor_pairs <- data.frame(
      var1 = rownames(cor_matrix)[high_cor[,1]],
      var2 = colnames(cor_matrix)[high_cor[,2]],
      correlation = cor_matrix[high_cor]
    )
    
    return(list(
      matrix = cor_matrix,
      high_correlations = high_cor_pairs
    ))
  },
  
  # Stationarity test
  test_stationarity = function(data, column) {
    
    values <- data[[column]][!is.na(data[[column]])]
    
    # ADF test
    adf_test <- tryCatch({
      adf.test(values)
    }, error = function(e) {
      list(statistic = NA, p.value = NA, alternative = "stationary")
    })
    
    # KPSS test
    kpss_test <- tryCatch({
      kpss.test(values)
    }, error = function(e) {
      list(statistic = NA, p.value = NA)
    })
    
    result <- list(
      column = column,
      adf_statistic = adf_test$statistic,
      adf_p_value = adf_test$p.value,
      is_stationary_adf = adf_test$p.value < 0.05,
      kpss_statistic = kpss_test$statistic,
      kpss_p_value = kpss_test$p.value,
      is_stationary_kpss = kpss_test$p.value > 0.05
    )
    
    return(result)
  },
  
  # Autocorrelation analysis
  analyze_autocorrelation = function(data, column, max_lag = 50) {
    
    values <- data[[column]][!is.na(data[[column]])]
    
    acf_result <- acf(values, lag.max = max_lag, plot = FALSE)
    pacf_result <- pacf(values, lag.max = max_lag, plot = FALSE)
    
    return(list(
      acf = as.numeric(acf_result$acf),
      pacf = as.numeric(pacf_result$acf),
      lags = as.numeric(acf_result$lag)
    ))
  },
  
  # Outlier detection
  detect_outliers = function(data, column, method = "iqr") {
    
    values <- data[[column]][!is.na(data[[column]])]
    
    if (method == "iqr") {
      q1 <- quantile(values, 0.25)
      q3 <- quantile(values, 0.75)
      iqr <- q3 - q1
      
      lower_bound <- q1 - 1.5 * iqr
      upper_bound <- q3 + 1.5 * iqr
      
      outliers <- values < lower_bound | values > upper_bound
      
    } else if (method == "zscore") {
      z_scores <- abs((values - mean(values)) / sd(values))
      outliers <- z_scores > 3
    }
    
    return(list(
      n_outliers = sum(outliers),
      outlier_rate = mean(outliers),
      outlier_indices = which(outliers),
      lower_bound = if (method == "iqr") lower_bound else NA,
      upper_bound = if (method == "iqr") upper_bound else NA
    ))
  },
  
  # Complete analysis
  analyze_dataset = function(data, symbol = "Unknown") {
    
    cat(sprintf("\n=== Analyzing %s ===\n", symbol))
    
    results <- list(
      symbol = symbol,
      n_records = nrow(data),
      n_features = ncol(data),
      date_range = c(min(data$Date, na.rm = TRUE), max(data$Date, na.rm = TRUE))
    )
    
    # Summary statistics
    cat("Computing summary statistics...\n")
    results$summary <- StatisticalAnalysis$compute_summary(data)
    
    # Distribution analysis for key columns
    cat("Analyzing distributions...\n")
    key_cols <- c("Close Price", "No.of Shares", "Return")
    key_cols <- key_cols[key_cols %in% names(data)]
    
    results$distributions <- lapply(key_cols, function(col) {
      StatisticalAnalysis$analyze_distribution(data, col)
    })
    names(results$distributions) <- key_cols
    
    # Correlation analysis
    cat("Computing correlations...\n")
    results$correlations <- StatisticalAnalysis$compute_correlations(data)
    
    # Stationarity tests
    cat("Testing stationarity...\n")
    results$stationarity <- lapply(key_cols, function(col) {
      StatisticalAnalysis$test_stationarity(data, col)
    })
    names(results$stationarity) <- key_cols
    
    # Autocorrelation
    cat("Analyzing autocorrelation...\n")
    if ("Close Price" %in% names(data)) {
      results$autocorrelation <- StatisticalAnalysis$analyze_autocorrelation(data, "Close Price")
    }
    
    # Outlier detection
    cat("Detecting outliers...\n")
    results$outliers <- lapply(key_cols, function(col) {
      StatisticalAnalysis$detect_outliers(data, col, method = "iqr")
    })
    names(results$outliers) <- key_cols
    
    cat("✓ Analysis complete\n")
    
    return(results)
  },
  
  # Print report
  print_report = function(results) {
    
    cat("\n╔════════════════════════════════════════════════════════════╗\n")
    cat(sprintf("║  STATISTICAL ANALYSIS REPORT: %-28s ║\n", results$symbol))
    cat("╚════════════════════════════════════════════════════════════╝\n\n")
    
    cat(sprintf("Dataset: %d records, %d features\n", results$n_records, results$n_features))
    cat(sprintf("Date range: %s to %s\n\n", results$date_range[1], results$date_range[2]))
    
    # Summary statistics
    cat("SUMMARY STATISTICS:\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    for (col in names(results$summary)[1:min(5, length(results$summary))]) {
      s <- results$summary[[col]]
      cat(sprintf("\n%s:\n", col))
      cat(sprintf("  Mean: %.2f | Median: %.2f | SD: %.2f\n", s$mean, s$median, s$sd))
      cat(sprintf("  Range: [%.2f, %.2f]\n", s$min, s$max))
      cat(sprintf("  Skewness: %.2f | Kurtosis: %.2f\n", s$skewness, s$kurtosis))
    }
    
    # Distribution
    cat("\n\nDISTRIBUTION ANALYSIS:\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    for (col in names(results$distributions)) {
      d <- results$distributions[[col]]
      cat(sprintf("\n%s:\n", col))
      cat(sprintf("  Normal: %s (p=%.4f)\n", 
                  ifelse(d$is_normal, "Yes", "No"), d$shapiro_p))
    }
    
    # Stationarity
    cat("\n\nSTATIONARITY TESTS:\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    for (col in names(results$stationarity)) {
      s <- results$stationarity[[col]]
      cat(sprintf("\n%s:\n", col))
      cat(sprintf("  ADF Test: %s (p=%.4f)\n", 
                  ifelse(s$is_stationary_adf, "Stationary", "Non-stationary"), s$adf_p_value))
      cat(sprintf("  KPSS Test: %s (p=%.4f)\n", 
                  ifelse(s$is_stationary_kpss, "Stationary", "Non-stationary"), s$kpss_p_value))
    }
    
    # Outliers
    cat("\n\nOUTLIER DETECTION:\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    for (col in names(results$outliers)) {
      o <- results$outliers[[col]]
      cat(sprintf("\n%s:\n", col))
      cat(sprintf("  Outliers: %d (%.2f%%)\n", o$n_outliers, o$outlier_rate * 100))
    }
    
    # High correlations
    cat("\n\nHIGH CORRELATIONS (|r| > 0.7):\n")
    cat("─────────────────────────────────────────────────────────────\n")
    
    if (nrow(results$correlations$high_correlations) > 0) {
      hc <- head(results$correlations$high_correlations, 10)
      for (i in 1:nrow(hc)) {
        cat(sprintf("  %s <-> %s: %.3f\n", hc$var1[i], hc$var2[i], hc$correlation[i]))
      }
    } else {
      cat("  None found\n")
    }
    
    cat("\n")
  }
)

cat("✓ Statistical Analysis module loaded\n")
