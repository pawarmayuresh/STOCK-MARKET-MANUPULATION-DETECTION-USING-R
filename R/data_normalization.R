# ============================================
# DATA NORMALIZATION ENGINE
# Universal schema converter
# ============================================

library(dplyr)

# ============================================
# UNIVERSAL DATA SCHEMA
# timestamp | symbol | price | volume | market | source | latency
# ============================================

DataNormalizer <- list(
  
  # Standard schema definition
  schema = c("timestamp", "symbol", "price", "volume", "open", "high", "low", 
             "close", "market", "source", "latency"),
  
  # Normalize raw data to universal schema
  normalize = function(data, market, source = "unknown") {
    cat(sprintf("[NORMALIZE] Processing %d records from %s/%s\n", 
                nrow(data), market, source))
    
    start_time <- Sys.time()
    
    # Ensure required columns exist
    if (!"timestamp" %in% names(data)) {
      data$timestamp <- Sys.time()
    }
    
    # Normalize timestamp format
    data$timestamp <- DataNormalizer$normalize_timestamp(data$timestamp)
    
    # Add price if missing (use close)
    if (!"price" %in% names(data) && "close" %in% names(data)) {
      data$price <- data$close
    }
    
    # Normalize volume units
    data$volume <- DataNormalizer$normalize_volume(data$volume, market)
    
    # Add metadata
    data$market <- market
    data$source <- source
    data$latency <- as.numeric(Sys.time() - start_time, units = "secs")
    
    # Ensure all schema columns exist
    for (col in DataNormalizer$schema) {
      if (!col %in% names(data)) {
        data[[col]] <- NA
      }
    }
    
    # Select and order columns
    normalized <- data[, DataNormalizer$schema]
    
    # Remove invalid rows
    normalized <- normalized[!is.na(normalized$timestamp) & 
                            !is.na(normalized$price), ]
    
    cat(sprintf("[NORMALIZE] ✓ Output: %d valid records\n", nrow(normalized)))
    
    return(normalized)
  },
  
  # Normalize timestamp to POSIXct UTC
  normalize_timestamp = function(timestamps) {
    if (is.character(timestamps)) {
      # Try multiple formats
      formats <- c(
        "%Y-%m-%dT%H:%M:%OS",
        "%Y-%m-%d %H:%M:%S",
        "%m/%d/%Y %H:%M:%S"
      )
      
      for (fmt in formats) {
        result <- tryCatch({
          as.POSIXct(timestamps, format = fmt, tz = "UTC")
        }, error = function(e) NULL)
        
        if (!is.null(result) && !all(is.na(result))) {
          return(result)
        }
      }
    }
    
    if (is.numeric(timestamps)) {
      # Unix timestamp
      return(as.POSIXct(timestamps, origin = "1970-01-01", tz = "UTC"))
    }
    
    if (inherits(timestamps, "POSIXct")) {
      # Already POSIXct, just ensure UTC
      return(as.POSIXct(format(timestamps, tz = "UTC"), tz = "UTC"))
    }
    
    return(timestamps)
  },
  
  # Normalize volume units
  normalize_volume = function(volume, market) {
    # Ensure numeric
    volume <- as.numeric(volume)
    
    # Market-specific normalization
    if (market == "crypto") {
      # Crypto volumes are typically in base currency
      # Convert to USD equivalent if needed
      volume <- volume  # Already in USD for USDT pairs
    } else if (market == "stock") {
      # Stock volumes are in shares
      # Keep as is
      volume <- volume
    }
    
    # Remove invalid values
    volume[is.na(volume) | is.infinite(volume)] <- 0
    
    return(volume)
  },
  
  # Normalize currency
  normalize_currency = function(price, from_currency, to_currency = "USD") {
    # Simplified - in production, use real exchange rates
    if (from_currency == to_currency) {
      return(price)
    }
    
    # Example conversion rates (should be fetched from API)
    rates <- list(
      INR = 0.012,  # INR to USD
      EUR = 1.10,   # EUR to USD
      GBP = 1.27    # GBP to USD
    )
    
    if (from_currency %in% names(rates)) {
      return(price * rates[[from_currency]])
    }
    
    return(price)
  },
  
  # Batch normalize multiple datasets
  normalize_batch = function(data_list) {
    normalized_list <- list()
    
    for (name in names(data_list)) {
      data <- data_list[[name]]
      
      if (!is.null(data) && nrow(data) > 0) {
        market <- unique(data$market)[1]
        source <- unique(data$source)[1]
        
        normalized_list[[name]] <- DataNormalizer$normalize(data, market, source)
      }
    }
    
    return(normalized_list)
  },
  
  # Merge normalized datasets
  merge_normalized = function(data_list) {
    if (length(data_list) == 0) {
      return(data.frame())
    }
    
    merged <- do.call(rbind, data_list)
    
    # Sort by timestamp
    merged <- merged[order(merged$timestamp), ]
    
    # Reset row names
    rownames(merged) <- NULL
    
    cat(sprintf("[NORMALIZE] Merged %d datasets → %d total records\n", 
                length(data_list), nrow(merged)))
    
    return(merged)
  },
  
  # Validate normalized data
  validate = function(data) {
    issues <- list()
    
    # Check for missing timestamps
    if (any(is.na(data$timestamp))) {
      issues <- c(issues, sprintf("Missing timestamps: %d rows", 
                                 sum(is.na(data$timestamp))))
    }
    
    # Check for missing prices
    if (any(is.na(data$price))) {
      issues <- c(issues, sprintf("Missing prices: %d rows", 
                                 sum(is.na(data$price))))
    }
    
    # Check for negative volumes
    if (any(data$volume < 0, na.rm = TRUE)) {
      issues <- c(issues, sprintf("Negative volumes: %d rows", 
                                 sum(data$volume < 0, na.rm = TRUE)))
    }
    
    # Check for duplicate timestamps per symbol
    dup_check <- data %>%
      group_by(symbol, timestamp) %>%
      summarise(count = n(), .groups = 'drop') %>%
      filter(count > 1)
    
    if (nrow(dup_check) > 0) {
      issues <- c(issues, sprintf("Duplicate timestamps: %d cases", nrow(dup_check)))
    }
    
    if (length(issues) > 0) {
      cat("[VALIDATE] ⚠ Issues found:\n")
      for (issue in issues) {
        cat(sprintf("  • %s\n", issue))
      }
      return(FALSE)
    } else {
      cat("[VALIDATE] ✓ Data quality OK\n")
      return(TRUE)
    }
  }
)

cat("✓ Data Normalization Engine loaded\n")
