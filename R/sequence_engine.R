# ============================================
# MODULE 1: SEQUENCE DATA ENGINE
# Convert streaming data to model-ready sequences
# ============================================

library(data.table)

SequenceEngine <- list(
  
  buffer = NULL,
  window_sizes = list(
    short = 10,    # 10 time steps (seconds)
    medium = 30,   # 30 time steps (minutes)
    long = 60      # 60 time steps (hours)
  ),
  
  init = function(buffer_size = 1000) {
    SequenceEngine$buffer <<- data.frame()
    cat("✓ Sequence Engine initialized\n")
    cat(sprintf("  Window sizes: Short=%d, Medium=%d, Long=%d\n",
               SequenceEngine$window_sizes$short,
               SequenceEngine$window_sizes$medium,
               SequenceEngine$window_sizes$long))
  },
  
  # Add data to buffer
  add_data = function(data) {
    if (is.null(SequenceEngine$buffer) || nrow(SequenceEngine$buffer) == 0) {
      SequenceEngine$buffer <<- data
    } else {
      SequenceEngine$buffer <<- rbind(SequenceEngine$buffer, data)
    }
    
    # Keep last 1000 records
    if (nrow(SequenceEngine$buffer) > 1000) {
      SequenceEngine$buffer <<- tail(SequenceEngine$buffer, 1000)
    }
  },
  
  # Create sequences from data
  create_sequences = function(data, window_size, features) {
    if (nrow(data) < window_size) {
      return(NULL)
    }
    
    n_sequences <- nrow(data) - window_size + 1
    sequences <- array(0, dim = c(n_sequences, window_size, length(features)))
    
    for (i in 1:n_sequences) {
      window_data <- data[i:(i + window_size - 1), features, drop = FALSE]
      sequences[i, , ] <- as.matrix(window_data)
    }
    
    return(sequences)
  },
  
  # Multi-resolution sequences
  create_multi_resolution = function(symbol = NULL) {
    data <- if (!is.null(symbol)) {
      SequenceEngine$buffer[SequenceEngine$buffer$symbol == symbol, ]
    } else {
      SequenceEngine$buffer
    }
    
    if (nrow(data) < SequenceEngine$window_sizes$long) {
      return(NULL)
    }
    
    # Select numeric features
    numeric_cols <- names(data)[sapply(data, is.numeric)]
    features <- intersect(c("price", "volume", "return", "volatility"), numeric_cols)
    
    if (length(features) == 0) {
      features <- numeric_cols[1:min(4, length(numeric_cols))]
    }
    
    sequences <- list(
      short = SequenceEngine$create_sequences(data, SequenceEngine$window_sizes$short, features),
      medium = SequenceEngine$create_sequences(data, SequenceEngine$window_sizes$medium, features),
      long = SequenceEngine$create_sequences(data, SequenceEngine$window_sizes$long, features)
    )
    
    return(sequences)
  },
  
  # Normalize sequences
  normalize_sequence = function(sequence) {
    if (is.null(sequence)) return(NULL)
    
    # Min-max normalization per feature
    for (feat in 1:dim(sequence)[3]) {
      feat_data <- sequence[, , feat]
      min_val <- min(feat_data, na.rm = TRUE)
      max_val <- max(feat_data, na.rm = TRUE)
      
      if (max_val > min_val) {
        sequence[, , feat] <- (feat_data - min_val) / (max_val - min_val)
      }
    }
    
    return(sequence)
  },
  
  # Get latest sequence for real-time prediction
  get_latest_sequence = function(window_size = 30, symbol = NULL) {
    data <- if (!is.null(symbol)) {
      SequenceEngine$buffer[SequenceEngine$buffer$symbol == symbol, ]
    } else {
      SequenceEngine$buffer
    }
    
    if (nrow(data) < window_size) {
      return(NULL)
    }
    
    # Get last window_size records
    latest_data <- tail(data, window_size)
    
    # Select features
    numeric_cols <- names(latest_data)[sapply(latest_data, is.numeric)]
    features <- intersect(c("price", "volume", "return", "volatility"), numeric_cols)
    
    if (length(features) == 0) {
      features <- numeric_cols[1:min(4, length(numeric_cols))]
    }
    
    # Create sequence
    sequence <- array(0, dim = c(1, window_size, length(features)))
    sequence[1, , ] <- as.matrix(latest_data[, features, drop = FALSE])
    
    # Normalize
    sequence <- SequenceEngine$normalize_sequence(sequence)
    
    return(list(
      sequence = sequence,
      features = features,
      timestamp = latest_data$timestamp[nrow(latest_data)]
    ))
  },
  
  get_stats = function() {
    list(
      buffer_size = nrow(SequenceEngine$buffer),
      symbols = if (nrow(SequenceEngine$buffer) > 0) unique(SequenceEngine$buffer$symbol) else c(),
      window_sizes = SequenceEngine$window_sizes
    )
  }
)

cat("✓ Sequence Engine module loaded\n")
