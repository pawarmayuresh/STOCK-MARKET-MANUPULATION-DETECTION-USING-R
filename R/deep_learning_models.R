# ============================================
# MODULE 2: MULTI-MODEL DEEP LEARNING ARCHITECTURE
# LSTM, GRU, Autoencoder ensemble
# ============================================

library(keras)

DeepLearningModels <- list(
  
  lstm_model = NULL,
  autoencoder_model = NULL,
  encoder_model = NULL,
  
  model_config = list(
    lstm_units = 64,
    autoencoder_latent = 16,
    dropout_rate = 0.2,
    learning_rate = 0.001
  ),
  
  # Build LSTM model for sequence prediction
  build_lstm = function(timesteps, features) {
    cat("\n=== Building LSTM Model ===\n")
    
    model <- keras_model_sequential() %>%
      layer_lstm(units = DeepLearningModels$model_config$lstm_units, 
                input_shape = c(timesteps, features),
                return_sequences = TRUE) %>%
      layer_dropout(rate = DeepLearningModels$model_config$dropout_rate) %>%
      layer_lstm(units = 32, return_sequences = FALSE) %>%
      layer_dropout(rate = DeepLearningModels$model_config$dropout_rate) %>%
      layer_dense(units = features, activation = 'linear')
    
    model %>% compile(
      loss = 'mse',
      optimizer = optimizer_adam(learning_rate = DeepLearningModels$model_config$learning_rate),
      metrics = c('mae')
    )
    
    DeepLearningModels$lstm_model <<- model
    cat("✓ LSTM model built\n")
    cat(sprintf("  Architecture: LSTM(%d) -> LSTM(32) -> Dense(%d)\n",
               DeepLearningModels$model_config$lstm_units, features))
    
    return(model)
  },
  
  # Build Autoencoder for anomaly detection
  build_autoencoder = function(timesteps, features) {
    cat("\n=== Building Autoencoder ===\n")
    
    latent_dim <- DeepLearningModels$model_config$autoencoder_latent
    
    # Encoder
    encoder_input <- layer_input(shape = c(timesteps, features))
    encoded <- encoder_input %>%
      layer_lstm(units = 64, return_sequences = TRUE) %>%
      layer_dropout(rate = 0.2) %>%
      layer_lstm(units = 32, return_sequences = FALSE) %>%
      layer_dense(units = latent_dim, activation = 'relu', name = 'latent')
    
    encoder <- keras_model(encoder_input, encoded)
    
    # Decoder
    decoder_input <- layer_input(shape = c(latent_dim))
    decoded <- decoder_input %>%
      layer_dense(units = 32, activation = 'relu') %>%
      layer_repeat_vector(n = timesteps) %>%
      layer_lstm(units = 32, return_sequences = TRUE) %>%
      layer_lstm(units = 64, return_sequences = TRUE) %>%
      layer_time_distributed(layer_dense(units = features))
    
    decoder <- keras_model(decoder_input, decoded)
    
    # Full autoencoder
    autoencoder_output <- encoder_input %>%
      encoder() %>%
      decoder()
    
    autoencoder <- keras_model(encoder_input, autoencoder_output)
    
    autoencoder %>% compile(
      loss = 'mse',
      optimizer = optimizer_adam(learning_rate = 0.001)
    )
    
    DeepLearningModels$autoencoder_model <<- autoencoder
    DeepLearningModels$encoder_model <<- encoder
    
    cat("✓ Autoencoder built\n")
    cat(sprintf("  Latent dimension: %d\n", latent_dim))
    
    return(autoencoder)
  },
  
  # Train LSTM model
  train_lstm = function(X_train, y_train, epochs = 50, batch_size = 32, validation_split = 0.2) {
    cat("\n=== Training LSTM ===\n")
    
    if (is.null(DeepLearningModels$lstm_model)) {
      DeepLearningModels$build_lstm(dim(X_train)[2], dim(X_train)[3])
    }
    
    history <- DeepLearningModels$lstm_model %>% fit(
      X_train, y_train,
      epochs = epochs,
      batch_size = batch_size,
      validation_split = validation_split,
      callbacks = list(
        callback_early_stopping(patience = 10, restore_best_weights = TRUE),
        callback_reduce_lr_on_plateau(patience = 5, factor = 0.5)
      ),
      verbose = 1
    )
    
    cat("✓ LSTM training complete\n")
    return(history)
  },
  
  # Train Autoencoder
  train_autoencoder = function(X_train, epochs = 50, batch_size = 32, validation_split = 0.2) {
    cat("\n=== Training Autoencoder ===\n")
    
    if (is.null(DeepLearningModels$autoencoder_model)) {
      DeepLearningModels$build_autoencoder(dim(X_train)[2], dim(X_train)[3])
    }
    
    history <- DeepLearningModels$autoencoder_model %>% fit(
      X_train, X_train,  # Autoencoder reconstructs input
      epochs = epochs,
      batch_size = batch_size,
      validation_split = validation_split,
      callbacks = list(
        callback_early_stopping(patience = 10, restore_best_weights = TRUE)
      ),
      verbose = 1
    )
    
    cat("✓ Autoencoder training complete\n")
    return(history)
  },
  
  # Save models
  save_models = function(path = "models/dl") {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    
    if (!is.null(DeepLearningModels$lstm_model)) {
      save_model_hdf5(DeepLearningModels$lstm_model, file.path(path, "lstm_model.h5"))
      cat("✓ LSTM model saved\n")
    }
    
    if (!is.null(DeepLearningModels$autoencoder_model)) {
      save_model_hdf5(DeepLearningModels$autoencoder_model, file.path(path, "autoencoder_model.h5"))
      cat("✓ Autoencoder model saved\n")
    }
    
    if (!is.null(DeepLearningModels$encoder_model)) {
      save_model_hdf5(DeepLearningModels$encoder_model, file.path(path, "encoder_model.h5"))
      cat("✓ Encoder model saved\n")
    }
  },
  
  # Load models
  load_models = function(path = "models/dl") {
    if (file.exists(file.path(path, "lstm_model.h5"))) {
      DeepLearningModels$lstm_model <<- load_model_hdf5(file.path(path, "lstm_model.h5"))
      cat("✓ LSTM model loaded\n")
    }
    
    if (file.exists(file.path(path, "autoencoder_model.h5"))) {
      DeepLearningModels$autoencoder_model <<- load_model_hdf5(file.path(path, "autoencoder_model.h5"))
      cat("✓ Autoencoder model loaded\n")
    }
    
    if (file.exists(file.path(path, "encoder_model.h5"))) {
      DeepLearningModels$encoder_model <<- load_model_hdf5(file.path(path, "encoder_model.h5"))
      cat("✓ Encoder model loaded\n")
    }
  },
  
  get_info = function() {
    list(
      lstm_loaded = !is.null(DeepLearningModels$lstm_model),
      autoencoder_loaded = !is.null(DeepLearningModels$autoencoder_model),
      config = DeepLearningModels$model_config
    )
  }
)

cat("✓ Deep Learning Models module loaded\n")
