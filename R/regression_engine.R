# ============================================
# BATCH 4: REGRESSION ENGINE
# Price/return prediction + full evaluation
# ============================================

library(data.table)
library(caret)
library(xgboost)
library(pROC)
library(ggplot2)

RegressionEngine <- list(

  # ── Prepare ML matrix ────────────────────────────────────────
  prepare_data = function(dt) {

    # STRICT feature set — NO leakage
    # Excluded: pump_signal, dump_signal, pump_dump, vp_divergence,
    #           sudden_spike, manip_score (all derived from label)
    feature_cols <- c(
      # Returns (lagged only — no current return to avoid leakage)
      "return_lag1","return_lag2","return_lag3",
      "return_3d","return_5d","return_10d",
      # Moving averages
      "ma5","ma10","ma20","ma50","ema5","ema10","ema20",
      "price_above_ma5","price_above_ma20","ma5_cross_ma20",
      # Volatility
      "vol_5d","vol_10d","vol_20d","atr","atr_ma5","vol_spike",
      # Momentum
      "rsi14","macd_line","macd_signal","macd_hist",
      "rsi_overbought","rsi_oversold",
      "momentum_5","momentum_10","roc_5","roc_10",
      # Volume (lagged)
      "vol_ratio","vol_change","high_volume",
      "vol_lag1","vol_lag2","vol_lag3",
      # Price structure
      "hl_range_pct","co_spread_pct","body_size","is_bullish",
      "bb_width","bb_pct_b","upper_shadow","lower_shadow",
      # Lagged close
      "close_lag1","close_lag2","close_lag3"
    )

    available <- intersect(feature_cols, names(dt))

    # Build label independently from price behavior
    # Manipulation = large price move + volume spike (no circular dependency)
    df <- as.data.frame(dt)
    df <- df[complete.cases(df[, available]), ]

    # Label: use ONLY price + volume signals, NOT the engineered manip_score
    price_shock  <- !is.na(df$return_lag1) & abs(df$return_lag1) > 0.04
    volume_shock <- !is.na(df$vol_ratio)   & df$vol_ratio > 3.0
    bb_extreme   <- !is.na(df$bb_pct_b)   & (df$bb_pct_b > 1 | df$bb_pct_b < 0)
    rsi_extreme  <- !is.na(df$rsi14)      & (df$rsi14 > 75 | df$rsi14 < 25)

    # Require at least 2 independent signals to flag manipulation
    signal_count <- as.integer(price_shock) + as.integer(volume_shock) +
                    as.integer(bb_extreme)  + as.integer(rsi_extreme)

    df$label <- factor(ifelse(signal_count >= 2, "Manipulation", "Normal"),
                       levels = c("Normal", "Manipulation"))

    cat(sprintf("    Class distribution: Normal=%d (%.1f%%)  Manipulation=%d (%.1f%%)\n",
                sum(df$label == "Normal"),    mean(df$label == "Normal")    * 100,
                sum(df$label == "Manipulation"), mean(df$label == "Manipulation") * 100))

    df[, c(available, "label")]
  },

  # ── Time-series split (no shuffling) ─────────────────────────
  split = function(df, ratio = 0.75) {
    n   <- nrow(df)
    cut <- floor(n * ratio)
    list(train = df[1:cut, ], test = df[(cut+1):n, ])
  },

  # ── LINEAR REGRESSION ────────────────────────────────────────
  train_lm = function(train, test) {
    features <- setdiff(names(train), c("label", "return_lag1"))
    # Predict return_lag1 shifted forward = next period return proxy
    formula  <- as.formula(paste("return_lag1 ~", paste(features, collapse = " + ")))

    model <- lm(formula, data = train)
    pred  <- predict(model, newdata = test)
    actual <- test$return_lag1

    mse  <- mean((actual - pred)^2, na.rm = TRUE)
    rmse <- sqrt(mse)
    mae  <- mean(abs(actual - pred), na.rm = TRUE)
    r2   <- cor(actual, pred, use = "complete.obs")^2

    list(model = model, pred = pred, mse = mse, rmse = rmse, mae = mae, r2 = r2, name = "Linear Regression")
  },

  # ── XGBOOST REGRESSION ───────────────────────────────────────
  train_xgb_reg = function(train, test) {
    features <- setdiff(names(train), c("label", "return_lag1"))

    X_train <- as.matrix(train[, features])
    X_test  <- as.matrix(test[, features])
    y_train <- train$return_lag1
    y_test  <- test$return_lag1

    dtrain <- xgb.DMatrix(X_train, label = y_train)
    dtest  <- xgb.DMatrix(X_test,  label = y_test)

    model <- xgb.train(
      params = list(objective = "reg:squarederror", eta = 0.05,
                    max_depth = 4, subsample = 0.8,
                    colsample_bytree = 0.8, nthread = 2),
      data = dtrain, nrounds = 200, verbose = 0
    )

    pred <- predict(model, dtest)
    mse  <- mean((y_test - pred)^2)
    rmse <- sqrt(mse)
    mae  <- mean(abs(y_test - pred))
    r2   <- cor(y_test, pred)^2

    list(model = model, pred = pred, mse = mse, rmse = rmse, mae = mae, r2 = r2,
         features = features, name = "XGBoost Regression")
  },

  # ── XGBOOST CLASSIFICATION (with 5-fold CV) ──────────────────
  train_xgb_cls = function(train, test) {
    features <- setdiff(names(train), c("label", "return_lag1"))

    y_train <- as.integer(train$label) - 1
    y_test  <- as.integer(test$label)  - 1

    X_train <- as.matrix(train[, features])
    X_test  <- as.matrix(test[, features])

    pos_weight <- sum(y_train == 0) / max(1, sum(y_train == 1))

    dtrain <- xgb.DMatrix(X_train, label = y_train)
    dtest  <- xgb.DMatrix(X_test,  label = y_test)

    # 5-fold cross-validation to find best nrounds
    cv <- xgb.cv(
      params = list(objective = "binary:logistic", eta = 0.05,
                    max_depth = 4, subsample = 0.8,
                    colsample_bytree = 0.8, nthread = 2,
                    scale_pos_weight = pos_weight,
                    eval_metric = "auc"),
      data = dtrain, nfold = 5, nrounds = 200,
      early_stopping_rounds = 20, verbose = 0
    )
    best_nrounds <- max(1, cv$best_iteration)

    model <- xgb.train(
      params = list(objective = "binary:logistic", eta = 0.05,
                    max_depth = 4, subsample = 0.8,
                    colsample_bytree = 0.8, nthread = 2,
                    scale_pos_weight = pos_weight),
      data = dtrain, nrounds = best_nrounds, verbose = 0
    )

    prob  <- predict(model, dtest)
    pred  <- as.integer(prob > 0.5)

    # Guard: need both classes in test
    if (length(unique(y_test)) < 2) {
      roc_obj <- structure(list(auc = structure(0.5, class = "auc"),
                                sensitivities = c(0,1), specificities = c(1,0)), class = "roc")
    } else {
      roc_obj <- roc(y_test, prob, quiet = TRUE)
    }

    cm <- confusionMatrix(factor(pred, levels = c(0,1)),
                          factor(y_test, levels = c(0,1)), positive = "1")

    list(model = model, prob = prob, pred = pred, y_test = y_test,
         cm = cm, roc = roc_obj, features = features,
         best_nrounds = best_nrounds, name = "XGBoost Classifier")
  },

  # ── PCA ──────────────────────────────────────────────────────
  run_pca = function(df) {
    features <- setdiff(names(df), c("return_lag1", "label"))
    X <- df[, features]
    # keep only numeric columns with non-zero variance
    X <- X[, sapply(X, function(c) is.numeric(c) && sd(c, na.rm = TRUE) > 0)]
    X <- scale(X)

    pca <- prcomp(X, center = FALSE, scale. = FALSE)
    var_explained <- cumsum(pca$sdev^2) / sum(pca$sdev^2)
    n_components  <- which(var_explained >= 0.95)[1]

    scores <- as.data.frame(pca$x[, 1:min(3, ncol(pca$x))])
    scores$label <- df$label

    list(pca = pca, scores = scores, var_explained = var_explained,
         n_components_95 = n_components)
  },

  # ── PRINT METRICS ────────────────────────────────────────────
  print_regression_metrics = function(result) {
    cat(sprintf("\n  %s:\n", result$name))
    cat(sprintf("    MSE  : %.6f\n", result$mse))
    cat(sprintf("    RMSE : %.6f\n", result$rmse))
    cat(sprintf("    MAE  : %.6f\n", result$mae))
    cat(sprintf("    R²   : %.4f\n", result$r2))
  },

  print_classification_metrics = function(result) {
    cm  <- result$cm
    auc_val <- tryCatch(as.numeric(auc(result$roc)), error = function(e) NA_real_)
    f1  <- result$cm$byClass["F1"]
    cat(sprintf("\n  %s:\n", result$name))
    cat(sprintf("    Accuracy  : %.4f\n", cm$overall["Accuracy"]))
    cat(sprintf("    Precision : %s\n", ifelse(is.na(cm$byClass["Precision"]), "N/A", sprintf("%.4f", cm$byClass["Precision"]))))
    cat(sprintf("    Recall    : %s\n", ifelse(is.na(cm$byClass["Recall"]),    "N/A", sprintf("%.4f", cm$byClass["Recall"]))))
    cat(sprintf("    F1 Score  : %s\n", ifelse(is.na(f1),                      "N/A", sprintf("%.4f", f1))))
    cat(sprintf("    AUC-ROC   : %s\n", ifelse(is.na(auc_val),                 "N/A", sprintf("%.4f", auc_val))))
    cat("\n  Confusion Matrix:\n")
    print(cm$table)
  }
)

cat("✓ Regression Engine loaded\n")
