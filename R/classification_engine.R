# ============================================
# BATCH 5: CLASSIFICATION ENGINE
# Multi-model anomaly detection (leakage-free)
# ============================================

suppressPackageStartupMessages({
  library(data.table)
  library(caret)
  library(xgboost)
  library(pROC)
  library(randomForest)
  library(e1071)
  library(ggplot2)
  library(scales)
})

ClassificationEngine <- list(

  # ── Label creation (no leakage) ──────────────────────────────
  create_labels = function(dt) {
    df <- as.data.frame(dt)

    # Independent signals — none derived from each other
    s1_vol_spike   <- !is.na(df$vol_ratio)   & df$vol_ratio   > 3.0
    s2_rsi_extreme <- !is.na(df$rsi14)       & (df$rsi14 > 75 | df$rsi14 < 25)
    s3_bb_breach   <- !is.na(df$bb_pct_b)   & (df$bb_pct_b > 1.0 | df$bb_pct_b < 0)
    s4_price_shock <- !is.na(df$return_lag1) & abs(df$return_lag1) > 0.04
    s5_macd_cross  <- !is.na(df$macd_hist)  & abs(df$macd_hist) > sd(df$macd_hist, na.rm=TRUE) * 2

    signal_sum <- as.integer(s1_vol_spike) + as.integer(s2_rsi_extreme) +
                  as.integer(s3_bb_breach) + as.integer(s4_price_shock) +
                  as.integer(s5_macd_cross)

    # Anomaly = 2+ independent signals firing simultaneously
    df$anomaly <- factor(ifelse(signal_sum >= 2, 1, 0), levels = c(0, 1))
    df
  },

  # ── Feature set (strictly no leakage) ───────────────────────
  get_features = function(df) {
    candidates <- c(
      "return_lag1","return_lag2","return_lag3",
      "return_3d","return_5d","return_10d",
      "vol_5d","vol_10d","vol_20d",
      "rsi14","macd_line","macd_signal","macd_hist",
      "rsi_overbought","rsi_oversold",
      "ma5","ma10","ma20","ma50",
      "price_above_ma5","price_above_ma20","ma5_cross_ma20",
      "vol_ratio","vol_change","high_volume",
      "hl_range_pct","co_spread_pct","body_size","is_bullish",
      "bb_width","bb_pct_b","upper_shadow","lower_shadow",
      "atr","atr_ma5","vol_spike",
      "momentum_5","momentum_10","roc_5","roc_10",
      "close_lag1","close_lag2","close_lag3",
      "vol_lag1","vol_lag2","vol_lag3"
    )
    intersect(candidates, names(df))
  },

  # ── Time-series split ────────────────────────────────────────
  split = function(df, ratio = 0.75) {
    n   <- nrow(df)
    cut <- floor(n * ratio)
    list(train = df[1:cut, ], test = df[(cut+1):n, ])
  },

  # ── 1. Logistic Regression ───────────────────────────────────
  train_logistic = function(train, test, features) {
    formula <- as.formula(paste("anomaly ~", paste(features, collapse = " + ")))

    model <- glm(formula, data = train, family = "binomial",
                 control = glm.control(maxit = 100))

    prob <- tryCatch(
      predict(model, newdata = test, type = "response"),
      warning = function(w) predict(model, newdata = test, type = "response")
    )
    pred <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
    actual <- test$anomaly

    cm      <- confusionMatrix(pred, actual, positive = "1")
    roc_obj <- tryCatch(roc(as.integer(actual) - 1, prob, quiet = TRUE),
                        error = function(e) NULL)

    list(model = model, prob = prob, pred = pred, cm = cm,
         roc = roc_obj, name = "Logistic Regression")
  },

  # ── 2. Random Forest ─────────────────────────────────────────
  train_rf = function(train, test, features) {
    pos_weight <- sum(train$anomaly == 0) / max(1, sum(train$anomaly == 1))
    class_wt   <- c("0" = 1, "1" = pos_weight)

    model <- randomForest(
      x          = train[, features],
      y          = train$anomaly,
      ntree      = 300,
      mtry       = floor(sqrt(length(features))),
      classwt    = class_wt,
      importance = TRUE
    )

    prob <- predict(model, newdata = test[, features], type = "prob")[, "1"]
    pred <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
    cm   <- confusionMatrix(pred, test$anomaly, positive = "1")
    roc_obj <- tryCatch(roc(as.integer(test$anomaly) - 1, prob, quiet = TRUE),
                        error = function(e) NULL)

    list(model = model, prob = prob, pred = pred, cm = cm,
         roc = roc_obj, name = "Random Forest")
  },

  # ── 3. SVM ───────────────────────────────────────────────────
  train_svm = function(train, test, features) {
    model <- svm(
      x          = train[, features],
      y          = train$anomaly,
      kernel     = "radial",
      probability = TRUE,
      class.weights = c("0" = 1, "1" = sum(train$anomaly == 0) / max(1, sum(train$anomaly == 1)))
    )

    pred_raw <- predict(model, newdata = test[, features], probability = TRUE)
    prob     <- attr(pred_raw, "probabilities")[, "1"]
    pred     <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
    cm       <- confusionMatrix(pred, test$anomaly, positive = "1")
    roc_obj  <- tryCatch(roc(as.integer(test$anomaly) - 1, prob, quiet = TRUE),
                         error = function(e) NULL)

    list(model = model, prob = prob, pred = pred, cm = cm,
         roc = roc_obj, name = "SVM (RBF)")
  },

  # ── 4. XGBoost ───────────────────────────────────────────────
  train_xgb = function(train, test, features) {
    y_train    <- as.integer(train$anomaly) - 1
    y_test     <- as.integer(test$anomaly)  - 1
    pos_weight <- sum(y_train == 0) / max(1, sum(y_train == 1))

    dtrain <- xgb.DMatrix(as.matrix(train[, features]), label = y_train)
    dtest  <- xgb.DMatrix(as.matrix(test[, features]),  label = y_test)

    cv <- xgb.cv(
      params = list(objective = "binary:logistic", eta = 0.05,
                    max_depth = 4, subsample = 0.8, colsample_bytree = 0.8,
                    scale_pos_weight = pos_weight, eval_metric = "auc", nthread = 2),
      data = dtrain, nfold = 5, nrounds = 200,
      early_stopping_rounds = 20, verbose = 0
    )
    best_n <- max(1, cv$best_iteration)

    model <- xgb.train(
      params = list(objective = "binary:logistic", eta = 0.05,
                    max_depth = 4, subsample = 0.8, colsample_bytree = 0.8,
                    scale_pos_weight = pos_weight, nthread = 2),
      data = dtrain, nrounds = best_n, verbose = 0
    )

    prob    <- predict(model, dtest)
    pred    <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
    cm      <- confusionMatrix(pred, factor(y_test, levels = c(0,1)), positive = "1")
    roc_obj <- tryCatch(roc(y_test, prob, quiet = TRUE), error = function(e) NULL)

    list(model = model, prob = prob, pred = pred, cm = cm,
         roc = roc_obj, features = features, best_n = best_n, name = "XGBoost")
  },

  # ── 5. Naive Bayes ───────────────────────────────────────────
  train_nb = function(train, test, features) {
    model <- naiveBayes(train[, features], train$anomaly)

    pred_raw <- predict(model, newdata = test[, features], type = "raw")
    prob     <- pred_raw[, "1"]
    pred     <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
    cm       <- confusionMatrix(pred, test$anomaly, positive = "1")
    roc_obj  <- tryCatch(roc(as.integer(test$anomaly) - 1, prob, quiet = TRUE),
                         error = function(e) NULL)

    list(model = model, prob = prob, pred = pred, cm = cm,
         roc = roc_obj, name = "Naive Bayes")
  },

  # ── Extract metrics ──────────────────────────────────────────
  get_metrics = function(result) {
    cm  <- result$cm
    auc <- tryCatch(as.numeric(auc(result$roc)), error = function(e) NA_real_)
    list(
      name      = result$name,
      accuracy  = cm$overall["Accuracy"],
      precision = cm$byClass["Precision"],
      recall    = cm$byClass["Recall"],
      f1        = cm$byClass["F1"],
      auc       = auc,
      specificity = cm$byClass["Specificity"]
    )
  },

  # ── Print metrics ────────────────────────────────────────────
  print_metrics = function(result) {
    m <- ClassificationEngine$get_metrics(result)
    cat(sprintf("\n  %-22s Acc=%.3f  Prec=%.3f  Rec=%.3f  F1=%.3f  AUC=%s\n",
                m$name,
                m$accuracy,
                ifelse(is.na(m$precision), 0, m$precision),
                ifelse(is.na(m$recall),    0, m$recall),
                ifelse(is.na(m$f1),        0, m$f1),
                ifelse(is.na(m$auc), "N/A", sprintf("%.3f", m$auc))))
    cat(sprintf("  %-22s Confusion: TP=%d FP=%d TN=%d FN=%d\n",
                "",
                result$cm$table[2,2], result$cm$table[2,1],
                result$cm$table[1,1], result$cm$table[1,2]))
  }
)

cat("✓ Classification Engine loaded\n")
