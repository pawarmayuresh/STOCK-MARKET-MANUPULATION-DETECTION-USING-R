# ============================================
# BATCH 8: SIGNAL ENGINE
# Converts model scores → BUY / SELL / HOLD
# ============================================

SignalEngine <- list(

  # Signal history
  history = data.table::data.table(),

  # Thresholds
  BUY_THRESHOLD  = 0.70,
  SELL_THRESHOLD = 0.30,

  # Generate signal from score
  generate = function(score_result) {
    prob   <- score_result$prob
    sym    <- score_result$symbol
    price  <- score_result$price
    f      <- score_result$features

    # Base signal from anomaly probability
    base_signal <- if (prob >= SignalEngine$BUY_THRESHOLD) "ALERT_HIGH" else
                   if (prob <= SignalEngine$SELL_THRESHOLD) "NORMAL"     else
                   "WATCH"

    # Directional signal from technical indicators
    rsi_signal <- if (!is.na(f$rsi14)) {
      if (f$rsi14 > 70) "OVERBOUGHT" else if (f$rsi14 < 30) "OVERSOLD" else "NEUTRAL"
    } else "NEUTRAL"

    macd_signal <- if (!is.na(f$macd_hist)) {
      if (f$macd_hist > 0) "BULLISH" else "BEARISH"
    } else "NEUTRAL"

    bb_signal <- if (!is.na(f$bb_pct_b)) {
      if (f$bb_pct_b > 1) "ABOVE_BAND" else if (f$bb_pct_b < 0) "BELOW_BAND" else "IN_BAND"
    } else "NEUTRAL"

    # Composite trading signal
    bull_score <- sum(c(
      rsi_signal  == "OVERSOLD",
      macd_signal == "BULLISH",
      bb_signal   == "BELOW_BAND",
      !is.na(f$return_lag1) && f$return_lag1 < -0.03
    ))

    bear_score <- sum(c(
      rsi_signal  == "OVERBOUGHT",
      macd_signal == "BEARISH",
      bb_signal   == "ABOVE_BAND",
      !is.na(f$return_lag1) && f$return_lag1 > 0.03
    ))

    trading_signal <- if (prob > 0.65 && bear_score >= 2) "SELL" else
                      if (prob > 0.65 && bull_score >= 2) "BUY"  else
                      if (prob > 0.65)                    "SELL" else
                      if (bull_score >= 2)                "BUY"  else
                      "HOLD"

    risk_level <- if (prob > 0.75) "HIGH" else if (prob > 0.50) "MEDIUM" else "LOW"

    result <- data.table::data.table(
      timestamp      = score_result$timestamp,
      symbol         = sym,
      price          = price,
      anomaly_prob   = round(prob, 4),
      signal         = trading_signal,
      risk_level     = risk_level,
      base_signal    = base_signal,
      rsi_signal     = rsi_signal,
      macd_signal    = macd_signal,
      bb_signal      = bb_signal,
      rsi14          = round(f$rsi14, 2),
      vol_ratio      = round(f$vol_ratio, 2)
    )

    # Append to history
    SignalEngine$history <<- rbind(SignalEngine$history, result)
    if (nrow(SignalEngine$history) > 500)
      SignalEngine$history <<- tail(SignalEngine$history, 500)

    result
  },

  # Process all scores from one pipeline cycle
  process_cycle = function(scores) {
    signals <- lapply(scores, function(s) {
      tryCatch(SignalEngine$generate(s), error = function(e) NULL)
    })
    data.table::rbindlist(Filter(Negate(is.null), signals), fill = TRUE)
  },

  get_history = function(n = 50) tail(SignalEngine$history, n),

  get_active_alerts = function() {
    SignalEngine$history[risk_level %in% c("HIGH","MEDIUM")]
  }
)

cat("✓ Signal Engine loaded\n")
