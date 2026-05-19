# ============================================
# FEATURE ENGINEERING ENGINE - BATCH 3
# Converts raw OHLCV data into ML-ready features
# ============================================

library(data.table)
library(zoo)
library(TTR)

FeatureEngineeringEngine <- list(

  # ── 1. RETURNS ──────────────────────────────────────────────
  add_returns = function(dt) {
    dt[, return_1d   := (Close - shift(Close, 1)) / shift(Close, 1)]
    dt[, return_3d   := (Close - shift(Close, 3)) / shift(Close, 3)]
    dt[, return_5d   := (Close - shift(Close, 5)) / shift(Close, 5)]
    dt[, return_10d  := (Close - shift(Close,10)) / shift(Close,10)]
    dt[, log_return  := log(Close / shift(Close, 1))]
    dt
  },

  # ── 2. MOVING AVERAGES ───────────────────────────────────────
  add_moving_averages = function(dt) {
    dt[, ma5   := frollmean(Close, 5,  align = "right", na.rm = TRUE)]
    dt[, ma10  := frollmean(Close, 10, align = "right", na.rm = TRUE)]
    dt[, ma20  := frollmean(Close, 20, align = "right", na.rm = TRUE)]
    dt[, ma50  := frollmean(Close, 50, align = "right", na.rm = TRUE)]
    dt[, ema5  := as.numeric(EMA(Close, n = 5))]
    dt[, ema10 := as.numeric(EMA(Close, n = 10))]
    dt[, ema20 := as.numeric(EMA(Close, n = 20))]
    # Price vs MA signals
    dt[, price_above_ma5  := as.integer(Close > ma5)]
    dt[, price_above_ma20 := as.integer(Close > ma20)]
    dt[, ma5_cross_ma20   := as.integer(ma5 > ma20)]
    dt
  },

  # ── 3. VOLATILITY ────────────────────────────────────────────
  add_volatility = function(dt) {
    dt[, vol_5d  := frollapply(log_return, 5,  sd, align = "right", na.rm = TRUE)]
    dt[, vol_10d := frollapply(log_return, 10, sd, align = "right", na.rm = TRUE)]
    dt[, vol_20d := frollapply(log_return, 20, sd, align = "right", na.rm = TRUE)]
    dt[, atr     := (High - Low)]                          # simplified ATR
    dt[, atr_ma5 := frollmean(atr, 5, align = "right", na.rm = TRUE)]
    dt[, vol_spike := as.integer(!is.na(vol_5d) & !is.na(vol_20d) & vol_5d > 2 * vol_20d)]
    dt
  },

  # ── 4. MOMENTUM / OSCILLATORS ────────────────────────────────
  add_momentum = function(dt) {
    rsi_raw <- RSI(dt$Close, n = 14)
    macd_raw <- MACD(dt$Close, nFast = 12, nSlow = 26, nSig = 9)

    dt[, rsi14       := as.numeric(rsi_raw)]
    dt[, macd_line   := as.numeric(macd_raw[, "macd"])]
    dt[, macd_signal := as.numeric(macd_raw[, "signal"])]
    dt[, macd_hist   := macd_line - macd_signal]
    dt[, momentum_5  := Close - shift(Close, 5)]
    dt[, momentum_10 := Close - shift(Close, 10)]
    dt[, roc_5       := ROC(Close, n = 5)]
    dt[, roc_10      := ROC(Close, n = 10)]
    dt[, rsi_overbought  := as.integer(!is.na(rsi14) & rsi14 > 70)]
    dt[, rsi_oversold    := as.integer(!is.na(rsi14) & rsi14 < 30)]
    dt
  },

  # ── 5. VOLUME FEATURES ───────────────────────────────────────
  add_volume_features = function(dt) {
    dt[, vol_ma5    := frollmean(Volume, 5,  align = "right", na.rm = TRUE)]
    dt[, vol_ma20   := frollmean(Volume, 20, align = "right", na.rm = TRUE)]
    dt[, vol_ratio  := Volume / vol_ma20]
    dt[, vol_change := (Volume - shift(Volume, 1)) / shift(Volume, 1)]
    dt[, high_volume := as.integer(!is.na(vol_ratio) & vol_ratio > 2)]
    # On-Balance Volume
    dt[, obv := cumsum(ifelse(Close > shift(Close, 1), Volume,
                       ifelse(Close < shift(Close, 1), -Volume, 0)))]
    dt
  },

  # ── 6. PRICE STRUCTURE ───────────────────────────────────────
  add_price_structure = function(dt) {
    dt[, hl_range      := High - Low]
    dt[, hl_range_pct  := hl_range / Close]
    dt[, co_spread     := Close - Open]
    dt[, co_spread_pct := co_spread / Open]
    dt[, upper_shadow  := High - pmax(Open, Close)]
    dt[, lower_shadow  := pmin(Open, Close) - Low]
    dt[, body_size     := abs(Close - Open)]
    dt[, is_bullish    := as.integer(Close > Open)]
    # Bollinger Bands
    bb <- BBands(dt$Close, n = 20)
    dt[, bb_upper := as.numeric(bb[, "up"])]
    dt[, bb_lower := as.numeric(bb[, "dn"])]
    dt[, bb_mid   := as.numeric(bb[, "mavg"])]
    dt[, bb_width := (bb_upper - bb_lower) / bb_mid]
    dt[, bb_pct_b := (Close - bb_lower) / (bb_upper - bb_lower)]
    dt
  },

  # ── 7. MANIPULATION SIGNALS ──────────────────────────────────
  add_manipulation_signals = function(dt) {
    # Pump & dump: large return followed by reversal
    dt[, pump_signal := as.integer(!is.na(return_1d) & return_1d > 0.05)]
    dt[, dump_signal := as.integer(!is.na(return_1d) & return_1d < -0.05)]
    dt[, pump_dump   := as.integer(pump_signal == 1 & shift(pump_signal, 1) == 1)]

    # Volume-price divergence
    dt[, vp_divergence := as.integer(
      !is.na(vol_ratio) & !is.na(return_1d) &
      vol_ratio > 2 & abs(return_1d) < 0.01
    )]

    # Sudden spike: price > 2 SD from MA20
    dt[, price_zscore := (Close - ma20) / vol_20d]
    dt[, sudden_spike := as.integer(!is.na(price_zscore) & abs(price_zscore) > 2)]

    # Composite manipulation score (0-1)
    dt[, manip_score := (
      0.3 * pump_signal +
      0.3 * dump_signal +
      0.2 * high_volume +
      0.1 * vol_spike +
      0.1 * sudden_spike
    )]
    dt[, is_manipulation := as.integer(manip_score > 0.4)]
    dt
  },

  # ── 8. LAG FEATURES ──────────────────────────────────────────
  add_lag_features = function(dt) {
    for (lag in c(1, 2, 3, 5)) {
      dt[, paste0("close_lag", lag) := shift(Close, lag)]
      dt[, paste0("return_lag", lag) := shift(return_1d, lag)]
      dt[, paste0("vol_lag", lag)    := shift(Volume, lag)]
    }
    dt
  },

  # ── MASTER PIPELINE ──────────────────────────────────────────
  engineer = function(data, price_col = "Close Price", volume_col = "No.of Shares",
                      high_col = "High Price", low_col = "Low Price",
                      open_col = "Open Price") {

    dt <- copy(as.data.table(data))

    # Standardise column names
    setnames(dt, old = c(price_col, volume_col, high_col, low_col, open_col),
                 new = c("Close",   "Volume",   "High",   "Low",   "Open"),
                 skip_absent = TRUE)

    dt <- FeatureEngineeringEngine$add_returns(dt)
    dt <- FeatureEngineeringEngine$add_moving_averages(dt)
    dt <- FeatureEngineeringEngine$add_volatility(dt)
    dt <- FeatureEngineeringEngine$add_momentum(dt)
    dt <- FeatureEngineeringEngine$add_volume_features(dt)
    dt <- FeatureEngineeringEngine$add_price_structure(dt)
    dt <- FeatureEngineeringEngine$add_manipulation_signals(dt)
    dt <- FeatureEngineeringEngine$add_lag_features(dt)

    # Drop rows with too many NAs (warm-up period)
    dt <- dt[rowSums(is.na(dt)) < ncol(dt) * 0.5]

    return(dt)
  }
)

cat("✓ Feature Engineering Engine loaded\n")
