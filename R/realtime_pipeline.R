# ============================================
# BATCH 7: REAL-TIME PIPELINE
# Kafka → Features → Model → Score
# ============================================

library(data.table)
library(jsonlite)
library(xgboost)

RealtimePipeline <- list(

  # Rolling buffer per symbol
  buffers = list(),

  # Load best model per symbol
  models = list(),

  init = function() {
    model_files <- list.files("models/classification", pattern = "_xgb\\.model$", full.names = TRUE)
    for (f in model_files) {
      sym <- gsub("_xgb\\.model$", "", basename(f))
      RealtimePipeline$models[[sym]] <<- xgb.load(f)
    }
    cat(sprintf("✓ Loaded %d XGBoost models\n", length(RealtimePipeline$models)))
  },

  # Consume latest N messages from Kafka
  consume_kafka = function(topic = "market_data_crypto", n = 10) {
    cmd    <- sprintf("python3 kafka_live_consumer.py %s %d 2>/dev/null", topic, n)
    output <- system(cmd, intern = TRUE, timeout = 5)
    if (length(output) == 0) return(NULL)

    rows <- lapply(output, function(line) {
      msg <- tryCatch(fromJSON(line), error = function(e) NULL)
      if (is.null(msg)) return(NULL)
      data.table(
        timestamp  = as.POSIXct(msg$timestamp, format = "%Y-%m-%dT%H:%M:%OS"),
        symbol     = msg$symbol,
        price      = as.numeric(msg$price),
        volume     = as.numeric(msg$volume),
        change_pct = as.numeric(msg$change_pct),
        day_high   = as.numeric(msg$day_high),
        day_low    = as.numeric(msg$day_low),
        open       = as.numeric(msg$open)
      )
    })
    rbindlist(Filter(Negate(is.null), rows), fill = TRUE)
  },

  # Add to rolling buffer (keep last 100 per symbol)
  update_buffer = function(new_rows) {
    if (is.null(new_rows) || nrow(new_rows) == 0) return(invisible(NULL))
    for (sym in unique(new_rows$symbol)) {
      rows <- new_rows[symbol == sym]
      existing <- RealtimePipeline$buffers[[sym]]
      combined <- rbindlist(list(existing, rows), fill = TRUE)
      RealtimePipeline$buffers[[sym]] <<- tail(combined, 100)
    }
  },

  # Compute features from buffer
  compute_features = function(sym) {
    buf <- RealtimePipeline$buffers[[sym]]
    if (is.null(buf) || nrow(buf) < 10) return(NULL)

    n <- nrow(buf)
    p <- buf$price
    v <- buf$volume

    safe_sd  <- function(x, k) if (length(x) >= k) sd(tail(x, k), na.rm=TRUE) else NA_real_
    safe_mean <- function(x, k) if (length(x) >= k) mean(tail(x, k), na.rm=TRUE) else NA_real_

    ret <- diff(p) / head(p, -1)

    data.frame(
      return_lag1    = if (length(ret) >= 1) tail(ret, 1) else NA,
      return_lag2    = if (length(ret) >= 2) ret[length(ret)-1] else NA,
      return_lag3    = if (length(ret) >= 3) ret[length(ret)-2] else NA,
      return_3d      = if (n >= 4)  (p[n] - p[n-3]) / p[n-3] else NA,
      return_5d      = if (n >= 6)  (p[n] - p[n-5]) / p[n-5] else NA,
      return_10d     = if (n >= 11) (p[n] - p[n-10]) / p[n-10] else NA,
      vol_5d         = safe_sd(ret, 5),
      vol_10d        = safe_sd(ret, 10),
      vol_20d        = safe_sd(ret, 20),
      rsi14          = RealtimePipeline$calc_rsi(p, 14),
      macd_line      = RealtimePipeline$calc_macd(p)$macd,
      macd_signal    = RealtimePipeline$calc_macd(p)$signal,
      macd_hist      = RealtimePipeline$calc_macd(p)$hist,
      rsi_overbought = as.integer(!is.na(RealtimePipeline$calc_rsi(p,14)) & RealtimePipeline$calc_rsi(p,14) > 75),
      rsi_oversold   = as.integer(!is.na(RealtimePipeline$calc_rsi(p,14)) & RealtimePipeline$calc_rsi(p,14) < 25),
      ma5            = safe_mean(p, 5),
      ma10           = safe_mean(p, 10),
      ma20           = safe_mean(p, 20),
      ma50           = safe_mean(p, 50),
      price_above_ma5  = as.integer(p[n] > safe_mean(p, 5)),
      price_above_ma20 = as.integer(p[n] > safe_mean(p, 20)),
      ma5_cross_ma20   = as.integer(safe_mean(p,5) > safe_mean(p,20)),
      vol_ratio      = v[n] / max(1, safe_mean(v, 20)),
      vol_change     = if (n >= 2) (v[n] - v[n-1]) / max(1, v[n-1]) else NA,
      high_volume    = as.integer(v[n] / max(1, safe_mean(v,20)) > 2),
      hl_range_pct   = (buf$day_high[n] - buf$day_low[n]) / max(1, p[n]),
      co_spread_pct  = (p[n] - buf$open[n]) / max(1, buf$open[n]),
      body_size      = abs(p[n] - buf$open[n]),
      is_bullish     = as.integer(p[n] > buf$open[n]),
      bb_width       = safe_sd(p, 20) * 4 / max(1, safe_mean(p, 20)),
      bb_pct_b       = (p[n] - (safe_mean(p,20) - 2*safe_sd(p,20))) /
                       max(1e-6, 4 * safe_sd(p, 20)),
      upper_shadow   = buf$day_high[n] - max(p[n], buf$open[n]),
      lower_shadow   = min(p[n], buf$open[n]) - buf$day_low[n],
      atr            = buf$day_high[n] - buf$day_low[n],
      atr_ma5        = mean(buf$day_high[max(1,n-4):n] - buf$day_low[max(1,n-4):n]),
      vol_spike      = as.integer(safe_sd(ret,5) > 2 * max(1e-9, safe_sd(ret,20))),
      momentum_5     = if (n >= 6)  p[n] - p[n-5]  else NA,
      momentum_10    = if (n >= 11) p[n] - p[n-10] else NA,
      roc_5          = if (n >= 6)  (p[n] - p[n-5])  / max(1, p[n-5])  else NA,
      roc_10         = if (n >= 11) (p[n] - p[n-10]) / max(1, p[n-10]) else NA,
      close_lag1     = if (n >= 2) p[n-1] else NA,
      close_lag2     = if (n >= 3) p[n-2] else NA,
      close_lag3     = if (n >= 4) p[n-3] else NA,
      vol_lag1       = if (n >= 2) v[n-1] else NA,
      vol_lag2       = if (n >= 3) v[n-2] else NA,
      vol_lag3       = if (n >= 4) v[n-3] else NA
    )
  },

  calc_rsi = function(prices, n = 14) {
    if (length(prices) < n + 1) return(NA_real_)
    d   <- diff(prices)
    up  <- mean(pmax(d, 0)[(length(d)-n+1):length(d)])
    dn  <- mean(pmax(-d, 0)[(length(d)-n+1):length(d)])
    if (dn == 0) return(100)
    100 - 100 / (1 + up / dn)
  },

  calc_macd = function(prices, fast = 12, slow = 26, sig = 9) {
    ema <- function(x, n) {
      k <- 2 / (n + 1)
      e <- x[1]
      for (i in 2:length(x)) e <- c(e, x[i] * k + tail(e,1) * (1-k))
      tail(e, 1)
    }
    if (length(prices) < slow + sig) return(list(macd=NA, signal=NA, hist=NA))
    m <- ema(prices, fast) - ema(prices, slow)
    s <- ema(rep(m, sig), sig)
    list(macd = m, signal = s, hist = m - s)
  },

  # Score one symbol
  score = function(sym) {
    features <- RealtimePipeline$compute_features(sym)
    if (is.null(features)) return(NULL)

    # Use best available model (fallback to rule-based)
    model_sym <- names(RealtimePipeline$models)[1]  # use first available
    if (is.null(model_sym)) {
      # Rule-based fallback
      prob <- min(1, max(0,
        0.2 * as.integer(!is.na(features$vol_ratio) & features$vol_ratio > 3) +
        0.3 * as.integer(!is.na(features$rsi14) & (features$rsi14 > 75 | features$rsi14 < 25)) +
        0.3 * as.integer(!is.na(features$bb_pct_b) & (features$bb_pct_b > 1 | features$bb_pct_b < 0)) +
        0.2 * as.integer(!is.na(features$return_lag1) & abs(features$return_lag1) > 0.04)
      ))
    } else {
      model   <- RealtimePipeline$models[[model_sym]]
      feat_names <- model$feature_names
      feat_vec   <- as.numeric(features[, intersect(feat_names, names(features))])
      # Pad missing features with 0
      full_vec <- setNames(rep(0, length(feat_names)), feat_names)
      full_vec[intersect(feat_names, names(features))] <- feat_vec
      dmat <- xgb.DMatrix(matrix(full_vec, nrow = 1,
                                  dimnames = list(NULL, feat_names)))
      prob <- predict(model, dmat)
    }

    buf <- RealtimePipeline$buffers[[sym]]
    n   <- nrow(buf)

    list(
      symbol    = sym,
      timestamp = buf$timestamp[n],
      price     = buf$price[n],
      volume    = buf$volume[n],
      prob      = prob,
      features  = features
    )
  },

  # Run one full cycle
  run_cycle = function() {
    new_data <- RealtimePipeline$consume_kafka("market_data_crypto", n = 15)
    if (is.null(new_data)) return(list())

    RealtimePipeline$update_buffer(new_data)

    results <- list()
    for (sym in names(RealtimePipeline$buffers)) {
      r <- tryCatch(RealtimePipeline$score(sym), error = function(e) NULL)
      if (!is.null(r)) results[[sym]] <- r
    }
    results
  }
)

cat("✓ Real-Time Pipeline loaded\n")
