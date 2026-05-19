# ============================================
# MANIPULATION FEATURE ENGINE
# All 10 factor categories → numeric scores
# ============================================

library(data.table)

ManipulationFeatures <- list(

  # Rolling helpers
  roll_sd   = function(x, k) if (length(x) >= k) sd(tail(x,k),   na.rm=TRUE) else NA_real_,
  roll_mean = function(x, k) if (length(x) >= k) mean(tail(x,k), na.rm=TRUE) else NA_real_,
  roll_max  = function(x, k) if (length(x) >= k) max(tail(x,k),  na.rm=TRUE) else NA_real_,

  # ── 1. PRICE-BASED ───────────────────────────────────────────
  price_factors = function(buf) {
    p  <- buf$price
    n  <- length(p)
    if (n < 5) return(list(price_spike=0, price_crash=0, volatility_score=0,
                            ma_deviation=0, price_acceleration=0))

    ret1  <- if (n>=2) (p[n]-p[n-1])/p[n-1] else 0
    ret5  <- if (n>=6) (p[n]-p[n-5])/p[n-5] else 0
    vol5  <- ManipulationFeatures$roll_sd(diff(p)/head(p,-1), 5)
    vol20 <- ManipulationFeatures$roll_sd(diff(p)/head(p,-1), 20)
    ma20  <- ManipulationFeatures$roll_mean(p, 20)

    list(
      price_spike        = min(1, max(0, abs(ret1) / 0.05)),          # normalised 0-1
      price_crash        = min(1, max(0, -ret1 / 0.05)),
      volatility_score   = min(1, if (!is.na(vol5) && !is.na(vol20) && vol20>0)
                                    vol5/vol20/3 else 0),
      ma_deviation       = min(1, if (!is.na(ma20) && ma20>0)
                                    abs(p[n]-ma20)/ma20/0.05 else 0),
      price_acceleration = min(1, max(0, abs(ret1 - (if(n>=3)(p[n-1]-p[n-2])/p[n-2] else 0))/0.03))
    )
  },

  # ── 2. VOLUME-BASED ──────────────────────────────────────────
  volume_factors = function(buf) {
    v <- buf$volume
    n <- length(v)
    if (n < 5) return(list(volume_spike=0, volume_trend=0, volume_price_divergence=0))

    avg20 <- ManipulationFeatures$roll_mean(v, 20)
    avg5  <- ManipulationFeatures$roll_mean(v, 5)
    p     <- buf$price
    ret1  <- if (n>=2) (p[n]-p[n-1])/p[n-1] else 0

    list(
      volume_spike             = min(1, if (!is.na(avg20) && avg20>0) (v[n]/avg20-1)/4 else 0),
      volume_trend             = min(1, max(0, if (!is.na(avg5) && !is.na(avg20) && avg20>0)
                                               (avg5/avg20-1)/2 else 0)),
      volume_price_divergence  = min(1, if (!is.na(avg20) && avg20>0 && abs(ret1)<0.005)
                                         (v[n]/avg20-1)/3 else 0)
    )
  },

  # ── 3. ORDER BOOK PROXY (from OHLCV) ─────────────────────────
  orderbook_factors = function(buf) {
    n  <- nrow(buf)
    if (n < 3) return(list(spread_score=0, shadow_ratio=0, body_ratio=0))

    hl_range  <- buf$day_high[n] - buf$day_low[n]
    body      <- abs(buf$price[n] - buf$open[n])
    upper_sh  <- buf$day_high[n] - max(buf$price[n], buf$open[n])
    lower_sh  <- min(buf$price[n], buf$open[n]) - buf$day_low[n]
    avg_range <- mean(buf$day_high - buf$day_low, na.rm=TRUE)

    list(
      spread_score  = min(1, if (avg_range>0) hl_range/avg_range/3 else 0),
      shadow_ratio  = min(1, if (hl_range>0) (upper_sh+lower_sh)/hl_range else 0),
      body_ratio    = min(1, if (hl_range>0) 1 - body/hl_range else 0)
    )
  },

  # ── 4. BEHAVIORAL / PATTERN ──────────────────────────────────
  behavioral_factors = function(buf) {
    p <- buf$price
    v <- buf$volume
    n <- length(p)
    if (n < 15) return(list(pump_dump_score=0, trend_reversal=0, momentum_score=0))

    # Pump: price up >3% in last 5 bars
    pump  <- if (n>=6) max(0, (p[n]-p[n-5])/p[n-5]) else 0
    # Dump: price down after pump
    dump  <- if (n>=3) max(0, -(p[n]-p[n-2])/p[n-2]) else 0
    pump_dump <- min(1, (pump * dump * 100))

    # Trend reversal: direction change
    dir_now  <- sign(p[n] - p[max(1,n-2)])
    dir_prev <- sign(p[max(1,n-3)] - p[max(1,n-5)])
    reversal <- as.numeric(dir_now != dir_prev && dir_now != 0)

    # Momentum: RSI-like
    rets <- diff(p)/head(p,-1)
    up   <- mean(pmax(rets,0), na.rm=TRUE)
    dn   <- mean(pmax(-rets,0), na.rm=TRUE)
    rsi  <- if (dn>0) 100 - 100/(1+up/dn) else 100
    momentum_score <- min(1, abs(rsi-50)/50)

    list(pump_dump_score=min(1,pump_dump), trend_reversal=reversal,
         momentum_score=momentum_score)
  },

  # ── 5. STATISTICAL / ML ──────────────────────────────────────
  statistical_factors = function(buf) {
    p  <- buf$price
    n  <- length(p)
    if (n < 20) return(list(zscore_price=0, bb_breach=0, autocorr_break=0))

    mu   <- mean(p, na.rm=TRUE)
    sig  <- sd(p, na.rm=TRUE)
    z    <- if (sig>0) abs((p[n]-mu)/sig) else 0

    # Bollinger breach
    ma20 <- mean(tail(p,20))
    sd20 <- sd(tail(p,20))
    bb_up <- ma20 + 2*sd20; bb_dn <- ma20 - 2*sd20
    bb_breach <- as.numeric(p[n] > bb_up || p[n] < bb_dn)

    # Autocorrelation break (returns should be ~0 autocorr)
    rets <- diff(p)/head(p,-1)
    ac   <- if (length(rets)>=10) abs(cor(head(rets,-1), tail(rets,-1), use="complete.obs")) else 0

    list(zscore_price=min(1,z/4), bb_breach=bb_breach,
         autocorr_break=min(1, if(!is.na(ac)) ac else 0))
  },

  # ── COMPOSITE MANIPULATION SCORE ─────────────────────────────
  compute_score = function(buf) {
    if (is.null(buf) || nrow(buf) < 5) return(list(score=0, factors=list(), risk="LOW"))

    pf <- ManipulationFeatures$price_factors(buf)
    vf <- ManipulationFeatures$volume_factors(buf)
    of <- ManipulationFeatures$orderbook_factors(buf)
    bf <- ManipulationFeatures$behavioral_factors(buf)
    sf <- ManipulationFeatures$statistical_factors(buf)

    # Weighted composite (matches your formula)
    score <- min(1,
      0.25 * pf$price_spike +
      0.25 * vf$volume_spike +
      0.15 * pf$volatility_score +
      0.10 * bf$pump_dump_score +
      0.10 * sf$zscore_price +
      0.05 * of$spread_score +
      0.05 * sf$bb_breach +
      0.05 * vf$volume_price_divergence
    )

    # Lower thresholds so real market conditions register
    risk <- if (score > 0.55) "HIGH" else if (score > 0.20) "MEDIUM" else "LOW"

    list(
      score   = round(score, 4),
      risk    = risk,
      factors = c(pf, vf, of, bf, sf)
    )
  }
)

cat("✓ Manipulation Feature Engine loaded\n")
