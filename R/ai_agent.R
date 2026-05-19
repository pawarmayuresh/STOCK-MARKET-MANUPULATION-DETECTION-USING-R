# ============================================
# AI DECISION AGENT — SENSITIVE + DEMO MODE
# ============================================

library(data.table)

AIAgent <- list(

  decisions = data.table(
    timestamp   = as.POSIXct(character(0)),
    symbol      = character(0),
    price       = numeric(0),
    action      = character(0),
    stake       = character(0),
    manip_score = numeric(0),
    risk_level  = character(0),
    rsi         = numeric(0),
    trend       = character(0),
    bull_pts    = integer(0),
    bear_pts    = integer(0),
    reasoning   = character(0),
    price_spike = numeric(0),
    volume_spike= numeric(0),
    pump_dump   = numeric(0),
    volatility  = numeric(0),
    bb_breach   = numeric(0)
  ),

  decide = function(symbol, buf, manip_result, model_prob = NULL) {

    if (is.null(buf) || nrow(buf) < 5) return(NULL)

    p  <- buf$price
    v  <- buf$volume
    n  <- nrow(buf)
    f  <- manip_result$factors
    score <- manip_result$score

    # ── Technical indicators ─────────────────────────────────
    rets <- if (n > 1) diff(p) / head(p, -1) else 0
    rsi  <- {
      up <- mean(pmax(rets, 0), na.rm=TRUE)
      dn <- mean(pmax(-rets, 0), na.rm=TRUE)
      if (dn > 0) 100 - 100/(1 + up/dn) else 50
    }
    ma5  <- mean(tail(p, min(5,  n)))
    ma20 <- mean(tail(p, min(20, n)))
    trend_up <- ma5 > ma20
    ret1 <- if (length(rets) >= 1) tail(rets, 1) else 0
    ret5 <- if (n >= 6) (p[n] - p[n-5]) / p[n-5] else 0

    combined_score <- if (!is.null(model_prob)) 0.6*score + 0.4*model_prob else score

    # ── Multi-factor signal scoring ───────────────────────────
    # RSI zones (most important for varied signals)
    rsi_oversold    <- !is.na(rsi) && rsi < 35          # strong buy signal
    rsi_near_os     <- !is.na(rsi) && rsi >= 35 && rsi < 45  # mild buy
    rsi_neutral     <- !is.na(rsi) && rsi >= 45 && rsi <= 55 # hold zone
    rsi_near_ob     <- !is.na(rsi) && rsi > 55 && rsi <= 70  # mild sell
    rsi_overbought  <- !is.na(rsi) && rsi > 70          # strong sell signal

    # Short-term momentum (last tick vs 3-tick average)
    ret3_avg <- if (n >= 4) mean(diff(p[(n-3):n]) / head(p[(n-3):n],-1)) else ret1
    momentum_up   <- ret1 > 0 && ret3_avg > 0
    momentum_down <- ret1 < 0 && ret3_avg < 0
    momentum_reversal_up   <- ret1 > 0 && ret5 < 0   # bouncing from down
    momentum_reversal_down <- ret1 < 0 && ret5 > 0   # rolling over from up

    # Volume confirmation
    vol_confirm_up   <- !is.na(f$volume_spike) && f$volume_spike > 0.15 && ret1 > 0
    vol_confirm_down <- !is.na(f$volume_spike) && f$volume_spike > 0.15 && ret1 < 0

    # Bollinger band signals
    bb_oversold   <- !is.na(f$bb_breach) && f$bb_breach == 1 && p[n] < ma20
    bb_overbought <- !is.na(f$bb_breach) && f$bb_breach == 1 && p[n] > ma20

    # Bull and bear point scoring
    bull_pts <- sum(c(
      rsi_oversold,                    # 1pt: RSI < 35
      rsi_near_os,                     # 1pt: RSI 35-45
      momentum_reversal_up,            # 1pt: bouncing up from downtrend
      vol_confirm_up,                  # 1pt: volume confirms up move
      bb_oversold,                     # 1pt: below lower BB (oversold)
      trend_up && momentum_up          # 1pt: trend + momentum aligned up
    ))

    bear_pts <- sum(c(
      rsi_overbought,                  # 1pt: RSI > 70
      rsi_near_ob,                     # 1pt: RSI 55-70
      momentum_reversal_down,          # 1pt: rolling over from uptrend
      vol_confirm_down,                # 1pt: volume confirms down move
      bb_overbought,                   # 1pt: above upper BB (overbought)
      !trend_up && momentum_down       # 1pt: trend + momentum aligned down
    ))

    # ── Decision logic ────────────────────────────────────────
    action <- if (combined_score > 0.65) {
      "⚠️ AVOID"                        # manipulation detected
    } else if (combined_score > 0.40) {
      "👀 WATCH"                         # suspicious — reduce exposure    } else if (rsi_oversold && (momentum_reversal_up || vol_confirm_up)) {
      "🟢 BUY"                           # strong oversold bounce
    } else if (rsi_overbought && (momentum_reversal_down || vol_confirm_down)) {
      "🔴 SELL"                          # strong overbought rollover
    } else if (bull_pts >= 3 && bear_pts <= 1) {
      "🟢 BUY"
    } else if (bear_pts >= 3 && bull_pts <= 1) {
      "🔴 SELL"
    } else if (bull_pts >= 2 && bear_pts == 0) {
      "🟢 BUY"
    } else if (bear_pts >= 2 && bull_pts == 0) {
      "🔴 SELL"
    } else if (rsi_neutral || abs(bull_pts - bear_pts) <= 1) {
      "🟡 HOLD"                          # balanced signals
    } else if (bull_pts > bear_pts) {
      "🟢 BUY"
    } else {
      "🔴 SELL"
    }

    risk <- if (combined_score > 0.55) "HIGH"
            else if (combined_score > 0.20) "MEDIUM"
            else "LOW"

    stake_pct <- switch(action,
      "🟢 BUY"   = if(risk=="LOW") "Full position (100%)" else if(risk=="MEDIUM") "Half position (50%)" else "Small position (25%)",
      "🔴 SELL"  = "Exit position (100%)",
      "⚠️ AVOID" = "No position (0%) — manipulation detected",
      "👀 WATCH" = "Reduce to 25% — suspicious activity",
      "Maintain current position"
    )

    reasons <- c()
    if (!is.na(f$price_spike)     && f$price_spike > 0.2)     reasons <- c(reasons, sprintf("Price spike %.0f%%", f$price_spike*100))
    if (!is.na(f$volume_spike)    && f$volume_spike > 0.2)     reasons <- c(reasons, sprintf("Volume spike %.1fx", f$volume_spike*4+1))
    if (!is.na(f$pump_dump_score) && f$pump_dump_score > 0.1)  reasons <- c(reasons, "Pump & dump pattern")
    if (!is.na(f$volatility_score)&& f$volatility_score > 0.2) reasons <- c(reasons, "Elevated volatility")
    if (!is.na(f$bb_breach)       && f$bb_breach == 1)         reasons <- c(reasons, "Bollinger Band breach")
    if (rsi_oversold)   reasons <- c(reasons, sprintf("RSI oversold %.0f — bounce signal", rsi))
    if (rsi_overbought) reasons <- c(reasons, sprintf("RSI overbought %.0f — reversal signal", rsi))
    if (rsi_neutral)    reasons <- c(reasons, sprintf("RSI neutral %.0f — hold zone", rsi))
    if (momentum_reversal_up)   reasons <- c(reasons, "Momentum reversal UP (oversold bounce)")
    if (momentum_reversal_down) reasons <- c(reasons, "Momentum reversal DOWN (rolling over)")
    if (vol_confirm_up)   reasons <- c(reasons, "Volume confirms upward move")
    if (vol_confirm_down) reasons <- c(reasons, "Volume confirms downward move")
    if (trend_up)  reasons <- c(reasons, "Uptrend MA5>MA20")
    if (!trend_up) reasons <- c(reasons, "Downtrend MA5<MA20")
    if (length(reasons) == 0) reasons <- "Normal market — balanced signals"

    result <- data.table(
      timestamp   = Sys.time(),
      symbol      = symbol,
      price       = round(p[n], 2),
      action      = action,
      stake       = stake_pct,
      manip_score = round(combined_score, 4),
      risk_level  = risk,
      rsi         = round(rsi, 1),
      trend       = if(trend_up) "↑ UP" else "↓ DOWN",
      bull_pts    = bull_pts,
      bear_pts    = bear_pts,
      reasoning   = paste(reasons, collapse=" | "),
      price_spike = round(f$price_spike, 3),
      volume_spike= round(f$volume_spike, 3),
      pump_dump   = round(f$pump_dump_score, 3),
      volatility  = round(f$volatility_score, 3),
      bb_breach   = f$bb_breach
    )

    AIAgent$decisions <<- rbindlist(list(AIAgent$decisions, result), fill=TRUE)
    if (nrow(AIAgent$decisions) > 1000)
      AIAgent$decisions <<- tail(AIAgent$decisions, 1000)

    result
  },

  # ── DEMO: inject all 5 scenario types ───────────────────────
  inject_demo_scenarios = function() {
    now <- Sys.time()
    syms   <- c("BTCUSDT","ETHUSDT","BNBUSDT","SOLUSDT","ADAUSDT")
    prices <- c(71500,    2200,     590,      82,       0.24)

    # Each symbol gets a DIFFERENT scenario
    scenarios <- list(
      list(action="🟢 BUY",   stake="Full position (100%)",
           score=0.08, risk="LOW",    rsi=28, trend="↑ UP",
           bull=4, bear=0,
           reasoning="RSI oversold 28 | Uptrend MA5>MA20 | Momentum reversal UP | Volume confirms",
           ps=0.05, vs=0.30, pd=0.00, vl=0.10, bb=0),

      list(action="🔴 SELL",  stake="Exit position (100%)",
           score=0.38, risk="MEDIUM", rsi=74, trend="↓ DOWN",
           bull=0, bear=4,
           reasoning="RSI overbought 74 | Downtrend MA5<MA20 | Momentum reversal DOWN | Volume confirms",
           ps=0.20, vs=0.15, pd=0.25, vl=0.18, bb=1),

      list(action="⚠️ AVOID", stake="No position (0%) — manipulation detected",
           score=0.78, risk="HIGH",   rsi=82, trend="↑ UP",
           bull=1, bear=3,
           reasoning="Price spike 85% | Volume spike 6.2x | Pump & dump pattern | RSI overbought 82 | BB breach",
           ps=0.85, vs=0.90, pd=0.70, vl=0.80, bb=1),

      list(action="👀 WATCH", stake="Reduce to 25% — suspicious activity",
           score=0.42, risk="MEDIUM", rsi=61, trend="↑ UP",
           bull=2, bear=2,
           reasoning="Elevated volatility | Volume spike 3.1x | Uptrend MA5>MA20 | Score 0.42",
           ps=0.15, vs=0.45, pd=0.10, vl=0.40, bb=0),

      list(action="🟡 HOLD",  stake="Maintain current position",
           score=0.12, risk="LOW",    rsi=51, trend="↑ UP",
           bull=2, bear=2,
           reasoning="RSI neutral 51 | Balanced signals | Normal market conditions",
           ps=0.02, vs=0.05, pd=0.00, vl=0.05, bb=0)
    )

    for (i in seq_along(syms)) {
      sc  <- scenarios[[i]]
      row <- data.table(
        timestamp    = now - (length(syms)-i) * 30,
        symbol       = syms[i],
        price        = prices[i],
        action       = sc$action,
        stake        = sc$stake,
        manip_score  = sc$score,
        risk_level   = sc$risk,
        rsi          = sc$rsi,
        trend        = sc$trend,
        bull_pts     = sc$bull,
        bear_pts     = sc$bear,
        reasoning    = sc$reasoning,
        price_spike  = sc$ps,
        volume_spike = sc$vs,
        pump_dump    = sc$pd,
        volatility   = sc$vl,
        bb_breach    = sc$bb
      )
      AIAgent$decisions <<- rbindlist(list(AIAgent$decisions, row), fill=TRUE)
    }

    cat(sprintf("✓ Demo: BUY(BTCUSDT) SELL(ETHUSDT) AVOID(BNBUSDT) WATCH(SOLUSDT) HOLD(ADAUSDT)\n"))
  },

  latest  = function(symbol=NULL) {
    d <- AIAgent$decisions
    if (nrow(d)==0) return(NULL)
    if (!is.null(symbol)) d <- d[d$symbol==symbol]
    if (nrow(d)==0) return(NULL)
    tail(d, 1)
  },

  history = function(n=50) tail(AIAgent$decisions, n)
)

cat("✓ AI Agent loaded\n")
