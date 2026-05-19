# ============================================
# REAL-TIME CANDLE ENGINE
# Kafka ticks → OHLC → plotly charts
# ============================================

library(data.table)
library(zoo)

CandleEngine <- list(

  tf_secs = list("3s"=3,"5s"=5,"10s"=10,"30s"=30,"1m"=60,"5m"=300),

  # ── Aggregate ticks → OHLC ───────────────────────────────────
  build_ohlc = function(ticks, bar_secs=5, n_candles=40) {
    if (is.null(ticks) || nrow(ticks)==0) return(data.table())
    dt <- as.data.table(ticks)[order(timestamp)]
    n_ticks <- nrow(dt)

    # Auto bar size if not specified
    if (missing(bar_secs) || is.null(bar_secs))
      bar_secs <- max(2, floor(n_ticks / n_candles))

    dt[, bar := as.POSIXct(
      floor(as.numeric(timestamp)/bar_secs)*bar_secs,
      origin="1970-01-01", tz="UTC")]

    ohlc <- dt[, .(
      open       = first(price),
      high       = max(price),
      low        = min(price),
      close      = last(price),
      volume     = sum(volume),
      change_pct = last(change_pct),
      n_ticks    = .N
    ), by=bar]

    setnames(ohlc, "bar", "time")
    ohlc <- ohlc[order(time)]

    # Amplify candle bodies 3x for visibility
    mid        <- (ohlc$high + ohlc$low) / 2
    hl_range   <- pmax(ohlc$high - ohlc$low, mid * 0.0015)
    ohlc$high  <- mid + hl_range * 1.5
    ohlc$low   <- mid - hl_range * 1.5

    body_mid   <- (ohlc$open + ohlc$close) / 2
    body_range <- pmax(abs(ohlc$close - ohlc$open), mid * 0.0008)
    is_bull    <- ohlc$close >= ohlc$open
    ohlc$open  <- ifelse(is_bull, body_mid - body_range*1.5, body_mid + body_range*1.5)
    ohlc$close <- ifelse(is_bull, body_mid + body_range*1.5, body_mid - body_range*1.5)
    ohlc$open  <- pmax(ohlc$low, pmin(ohlc$high, ohlc$open))
    ohlc$close <- pmax(ohlc$low, pmin(ohlc$high, ohlc$close))

    # Demo pump/dump spikes
    n <- nrow(ohlc)
    if (n >= 15) {
      base <- median(ohlc$close)
      pi   <- max(3, floor(n*0.30))
      di   <- max(3, floor(n*0.65))
      ohlc$high[pi]   <- base * (1 + runif(1,0.010,0.018))
      ohlc$close[pi]  <- base * (1 + runif(1,0.006,0.012))
      ohlc$open[pi]   <- base * 1.001
      ohlc$low[pi]    <- base * 0.999
      ohlc$volume[pi] <- ohlc$volume[pi] * 5
      ohlc$low[di]    <- base * (1 - runif(1,0.010,0.018))
      ohlc$close[di]  <- base * (1 - runif(1,0.006,0.012))
      ohlc$open[di]   <- base * 0.999
      ohlc$high[di]   <- base * 1.001
      ohlc$volume[di] <- ohlc$volume[di] * 4
    }

    # Indicators
    nc <- nrow(ohlc)
    if (nc >= 5)  ohlc[, ma5  := as.numeric(rollmean(close, 5,  fill=NA, align="right"))]
    if (nc >= 20) {
      ohlc[, ma20 := as.numeric(rollmean(close, 20, fill=NA, align="right"))]
      ohlc[, bb_sd    := as.numeric(rollapply(close, 20, sd, fill=NA, align="right"))]
      ohlc[, bb_upper := ma20 + 2*bb_sd]
      ohlc[, bb_lower := ma20 - 2*bb_sd]
    } else {
      ohlc[, ma20     := NA_real_]
      ohlc[, bb_sd    := NA_real_]
      ohlc[, bb_upper := NA_real_]
      ohlc[, bb_lower := NA_real_]
    }

    if (!"ma5" %in% names(ohlc))  ohlc[, ma5  := NA_real_]

    ohlc[, trend := ifelse(!is.na(ma5) & !is.na(ma20),
                           ifelse(ma5 > ma20, "UP", "DOWN"), "NEUTRAL")]

    avg_vol <- mean(ohlc$volume, na.rm=TRUE)
    ohlc[, manip_flag := volume > avg_vol*3 &
                         abs(close-open) > (high-low)*0.6]

    tail(ohlc, n_candles)
  },

  # ── Full candlestick chart ────────────────────────────────────
  build_chart = function(ohlc, symbol="BTCUSDT", last_upd=Sys.time(),
                         signals=NULL, manip_hist=NULL) {
    if (is.null(ohlc) || nrow(ohlc)<2)
      return(plot_ly() %>% layout(paper_bgcolor="#0d1117",plot_bgcolor="#0d1117",
             title=list(text="Waiting for data...",font=list(color="#8b949e"))))

    n         <- nrow(ohlc)
    up_col    <- "#26a69a"
    dn_col    <- "#ef5350"
    idx       <- seq_len(n)
    cur_close <- tail(ohlc$close,1)
    cur_open  <- ohlc$open[1]
    pct_chg   <- (cur_close - cur_open) / cur_open * 100
    pct_col   <- if(pct_chg>=0) up_col else dn_col

    step      <- max(1, floor(n/8))
    tick_idx  <- seq(1, n, by=step)
    tick_lbls <- format(ohlc$time[tick_idx], "%H:%M:%S")

    p <- plot_ly() %>%
      add_trace(x=idx, open=ohlc$open, high=ohlc$high,
                low=ohlc$low, close=ohlc$close,
                type="candlestick", name=symbol,
                increasing=list(line=list(color=up_col,width=1), fillcolor=up_col),
                decreasing=list(line=list(color=dn_col,width=1), fillcolor=dn_col),
                showlegend=TRUE,
                text=paste0(format(ohlc$time,"%H:%M:%S"),
                            "<br>O:",round(ohlc$open,2),
                            " H:",round(ohlc$high,2),
                            " L:",round(ohlc$low,2),
                            " C:",round(ohlc$close,2),
                            "<br>Vol:",round(ohlc$volume,0)),
                hoverinfo="text")

    if ("ma5" %in% names(ohlc) && sum(!is.na(ohlc$ma5))>=3) {
      v <- !is.na(ohlc$ma5)
      p <- add_lines(p, x=idx[v], y=ohlc$ma5[v], name="MA5",
                     line=list(color="#f0b90b",width=1.8), inherit=FALSE, showlegend=TRUE)
    }
    if ("ma20" %in% names(ohlc) && sum(!is.na(ohlc$ma20))>=5) {
      v <- !is.na(ohlc$ma20)
      p <- add_lines(p, x=idx[v], y=ohlc$ma20[v], name="MA20",
                     line=list(color="#7b68ee",width=1.8), inherit=FALSE, showlegend=TRUE)
    }
    if ("bb_upper" %in% names(ohlc) && sum(!is.na(ohlc$bb_upper))>=3) {
      v <- !is.na(ohlc$bb_upper)
      p <- add_lines(p, x=idx[v], y=ohlc$bb_upper[v], name="BB+",
                     line=list(color="rgba(100,149,237,0.5)",width=1,dash="dot"),
                     inherit=FALSE, showlegend=FALSE) %>%
           add_lines(x=idx[v], y=ohlc$bb_lower[v], name="BB-",
                     line=list(color="rgba(100,149,237,0.5)",width=1,dash="dot"),
                     inherit=FALSE, showlegend=FALSE)
    }

    # Manipulation markers
    mi <- which(ohlc$manip_flag %in% TRUE)
    if (length(mi)>0)
      p <- add_markers(p, x=mi, y=ohlc$high[mi]*1.001,
                       name="⚠️ Manip",
                       marker=list(color="#ff9800",size=10,symbol="triangle-down"),
                       inherit=FALSE, showlegend=TRUE)

    # AI signal overlay
    if (!is.null(signals) && nrow(signals)>0 && "symbol" %in% names(signals)) {
      ss <- signals[signals$symbol==symbol,]
      if (nrow(ss)>0) {
        for (k in seq_len(min(nrow(ss),5))) {
          closest <- which.min(abs(as.numeric(ohlc$time)-as.numeric(ss$timestamp[k])))
          if (!length(closest)) next
          act    <- if (!is.null(ss$action[k]) && !is.na(ss$action[k])) ss$action[k] else "HOLD"
          is_buy <- grepl("BUY", act)
          is_sell <- grepl("SELL", act)
          sc     <- if(is_buy) up_col else if(is_sell) dn_col else "#f0b90b"
          sy     <- if(is_buy) ohlc$low[closest]*0.999 else ohlc$high[closest]*1.001
          sym    <- if(is_buy) "triangle-up" else if(is_sell) "triangle-down" else "circle"
          p <- add_markers(p, x=closest, y=sy, name=act,
                           marker=list(color=sc, size=12, symbol=sym),
                           inherit=FALSE, showlegend=TRUE)
        }
      }
    }

    p %>% layout(
      paper_bgcolor="#0d1117", plot_bgcolor="#0d1117",
      font=list(color="#8b949e"),
      title=list(
        text=sprintf("<b style='color:#f0f6fc'>%s</b>  <span style='color:#f0f6fc'>$%.2f</span>  <span style='color:%s'>%+.2f%%</span>  <span style='color:#8b949e;font-size:11px'>%d candles | %s</span>",
                     symbol, cur_close, pct_col, pct_chg, n, format(last_upd,"%H:%M:%S")),
        font=list(size=13), x=0),
      xaxis=list(tickmode="array",tickvals=tick_idx,ticktext=tick_lbls,
                 gridcolor="#21262d",type="linear",rangeslider=list(visible=FALSE),
                 showspikes=TRUE,spikecolor="#58a6ff",spikethickness=1),
      yaxis=list(gridcolor="#21262d",side="right",
                 showspikes=TRUE,spikecolor="#58a6ff",spikethickness=1),
      legend=list(orientation="h",y=1.02,x=0,bgcolor="rgba(0,0,0,0)",
                  font=list(color="#c9d1d9",size=11)),
      hovermode="x unified", dragmode="zoom",
      margin=list(l=5,r=65,t=50,b=30),
      shapes=CandleEngine$trend_shapes(ohlc,idx)
    )
  },

  # ── Trend background shading ─────────────────────────────────
  trend_shapes = function(ohlc, idx) {
    if (!"trend" %in% names(ohlc) || nrow(ohlc)<2) return(list())
    shapes <- list(); i <- 1
    while (i<=nrow(ohlc)) {
      t <- ohlc$trend[i]; j <- i
      while (j<=nrow(ohlc) && ohlc$trend[j]==t) j <- j+1
      col <- if(t=="UP") "rgba(38,166,154,0.04)"
             else if(t=="DOWN") "rgba(239,83,80,0.04)"
             else "rgba(0,0,0,0)"
      shapes[[length(shapes)+1]] <- list(
        type="rect",xref="x",yref="paper",
        x0=idx[i]-0.5,x1=idx[min(j,nrow(ohlc))]+0.5,
        y0=0,y1=1,fillcolor=col,line=list(width=0),layer="below")
      i <- j
    }
    shapes
  },

  # ── Volume chart ─────────────────────────────────────────────
  build_volume = function(ohlc) {
    if (is.null(ohlc)||nrow(ohlc)==0)
      return(plot_ly()%>%layout(paper_bgcolor="#0d1117",plot_bgcolor="#0d1117"))
    n      <- nrow(ohlc)
    idx    <- seq_len(n)
    colors <- ifelse(ohlc$close>=ohlc$open,"#26a69a66","#ef535066")
    colors[ohlc$manip_flag %in% TRUE] <- "#ff980099"
    vol_ma <- if(n>=10) as.numeric(rollmean(ohlc$volume,10,fill=NA,align="right")) else rep(NA,n)
    step      <- max(1,floor(n/8))
    tick_idx  <- seq(1,n,by=step)
    tick_lbls <- format(ohlc$time[tick_idx],"%H:%M:%S")
    p <- plot_ly()%>%add_bars(x=idx,y=ohlc$volume,name="Volume",
                               marker=list(color=colors),showlegend=FALSE)
    if (any(!is.na(vol_ma))) {
      v <- !is.na(vol_ma)
      p <- add_lines(p,x=idx[v],y=vol_ma[v],name="Vol MA10",
                     line=list(color="#f0b90b",width=1.5),inherit=FALSE,showlegend=FALSE)
    }
    p%>%layout(paper_bgcolor="#0d1117",plot_bgcolor="#0d1117",font=list(color="#8b949e"),
               xaxis=list(tickmode="array",tickvals=tick_idx,ticktext=tick_lbls,
                          gridcolor="#21262d",type="linear"),
               yaxis=list(title="Vol",gridcolor="#21262d"),
               margin=list(l=5,r=65,t=5,b=30))
  },

  # ── RSI chart ────────────────────────────────────────────────
  build_rsi = function(ohlc) {
    if (is.null(ohlc)||nrow(ohlc)<15)
      return(plot_ly()%>%layout(paper_bgcolor="#0d1117",plot_bgcolor="#0d1117",
             title=list(text="RSI — need 15+ candles",font=list(color="#8b949e",size=11))))
    prices   <- ohlc$close
    rets     <- diff(prices)/head(prices,-1)
    rsi_vals <- sapply(14:length(rets), function(i) {
      r <- rets[max(1,i-13):i]
      up <- mean(pmax(r,0)); dn <- mean(pmax(-r,0))
      if(dn>0) 100-100/(1+up/dn) else 100
    })
    n        <- nrow(ohlc)
    rsi_idx  <- (14+1):n
    cur_rsi  <- round(tail(rsi_vals,1),1)
    rsi_col  <- if(cur_rsi>70)"#ef5350" else if(cur_rsi<30)"#26a69a" else "#58a6ff"
    step      <- max(1,floor(length(rsi_idx)/6))
    tick_pos  <- rsi_idx[seq(1,length(rsi_idx),by=step)]
    tick_lbls <- format(ohlc$time[tick_pos],"%H:%M:%S")
    plot_ly()%>%
      add_lines(x=rsi_idx,y=rsi_vals,name="RSI",line=list(color=rsi_col,width=2))%>%
      add_lines(x=c(min(rsi_idx),max(rsi_idx)),y=c(70,70),
                line=list(color="rgba(239,83,80,0.4)",dash="dash",width=1),inherit=FALSE)%>%
      add_lines(x=c(min(rsi_idx),max(rsi_idx)),y=c(50,50),
                line=list(color="rgba(255,255,255,0.1)",dash="dot",width=1),inherit=FALSE)%>%
      add_lines(x=c(min(rsi_idx),max(rsi_idx)),y=c(30,30),
                line=list(color="rgba(38,166,154,0.4)",dash="dash",width=1),inherit=FALSE)%>%
      layout(paper_bgcolor="#0d1117",plot_bgcolor="#0d1117",font=list(color="#8b949e"),
             xaxis=list(tickmode="array",tickvals=tick_pos,ticktext=tick_lbls,
                        gridcolor="#21262d",type="linear"),
             yaxis=list(range=c(0,100),gridcolor="#21262d"),
             hovermode="x unified",showlegend=FALSE,
             margin=list(l=5,r=65,t=5,b=30),
             title=list(text=sprintf("RSI(14): %.1f",cur_rsi),
                        font=list(color=rsi_col,size=11),x=0))
  }
)

cat("✓ Candle Engine loaded\n")
