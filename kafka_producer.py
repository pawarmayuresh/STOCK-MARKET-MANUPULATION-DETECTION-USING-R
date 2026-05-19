#!/usr/bin/env python3
"""
KAFKA PRODUCER - Market Data Ingestion
Fetches real-time data and publishes to Kafka topics
"""

import json
import time
import requests
from datetime import datetime
from kafka import KafkaProducer
from kafka.errors import KafkaError

# ============================================
# KAFKA PRODUCER SETUP
# ============================================

producer = KafkaProducer(
    bootstrap_servers=['localhost:9092'],
    value_serializer=lambda v: json.dumps(v).encode('utf-8'),
    key_serializer=lambda k: k.encode('utf-8') if k else None,
    acks='all',
    retries=3,
    max_in_flight_requests_per_connection=1
)

print("╔════════════════════════════════════════════════════════════╗")
print("║  KAFKA PRODUCER - MARKET DATA STREAM                       ║")
print("╚════════════════════════════════════════════════════════════╝\n")

# ============================================
# DATA FETCHERS
# ============================================

def fetch_stock_realtime(symbol):
    """Fetch real-time stock data from Yahoo Finance"""
    try:
        url = f"https://query1.finance.yahoo.com/v8/finance/chart/{symbol}"
        params = {'interval': '1m', 'range': '1d'}
        
        response = requests.get(url, params=params, timeout=10)
        response.raise_for_status()
        
        data = response.json()
        result = data['chart']['result'][0]
        meta = result['meta']
        
        return {
            'symbol': symbol,
            'market': 'stock',
            'source': 'yahoo',
            'timestamp': datetime.now().isoformat(),
            'price': meta.get('regularMarketPrice', 0),
            'volume': meta.get('regularMarketVolume', 0),
            'change': meta.get('regularMarketChange', 0),
            'change_pct': meta.get('regularMarketChangePercent', 0),
            'day_high': meta.get('regularMarketDayHigh', 0),
            'day_low': meta.get('regularMarketDayLow', 0),
            'open': meta.get('regularMarketOpen', 0),
            'prev_close': meta.get('previousClose', 0)
        }
    except Exception as e:
        print(f"  ✗ Error fetching {symbol}: {e}")
        return None

def fetch_crypto_realtime(symbol):
    """Fetch real-time crypto data from Binance"""
    try:
        url = f"https://api.binance.com/api/v3/ticker/24hr"
        params = {'symbol': symbol}
        
        response = requests.get(url, params=params, timeout=10)
        response.raise_for_status()
        
        data = response.json()
        
        return {
            'symbol': symbol,
            'market': 'crypto',
            'source': 'binance',
            'timestamp': datetime.now().isoformat(),
            'price': float(data.get('lastPrice', 0)),
            'volume': float(data.get('volume', 0)),
            'change': float(data.get('priceChange', 0)),
            'change_pct': float(data.get('priceChangePercent', 0)),
            'day_high': float(data.get('highPrice', 0)),
            'day_low': float(data.get('lowPrice', 0)),
            'open': float(data.get('openPrice', 0)),
            'prev_close': float(data.get('prevClosePrice', 0)),
            'bid_price': float(data.get('bidPrice', 0)),
            'ask_price': float(data.get('askPrice', 0)),
            'bid_qty': float(data.get('bidQty', 0)),
            'ask_qty': float(data.get('askQty', 0))
        }
    except Exception as e:
        print(f"  ✗ Error fetching {symbol}: {e}")
        return None

# ============================================
# KAFKA PUBLISHER
# ============================================

def publish_to_kafka(topic, key, data):
    """Publish data to Kafka topic"""
    try:
        future = producer.send(topic, key=key, value=data)
        future.get(timeout=5)
        return True
    except Exception as e:
        # Don't print — just skip
        return False

# ============================================
# STREAMING LOOP
# ============================================

def stream_market_data(stock_symbols, crypto_symbols, interval=5):
    """Main streaming loop"""
    
    print(f"Streaming Configuration:")
    print(f"  Stocks: {', '.join(stock_symbols)}")
    print(f"  Crypto: {', '.join(crypto_symbols)}")
    print(f"  Interval: {interval} seconds")
    print(f"  Topics: market_data_stock, market_data_crypto\n")
    print("Starting stream... (Press Ctrl+C to stop)\n")
    
    iteration = 0
    
    try:
        while True:
            iteration += 1
            timestamp = datetime.now().strftime("%H:%M:%S")
            print(f"[ {timestamp} ] Iteration {iteration}")
            print("─" * 60)
            
            # Fetch and publish stocks
            for symbol in stock_symbols:
                data = fetch_stock_realtime(symbol)
                if data:
                    success = publish_to_kafka('market_data_stock', symbol, data)
                    if success:
                        print(f"  ✓ {symbol}: ${data['price']:.2f} ({data['change_pct']:+.2f}%)")
            
            # Fetch and publish crypto
            for symbol in crypto_symbols:
                data = fetch_crypto_realtime(symbol)
                if data:
                    success = publish_to_kafka('market_data_crypto', symbol, data)
                    if success:
                        print(f"  ✓ {symbol}: ${data['price']:.2f} ({data['change_pct']:+.2f}%)")
            
            print(f"\nWaiting {interval} seconds...\n")
            time.sleep(interval)
            
    except KeyboardInterrupt:
        print("\n\n╔════════════════════════════════════════════════════════════╗")
        print("║  PRODUCER STOPPED                                          ║")
        print("╚════════════════════════════════════════════════════════════╝\n")
        producer.flush()
        producer.close()

# ============================================
# MAIN
# ============================================

if __name__ == "__main__":
    # All crypto symbols — no Yahoo Finance (rate limited)
    STOCK_SYMBOLS = []
    CRYPTO_SYMBOLS = ['BTCUSDT', 'ETHUSDT', 'BNBUSDT', 'SOLUSDT', 'ADAUSDT']
    INTERVAL = 3  # faster — every 3 seconds
    
    stream_market_data(STOCK_SYMBOLS, CRYPTO_SYMBOLS, INTERVAL)
