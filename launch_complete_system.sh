#!/bin/bash
# ============================================
# LAUNCH COMPLETE INTEGRATED SYSTEM
# Batch 4 (Kafka) + Batch 5 (Dashboard) + Batch 6 (Intelligence)
# ============================================

echo ""
echo "╔════════════════════════════════════════════════════════════╗"
echo "║                                                            ║"
echo "║     LAUNCHING COMPLETE MARKET INTELLIGENCE SYSTEM          ║"
echo "║                                                            ║"
echo "╚════════════════════════════════════════════════════════════╝"
echo ""

# Check if Kafka is running
echo "Checking Kafka status..."
if pgrep -f "kafka.Kafka" > /dev/null; then
    echo "✓ Kafka is running"
else
    echo "✗ Kafka is not running"
    echo "  Starting Kafka..."
    kafka-server-start /usr/local/etc/kafka/server.properties &
    sleep 5
fi

# Check if Kafka producer is running
echo ""
echo "Checking Kafka producer..."
if pgrep -f "kafka_producer.py" > /dev/null; then
    echo "✓ Kafka producer is running"
else
    echo "✗ Kafka producer is not running"
    echo "  Starting producer..."
    python3 kafka_producer.py &
    sleep 3
fi

# Launch dashboard
echo ""
echo "═══════════════════════════════════════════════════════════════"
echo "LAUNCHING COMPLETE INTEGRATED DASHBOARD"
echo "═══════════════════════════════════════════════════════════════"
echo ""
echo "Features:"
echo "  ✓ Live Kafka data stream (Batch 4)"
echo "  ✓ Advanced visualizations (Batch 5)"
echo "  ✓ Multi-market intelligence (Batch 6)"
echo "  ✓ Arbitrage detection"
echo "  ✓ Cross-market correlation"
echo "  ✓ Intelligence scoring"
echo "  ✓ Signal generation"
echo ""
echo "Dashboard will open at: http://localhost:XXXX"
echo ""

Rscript complete_dashboard.R
