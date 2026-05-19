#!/usr/bin/env python3
"""
FAST Kafka Consumer Bridge - Non-blocking
Optimized for real-time R integration
"""

import json
import sys
from kafka import KafkaConsumer
from kafka.errors import KafkaError

def consume_latest(topic, max_messages=5, timeout_ms=2000):
    """
    Consume latest messages quickly without blocking
    """
    try:
        consumer = KafkaConsumer(
            topic,
            bootstrap_servers=['localhost:9092'],
            auto_offset_reset='latest',  # Only get NEW messages
            enable_auto_commit=True,
            group_id='r-realtime-consumer',
            value_deserializer=lambda x: json.loads(x.decode('utf-8')),
            consumer_timeout_ms=timeout_ms,
            fetch_min_bytes=1,
            fetch_max_wait_ms=500
        )
        
        # Quick poll
        messages = consumer.poll(timeout_ms=timeout_ms, max_records=max_messages)
        
        count = 0
        for topic_partition, records in messages.items():
            for record in records:
                print(json.dumps(record.value))
                sys.stdout.flush()
                count += 1
                
                if count >= max_messages:
                    break
            
            if count >= max_messages:
                break
        
        consumer.close()
        
        return count
        
    except KafkaError as e:
        print(f"ERROR: Kafka error - {e}", file=sys.stderr)
        return 0
    except Exception as e:
        print(f"ERROR: {e}", file=sys.stderr)
        return 0

if __name__ == "__main__":
    topic = sys.argv[1] if len(sys.argv) > 1 else "market_data_crypto"
    max_msgs = int(sys.argv[2]) if len(sys.argv) > 2 else 5
    timeout = int(sys.argv[3]) if len(sys.argv) > 3 else 2000
    
    count = consume_latest(topic, max_msgs, timeout)
    
    # Exit code indicates success
    sys.exit(0 if count >= 0 else 1)
