#!/usr/bin/env python3
"""
Kafka Consumer Bridge for R
Consumes messages and outputs as JSON for R to process
"""

import json
import sys
from kafka import KafkaConsumer

def consume_messages(topic, max_messages=10):
    """Consume messages and print as JSON"""
    try:
        consumer = KafkaConsumer(
            topic,
            bootstrap_servers=['localhost:9092'],
            auto_offset_reset='earliest',
            enable_auto_commit=False,
            group_id='r-consumer-bridge',
            value_deserializer=lambda x: json.loads(x.decode('utf-8')),
            consumer_timeout_ms=5000
        )
        
        # Wait for partition assignment
        consumer.poll(timeout_ms=1000)
        
        # Seek to beginning
        partitions = consumer.assignment()
        if partitions:
            consumer.seek_to_beginning(*partitions)
        
        count = 0
        for message in consumer:
            print(json.dumps(message.value))
            sys.stdout.flush()
            count += 1
            
            if count >= max_messages:
                break
        
        consumer.close()
        
    except Exception as e:
        print(f"ERROR: {e}", file=sys.stderr)
        sys.exit(1)

if __name__ == "__main__":
    topic = sys.argv[1] if len(sys.argv) > 1 else "market_data_crypto"
    max_msgs = int(sys.argv[2]) if len(sys.argv) > 2 else 10
    
    consume_messages(topic, max_msgs)
