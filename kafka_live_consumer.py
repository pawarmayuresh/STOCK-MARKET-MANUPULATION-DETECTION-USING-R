#!/usr/bin/env python3
"""
Live Kafka Consumer - Reads ALL partitions, gets latest N messages per partition
"""
import json, sys
from kafka import KafkaConsumer
from kafka.structs import TopicPartition

def get_latest_messages(topic, count_per_partition=100):
    try:
        consumer = KafkaConsumer(bootstrap_servers=['localhost:9092'],
                                  value_deserializer=lambda x: json.loads(x.decode('utf-8')))
        
        # Get all partitions for this topic
        partitions = consumer.partitions_for_topic(topic)
        if not partitions:
            consumer.close()
            return 0
        
        tps = [TopicPartition(topic, p) for p in partitions]
        consumer.assign(tps)
        
        # Seek to end of each partition, then back N messages
        consumer.seek_to_end(*tps)
        end_offsets = {tp: consumer.position(tp) for tp in tps}
        
        for tp in tps:
            start = max(0, end_offsets[tp] - count_per_partition)
            consumer.seek(tp, start)
        
        # Collect messages from all partitions
        messages = []
        max_polls = 20
        for _ in range(max_polls):
            records = consumer.poll(timeout_ms=500, max_records=count_per_partition * len(tps))
            if not records:
                break
            for tp, recs in records.items():
                for r in recs:
                    messages.append(r.value)
            # Check if we've reached end of all partitions
            done = all(consumer.position(tp) >= end_offsets[tp] for tp in tps)
            if done:
                break
        
        consumer.close()
        
        # Sort by timestamp
        messages.sort(key=lambda m: m.get('timestamp', ''))
        
        for msg in messages:
            print(json.dumps(msg))
            sys.stdout.flush()
        
        return len(messages)
        
    except Exception as e:
        print(f"ERROR: {e}", file=sys.stderr)
        return 0

if __name__ == "__main__":
    topic = sys.argv[1] if len(sys.argv) > 1 else "market_data_crypto"
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 100
    get_latest_messages(topic, count)
