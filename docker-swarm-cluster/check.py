#!/usr/bin/env python3
"""Check cross-host MQTT delivery and an optional client failover on a lab Swarm."""

import argparse
from contextlib import ExitStack
from itertools import permutations
from queue import Empty, Queue
from time import monotonic
from uuid import uuid4

from paho.mqtt import client as mqtt


def wait(queue, description, timeout=10):
    try:
        return queue.get(timeout=timeout)
    except Empty as exc:
        raise RuntimeError(f"Timed out waiting for {description}") from exc


class Peer:
    def __init__(self, stack, host, port, client_id=None):
        self.host = host
        self.connected = Queue()
        self.disconnected = Queue()
        self.subscribed = Queue()
        self.received = Queue()
        self.published = Queue()
        self.client = mqtt.Client(
            mqtt.CallbackAPIVersion.VERSION2,
            client_id=client_id or f"swarm-demo-{uuid4().hex}",
            protocol=mqtt.MQTTv5,
            reconnect_on_failure=False,
        )
        self.client.connect_timeout = 5.0
        self.client.on_connect = lambda _, __, flags, code, ___: self.connected.put(
            (flags.session_present, code.value)
        )
        self.client.on_disconnect = lambda _, __, flags, code, ___: self.disconnected.put(
            code.value
        )
        self.client.on_subscribe = lambda _, __, mid, codes, ___: self.subscribed.put(
            (mid, [code.value for code in codes])
        )
        self.client.on_publish = lambda _, __, mid, code, ___: self.published.put(
            (mid, code.value)
        )
        self.client.on_message = lambda _, __, msg: self.received.put(
            (msg.topic, msg.payload, msg.qos, msg.retain)
        )
        self.client.connect(host, port, keepalive=4, clean_start=True)
        stack.callback(self.close)
        self.client.loop_start()
        if wait(self.connected, f"{host} CONNACK") != (False, 0):
            raise RuntimeError(f"{host} did not accept a fresh MQTT session")

    def close(self):
        self.client.disconnect()
        self.client.loop_stop()

    def subscribe(self, topic):
        rc, mid = self.client.subscribe(topic, qos=1)
        if rc != mqtt.MQTT_ERR_SUCCESS:
            raise RuntimeError(f"{self.host} could not enqueue SUBSCRIBE: {rc}")
        if wait(self.subscribed, f"{self.host} SUBACK") != (mid, [1]):
            raise RuntimeError(f"{self.host} did not grant QoS 1")

    def send(self, topic, payload):
        msg = self.client.publish(topic, payload, qos=1, retain=False)
        if msg.rc != mqtt.MQTT_ERR_SUCCESS:
            raise RuntimeError(f"{self.host} could not enqueue PUBLISH: {msg.rc}")
        mid, code = wait(self.published, f"{self.host} PUBACK")
        if mid != msg.mid or code != 0:
            raise RuntimeError(f"{self.host} did not acknowledge PUBLISH (code {code})")

    def expect(self, topic, payload):
        if wait(self.received, f"{self.host} downstream PUBLISH") != (topic, payload, 1, False):
            raise RuntimeError(f"{self.host} did not receive the expected QoS 1 payload")


def exchange(publisher, subscriber, topic):
    subscriber.subscribe(topic)
    probe = uuid4().hex.encode("ascii")
    publisher.send(topic, probe)
    subscriber.expect(topic, probe)
    print(f"PASS: {publisher.host} -> {subscriber.host}: matching QoS 1 payload", flush=True)


def baseline(hosts, port):
    with ExitStack() as stack:
        peers = [Peer(stack, host, port) for host in hosts]
        for src, dst in permutations(peers, 2):
            exchange(src, dst, f"swarm-demo/{uuid4().hex}")


def failover(hosts, port, timeout):
    failed, survivor, publisher = hosts
    subscriber_id = f"swarm-demo-failover-{uuid4().hex}"
    topic = f"swarm-demo/{uuid4().hex}"
    with ExitStack() as stack:
        pub = Peer(stack, publisher, port)
        sub = Peer(stack, failed, port, subscriber_id)
        exchange(pub, sub, topic)
        print(f"Ready: take the lab host {failed} offline now.", flush=True)
        wait(sub.disconnected, f"{failed} disconnect", timeout)
        observed = monotonic()
        print(f"Client detected disconnect from {failed}; switching to {survivor}.", flush=True)
        recovered = Peer(stack, survivor, port, subscriber_id)
        exchange(pub, recovered, topic)
        print(f"PASS: {monotonic() - observed:.2f}s from detected disconnect to receipt "
              "(includes fresh CONNECT and SUBSCRIBE; excludes failure detection).", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--port", type=int, default=1883)
    commands = parser.add_subparsers(dest="mode", required=True)
    before = commands.add_parser("baseline", help="test all six directions across three hosts")
    before.add_argument("hosts", nargs=3, metavar="HOST")
    after = commands.add_parser("failover", help="wait for loss, then reconnect to a survivor")
    after.add_argument("hosts", nargs=3, metavar="HOST",
                       help="in order: host to stop, subscriber fallback, publisher host")
    after.add_argument("--wait", type=float, default=120, metavar="SECONDS")
    args = parser.parse_args()
    if len(set(args.hosts)) != 3:
        parser.error("supply three distinct Swarm host addresses")
    if not 1 <= args.port <= 65535:
        parser.error("--port must be between 1 and 65535")
    try:
        if args.mode == "baseline":
            baseline(args.hosts, args.port)
        else:
            if args.wait <= 0:
                parser.error("--wait must be positive")
            failover(args.hosts, args.port, args.wait)
    except (OSError, RuntimeError) as exc:
        parser.exit(1, f"FAIL: {exc}\n")


if __name__ == "__main__":
    main()
