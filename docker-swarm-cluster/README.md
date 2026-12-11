# EMQX cluster on Docker Swarm

This lab puts three EMQX nodes on three different Swarm hosts. It checks MQTT
delivery across all host pairs and shows how a client can reconnect to a
surviving host and subscribe again. It is not a production HA or session
durability recipe.

Unlike a three-replica Swarm service, this stack gives each broker a stable
Erlang node name, an overlay DNS alias and a placement constraint. Each of the
three single-task services publishes MQTT in **host mode**, so connecting to a
host's port 1883 selects the broker on that host rather than the ingress mesh.
There is no shared client IP or load balancer in this example.

## Prerequisites

- Three Linux hosts in the same Docker Swarm, one of which is a manager. Use
  different hosts if you intend to test host loss, not three containers on one
  host. Allow the [Swarm ports](https://docs.docker.com/engine/swarm/swarm-tutorial/#open-protocols-and-ports-between-the-hosts)
  only between the lab hosts. TCP 1883 must be unused and reachable from the
  test client on all three hosts.
- A private test network. The stack publishes plain MQTT on all interfaces on
  each selected host and does not configure client authentication or TLS. Keep
  port 1883 off public/untrusted networks. The Erlang cookie is for broker
  clustering, not MQTT client authentication. The Dashboard, Erlang
  distribution and RPC ports are not published.
- A client machine with Python 3.10 or newer. The base example pins the open
  source image `emqx/emqx:5.8.9`. For Enterprise 6.3.3, use the override below
  with a [license that allows a three-node cluster](https://docs.emqx.com/en/emqx/latest/get-started/deploy/license.html).

## Deploy on an existing lab Swarm

Run these commands from this directory on the manager. Replace the three
placeholder node names with **different** names from `docker node ls` and
ensure no other nodes carry these slot labels:

```sh
docker node ls
docker node update --label-add emqx_slot=1 swarm-worker-a
docker node update --label-add emqx_slot=2 swarm-worker-b
docker node update --label-add emqx_slot=3 swarm-manager
openssl rand -hex 32 | docker secret create emqx_node_cookie -
docker stack deploy -c stack.yml emqx-swarm
docker stack ps emqx-swarm
```

Use a dedicated lab Swarm because the node labels and external secret name are
shared within that Swarm. Keep the cookie out of source control. Do not pipe a
rendered `docker stack config` back to deploy: the file contains a shell snippet
whose dollar signs should be interpolated only once. Deploy from the original
files as shown above.

For a **fresh** Enterprise lab, create the license secret from the file
supplied for your cluster and deploy with both files **instead of** the base
deployment command. Do not reuse the 5.8.9 data volumes for a version upgrade:

```sh
docker secret create emqx_cluster_license /path/to/emqx.lic
docker stack deploy -c stack.yml -c stack.enterprise.yml emqx-swarm
```

Each service should be running on a different host. From each host, replace
`emqx1` in the filter with the local slot's service name if needed, and check
the membership from inside that broker:

```sh
task=$(docker ps --filter label=com.docker.swarm.service.name=emqx-swarm_emqx1 --format '{{.ID}}')
docker exec "$task" /opt/emqx/bin/emqx ctl cluster status
```

Wait until all three identities (`emqx@emqx1.swarm.test`,
`emqx@emqx2.swarm.test`, `emqx@emqx3.swarm.test`) appear as running
members. These are overlay addresses, not endpoints that MQTT clients should
use. A task left Pending usually indicates the corresponding node label is
missing or on a node that is not available. If the tasks run but
do not join, first look at broker logs, the overlay DNS aliases and Swarm
firewall rules; do not expose broker-internal ports as a workaround.

## Verify cross-host MQTT delivery

On the client machine, substitute the three host IP addresses or routable DNS
names. Run in a Python virtual environment from this directory:

```sh
python3 -m venv .venv
. .venv/bin/activate
python3 -m pip install -r requirements.txt
python3 check.py baseline swarm-worker-a swarm-worker-b swarm-manager
```

Expect six PASS lines, one for each ordered pair. The script waits for SUBACK
and checks the exact QoS 1 payload at the subscriber. A publisher PUBACK alone
does not satisfy the check.

## Verify recovery after loss of a worker host

Keep the manager and one worker running. From a separate test client, start:

```sh
python3 check.py failover swarm-worker-a swarm-worker-b swarm-manager
```

After the first PASS and the readiness prompt, power off the **first lab
worker host** (or stop its VM), not just its broker container. Do not use an
existing production host. The client detects the disconnect, explicitly
switches to the second host, reconnects with the same client ID and
`Clean Start=true`, subscribes again, and verifies a new message from the
third host. The printed interval starts at detected disconnect and ends at
receipt; it does not include failure detection. Record the time of host
shutdown separately if measuring end-to-end recovery. Bring the host back
after the test and check membership again.

This tests a client configured with a fallback endpoint and a fresh
subscription. It does **not** prove automatic failover of a single endpoint,
manager-quorum HA, persistent session recovery, offline message delivery,
zero message loss, or takeover of data from the failed host. The volumes are
host-local. The pinned broker stays down until that slot's host is available;
the other brokers continue to serve their own clients.

## Validation scope

The 5.8.9 example was exercised on Docker Engine 28.5.2 using three isolated
Docker-in-Docker engines on one machine. Each service landed on its assigned
Swarm node, all three brokers reported the same running membership, and all
six QoS 1 directions passed. After stopping a worker engine, the explicit
client fallback received a new message; after restarting the worker, all
three brokers were running again and the six directions passed again.

This is evidence for the stack and probe, not a test across three physical
hosts. The Enterprise override was checked with `docker stack config`; an
Enterprise runtime and failover require a licensed multi-host environment
and were not tested here.

## Clean up

On the manager, after restoring the test worker, remove the demo stack. Once
its services are gone, remove the demo secrets if no other stack uses them.
This does not remove the host-local data volumes:

```sh
docker stack rm emqx-swarm
# After docker stack services no longer lists this stack:
docker secret rm emqx_node_cookie
# Enterprise variant only:
# docker secret rm emqx_cluster_license
```

If you added the slot labels only for this lab, remove them with
`docker node update --label-rm emqx_slot HOST` on the manager. Keep or
separately remove the volumes on their own hosts; removing a volume deletes
its data.
