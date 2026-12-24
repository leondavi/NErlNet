# Device discovery and sessions

Nerlnet 1.7.2 lets a computer find the Nerlnet devices of its LAN (every machine where
`NerlnetRun.sh` runs) and run one experiment after another on the same running devices,
without restarting `NerlnetRun.sh` in between.

* [Discovery](#discovery): `nerlnet discover`, `ApiServer.discover()`, protocol v1
* [Sessions](#sessions): every deployment is a session; `POST /session/end` gets a device ready for the next one
* [Security model](#security-model) and [firewall notes](#firewall-notes)
* [In the desktop apps](#in-the-desktop-apps)

---

## Discovery

### Command line

```bash
nerlnet discover                       # UDP broadcast; TCP sweep of the local /24 when nothing answers
nerlnet discover --timeout 3           # wait longer for replies (default 1.5 s)
nerlnet discover --sweep               # also sweep the local /24(s) over TCP
nerlnet discover --sweep 10.0.4.0/24   # sweep these ranges (several CIDRs allowed)
nerlnet discover --host 10.1.2.3       # also ask this address directly (unicast UDP)
nerlnet discover --no-sweep --json     # machine readable
```

```
HOST       IP             VERSION  RELEASE    STATE         SESSION                       DEVICE  BACKENDS
lab-node1  192.168.1.20   1.7.2    Serotonin  running       api-4f1c.. (mnist) deployed   pc1     torch,onnx
lab-node2  192.168.1.21   1.7.2    Serotonin  waiting_init  -                             -       torch
```

`nerlnet discover` runs `src_py/apiServer/nerl_discovery.py` with the system `python3`
(standard library only, the Nerlnet venv is not needed). `--max-hosts` (default 1024) bounds a sweep.

### Python

```python
from apiServer import ApiServer
api = ApiServer()
hosts = api.discover()                                  # same as nerl_discovery.discover()
hosts = api.discover(sweep="192.168.1.0/24", timeout=3)
for h in hosts:
    print(h["hostname"], h["ip"], h["state"], h["session"])
```

`nerl_discovery.discover(timeout=1.5, port=8484, broadcast=True, sweep=None, max_hosts=1024,
concurrency=64, targets=None)`:

| argument | meaning |
|----------|---------|
| `broadcast` | send the request to `255.255.255.255`, to the directed broadcast of every IPv4 interface and to `127.0.0.1` |
| `targets` | more addresses to ask by unicast UDP (hosts behind a router) |
| `sweep` | `None`: TCP sweep of the local /24(s) only when UDP found nothing; `"auto"`/`True`: always; a CIDR string (comma separated) or a list: those ranges; `False`: never |
| `max_hosts` | the sweep raises `ValueError` beyond this many addresses |

Interfaces are read from `ip -o -4 addr show` (Linux) or `ifconfig` (macOS, BSD, net-tools),
with the default-route address as a /24 fallback. The automatic sweep covers the /24 around every
private, non-loopback interface address (a /16 interface is not swept whole).

Each host is a dict:

| key | |
|-----|---|
| `hostname`, `ip` | `ip` is the address to use: the device IP when it answered there and is not loopback, else the first non-loopback address that answered |
| `addrs` | every address that answered (loopback, each interface) |
| `ips`, `device_ip`, `http_port`, `version`, `release`, `state`, `session`, `device`, `entities`, `backends`, `os`, `arch`, `otp`, `uptime_s` | as in the reply below |
| `sources` | `["udp"]`, `["http"]` or both |
| `legacy` | `true` for a device before 1.7.2 found by the sweep (its `/status` holds only `state` and `version`) |

Replies of one machine (same `hostname` and interface list `ips`) are merged into one host.

### Protocol v1 (the contract for every client)

**Transport.** UDP, port **8484** (the number of the HTTP initiator port). The responder is a
`gen_server` of the Nerlnet VM (`src_erl/NerlnetApp/src/nerlDiscovery.erl`, child of
`nerlnetApp_sup`); it listens on IPv4 `0.0.0.0:8484` and, when available, IPv6 `[::]:8484`.

**Request.** One datagram, ASCII, no other bytes:

```
NERLNET-DISCOVER 1 <nonce>
```

* `1` is the protocol version.
* `<nonce>`: 1 to 32 hex characters (`[0-9a-fA-F]`), chosen randomly by the client per discovery
  run; the reply echoes it, so replies to other clients or earlier runs are ignored.
* One trailing `\n` or `\r\n` is accepted (so `printf ... | nc -u` works).
* A datagram longer than **128 bytes**, with another version, or not matching the grammar is dropped
  without a reply.

Clients send the request to the limited broadcast `255.255.255.255:8484`, to the directed
broadcast of every interface, and to any unicast address they want, and may repeat it once (UDP
loses packets). They collect replies until their timeout (1.5 s by default).

**Reply.** Unicast to the source address and port of the request; one compact JSON object (UTF-8,
at most **1200 bytes**):

```json
{"nerlnet":1,"nonce":"4f1c9a0b2d3e4f50","version":"1.7.2","release":"Serotonin",
 "hostname":"lab-node1","ips":["192.168.1.20"],"device_ip":"192.168.1.20","http_port":8484,
 "state":"running",
 "session":{"id":"api-4f1c..","state":"deployed","name":"mnist","started_at":"2026-12-23T10:00:00Z"},
 "device":"pc1","entities":["mainServer","r1","c1","s1"],
 "backends":["torch","onnx"],"os":"linux","arch":"x86_64","otp":"28","uptime_s":5321}
```

| key | type | meaning |
|-----|------|---------|
| `nerlnet` | int | protocol version (1) |
| `nonce` | string | the nonce of the request |
| `version`, `release` | string | first line of `VERSION` / `RELEASE_NAME` of the checkout (`[A-Za-z0-9._+-]`, ≤ 32 chars); fallback: the application version / `"unknown"` |
| `hostname` | string | host name (`[A-Za-z0-9._+-]`, ≤ 64 chars) |
| `ips` | [string] | IPv4 addresses of the interfaces that are up (loopback only when there is no other), ≤ 8 |
| `device_ip` | string or null | the IP this device uses in a distributed configuration (`--device-ip`, `NERLNET_DEVICE_IP` or the subnet match) |
| `http_port` | int | port of the HTTP initiator (`/status`, `/sendJsons`, `/session/end`) |
| `state` | string | initiator lifecycle: `waiting_init`, `deploying`, `running`, `resetting` (`down` while the initiator restarts) |
| `session` | object | `id`, `state` (`no_session`, `deploying`, `deployed`), `name`, `started_at` - see [Sessions](#sessions) |
| `device`, `entities` | string, [string] | only while deployed: this device's name and entities in the DC file |
| `entities_truncated` | bool | present when `entities` was shortened to fit 1200 bytes |
| `backends` | [string] | worker backends whose NIF is loaded: `torch`, `onnx` |
| `os`, `arch`, `otp` | string | `darwin`/`linux`, `aarch64`/`x86_64`, OTP release |
| `uptime_s` | int | seconds since the VM started |

Clients must ignore unknown keys. When the reply would exceed 1200 bytes the responder shortens
`entities` first, then `ips`, then the session to `id`/`state`.

**TCP fallback.** `GET http://<host>:8484/status` returns the same fields (without `nerlnet` and
`nonce`, with the full session object, see below) plus the legacy keys `state`, `version` and,
after a failed deployment, `lastError`. A sweep recognises a Nerlnet device by a JSON object with
`state` and `version`; a reply without `hostname` comes from a device before 1.7.2.
`POST /isNerlnetDevice` keeps its legacy text reply `nerlnet_available#host_name#"IP"`.

**Configuration of the responder** (environment of `NerlnetRun.sh`):

| variable | default | |
|----------|---------|---|
| `NERLNET_DISCOVERY` | on | `off` (or `0`, `false`, `no`, `disabled`) disables the responder |
| `NERLNET_DISCOVERY_PORT` | 8484 | UDP port |
| `NERLNET_DISCOVERY_ALLOW` | private | `any` answers every source address |

A responder that cannot bind its port logs a warning and stays off; the device works without it.

---

## Sessions

Every deployment (`/sendJsons`) is a **session**. Ending a session tears the experiment down on the
device - entities, their HTTP listeners, the transport links, `nerlnet_data`, the native models of
the workers and the staged model files - while the Nerlnet VM and the initiator on port 8484 keep
running and wait for the next `/sendJsons`. Experiments, sweeps and repeated runs therefore no
longer need `NerlnetRun.sh daemon restart` between them.

```
no_session --/sendJsons--> deploying --ok--> deployed
     ^                         | error           | POST /session/end, POST /reset,
     +-------------------------+<----------------+ or a new /sendJsons (redeploy)
```

**Session id and name.** The id is taken from the header `x-nerl-session-id` of `/sendJsons`
(`[A-Za-z0-9._:-]`, ≤ 64 chars), else from the `"nerlnetSession": {"id": .., "name": ..}` object of
the DC file, else generated (`s-<16 hex>`). The name comes from `x-nerl-session-name` or the DC
file (printable text, cut to 96 characters). The ApiServer sends both: the main server forwards
the DC file as it received it, so every device of a cluster runs the same session id. Invalid
values are ignored.

### Endpoints (initiator, port 8484)

| request | reply |
|---------|-------|
| `GET /session` | the session object |
| `GET /status` | `{"state", "version", "session": {...}, ...discovery fields}` |
| `POST /session/end` | `200 {"result":"ended","session":{...}}` - the session was ended |
| | `200 {"result":"no_session","session":{...}}` - nothing to end (idempotent) |
| `POST /session/end?id=<id>` | as above when `<id>` is the running session (or none runs); `409 {"error":"session_mismatch","current_id":"..","requested_id":".."}` when another session runs - it is left untouched |
| | `405` for another method, `500 {"error":"session_end_failed"}` when the teardown failed |
| `POST /reset` | unchanged: tears the deployment down (ends the session with `end_reason` `reset`), replies the status JSON |

Session object:

```json
{"state":"deployed","id":"api-4f1c9a0b2d3e4f50","name":"mnist","started_at":"2026-12-23T10:00:00Z",
 "ended_at":null,
 "last":{"id":"api-77aa..","name":"mnist-lr-0.01","started_at":"..","ended_at":"..","end_reason":"session_end"}}
```

`last` is the previous session (`null` before the first one); `end_reason` is `session_end`,
`reset`, `redeploy` (new JSONs while deployed) or `deploy_failed`.

**Health and errors in `GET /status`.**

* `lastError` explains, in one line, why the last deployment failed, with the JSON path of a
  configuration mistake. For example: `dc.json: clients[0] (c1): worker "w9" is not defined in
  "workers"`, or `dc.json: devices: this device (10.0.0.7) is not listed; the devices are ...`.
* `health` is `"ok"` while the deployment runs. It becomes `"degraded"` when one of the device's
  entities stopped, and it is `null` when nothing is deployed.
* `entityFailures` lists the entities that stopped, as `[{"entity","reason","at"}]`.
* `clock` gives the device's clocks when the reply was made:
  `{"system_time_us","os_time_us","time_warp"}`. A client that records when it sent the request
  and when the reply arrived can estimate the device's clock offset, the same way NTP does.

**Failed deployments reach the ApiServer at once.** When another device fails to deploy the
session, the main server tells the ApiServer: the main server watches each device's `/status`
after sending it the JSONs. The ApiServer itself watches the `/status` of the main server's own
device. `send_jsons_to_devices()` then raises `NerlnetMainServerError` with the device and its
`lastError`, instead of waiting for the 180 s timeout.

**`/session/end` versus `/reset`.** Both share the teardown of a redeploy. `/session/end` also
purges the staged model files, takes the optional `id` guard, answers `no_session` when nothing
runs, and is what clients should use between experiments. `/reset` stays as it was (no guard,
replies the status JSON; the legacy `restart` alias maps to it).

### Python (ApiServer)

```python
api.initialization("mnist-lr-0.01", dc, conn, exp)
api.send_jsons_to_devices()          # new session: api.session_id, name = the experiment name
stats = api.run_all_experiment_phases()
api.end_session()                    # every device of the DC file; only the session this ApiServer started
# -> {"10.0.0.2": {"result": "ended", ...}, "10.0.0.3": {"result": "ended", ...}}

api.set_auto_end_session(True)       # end_session() after every completed run_all_experiment_phases()
api.device_sessions()                # {ip: {"reachable", "state", "session", "status"}}
api.end_session(session_id=None)     # end whatever session runs (e.g. one left by a crashed notebook)
api.end_session(devices=["10.0.0.9"])
```

`end_session()` results per device: `ended`, `no_session`, `mismatch` (another session runs
there; left running, logged), `unsupported` (a device before 1.7.2), `unreachable`, `error`. When
every device answered `ended`/`no_session`, `send_jsons_to_devices()` is required before the next
run. `auto_end_session` defaults to `False` (backward compatible); the ApiServer keeps it across
`reset()`. A second `initialization()` in the same process starts the new experiment at its first
phase.

The helpers are also available without an ApiServer, standard library only:
`nerl_discovery.end_session(ip, port=8484, session_id=None)` and `nerl_discovery.device_status(ip)`.

### NerlWorld bridge (src_py/nerlWorldBridge)

Bridge version 1.1.0 (protocol 1, additions only; the `ready` event lists `commands`):

| command | args | data |
|---------|------|------|
| `end_session` | `devices` (IPs) or `dc` (DC file path); default: the devices of the initialised DC file. `session_id`: `"current"` (default after `init`), `null` (any), or an id. `port` (8484) | `{"devices": {ip: {"result", "http_status", "session", "current_id", "error"}}, "ended": n, "no_session": n, "failed": [ip]}`; emits `step` `end_session` started/done/failed |
| `device_sessions` | `devices` / `dc`, `port`, `timeout_s` (5) | `{"devices": {ip: {"reachable", "state", "session"}}}` |
| `discover` | `timeout_s` (1.5), `port`, `broadcast` (true), `sweep` (null, `"auto"`, CIDR(s), false), `targets`, `max_hosts` | `{"hosts": [...]}` (host dicts above) |

`end_session` runs on the session worker (after a running command); `discover` and
`device_sessions` answer from a thread of their own, also during a run. `end_session` works
without `init` (pass `devices` or `dc`).

Run option `end_session_after_run` (in the `init` args or the `run_all` args, default false): after
the last phase completed and its results were collected, `run_all` ends the session on every
device; a failure is logged and the run stays successful.

---

## Security model

* **What is revealed.** Host name, interface IPv4 addresses, the device IP, Nerlnet version and
  release, OS/architecture/OTP, uptime, the lifecycle state, the session id/name/start time and,
  while deployed, the device name and entity names of the DC file. Never paths, user names,
  environment variables, file contents, model data or results.
* **Who gets a reply.** By default only private sources: `127.0.0.0/8`, `10.0.0.0/8`,
  `172.16.0.0/12`, `192.168.0.0/16`, `169.254.0.0/16`, `::1`, `fc00::/7`, `fe80::/10` (and their
  IPv4-mapped forms). `NERLNET_DISCOVERY_ALLOW=any` widens this (e.g. CGNAT/VPN ranges such as
  `100.64.0.0/10`); prefer `--sweep`/unicast over widening.
* **Abuse limits.** Requests > 128 bytes or malformed are dropped silently; at most 5 replies per
  source address per second and 200 in total; replies ≤ 1200 bytes (the amplification of one
  ~35-byte request is bounded, and only towards private addresses).
* **Turning it off.** `NERLNET_DISCOVERY=off ./NerlnetRun.sh ...` - the HTTP `/status` stays (it is
  part of the initiator), discovery then works only through `nerlnet discover --sweep`.
* **Sessions.** `/session/end` has the same exposure as `/reset` and `/sendJsons` on port 8484:
  without the settings below, whoever can reach port 8484 can control the device. The `id` guard
  prevents ending someone else's newer session by mistake; it is not an authentication mechanism.

## Securing a Nerlnet cluster on a shared LAN

By default a Nerlnet device trusts its network, which is fine on a private lab network. On a
shared network (a university or office LAN, Wi-Fi), turn on these two settings on every device.
Both are off unless set, so existing setups keep working.

**1. A shared token.** Choose one secret for the cluster and give it to every device and to the
machine that runs the ApiServer:

```bash
openssl rand -hex 24 > ~/.nerlnet-token && chmod 600 ~/.nerlnet-token
export NERLNET_TOKEN_FILE=~/.nerlnet-token        # or: export NERLNET_TOKEN=<the secret>
./NerlnetRun.sh daemon start                       # the device now asks for the token
```

The device then refuses the requests that change it unless they carry the header
`x-nerl-token: <secret>`. A request without the token, or with a wrong one, gets
`401 {"error":"token_required"}`. These are `POST /sendJsons`, `POST /reset`, `POST /session/end`
and the main server's `/restart`. Read-only requests stay open: `GET /status`, `GET /session`,
discovery and `/isNerlnetDevice`. The main server passes the token on to the other devices when it
deploys or restarts them. The Python ApiServer (and the NerlWorld bridge that uses it) sends the
token when `NERLNET_TOKEN` is set in its environment.

**2. An allow-list of senders.** `NERLNET_CONTROL_ALLOW` limits who may send those requests:
`any` (the default), `private` (the private ranges listed above) or a comma-separated list of IPv4
addresses and CIDRs, for example `NERLNET_CONTROL_ALLOW=10.0.0.0/24,192.168.1.7`. Any other sender
gets `403 {"error":"source_not_allowed"}`.

**3. Limit who may post to the ApiServer (optional).** The ApiServer's receiver accepts results
and acks from any host by default, so another host on the network could post `main_server_error`
(which fails the current run) or `/terminate`. Set `NERLNET_RECEIVER_ALLOWED_HOSTS` on the machine
that runs the ApiServer (before starting Jupyter or NerlWorld) to a comma-separated list of
`devices` (the device IPs of the current dc file), IP addresses and networks, for example
`NERLNET_RECEIVER_ALLOWED_HOSTS=devices` or `10.0.4.0/24,192.168.1.20`. Loopback is always
allowed; other hosts get `403`. Do not use `devices` when the main server reaches the ApiServer
through NAT or a container bridge: its posts then come from another address and a refused message
is not retried, so list that address or network instead. An invalid list refuses every request
and logs an error.

**Autostart.** `./NerlnetRun.sh daemon enable` writes `NERLNET_TOKEN_FILE`,
`NERLNET_CONTROL_ALLOW` (and `NERLNET_LOG_LEVEL`) into the launchd or systemd unit when they are
set. The secret itself never goes into the unit file: a `NERLNET_TOKEN` given without a file is
stored in `$NERLNET_STATE_DIR/token` (mode 600), and the unit points to that file.

**What is not covered.** The entities' own ports (the data plane: batches, results, statistics)
are not authenticated; checking a token on every batch would cost too much. This includes the
main server's port: only its `/restart`, `/saveModels` and `/loadModels` need the token, while the
phase and data requests of the ApiServer (`/clientsPhaseUpdate`, `/startCasting`, `/updateCSV`,
statistics) are accepted like the sources' and clients' own routes, which take the same requests.
Request bodies on these ports are not size limited either (model weights pass through routers). Keep the entity ports
and 8484 inside the cluster network (see the firewall notes below). A configured token file that
cannot be read, is empty or has a blank first line (or a secret longer than 4096 bytes) makes the
device refuse every control request instead of silently accepting them. The secret is compared as
bytes, blanks around it removed; a token file that other users can read is reported in the log.

**Built-in limits that are always on.** The DC and conn files are checked before they are parsed:
at most 16384 distinct names and values per deployment (`NERLNET_DC_MAX_NAMES`), and a deployment
that would fill the node's atom table is refused with "restart this node" instead of crashing the
VM. In `/sendJsons`, a form field may be at most 64 KiB and the dc/conn JSONs at most 16 MiB each.
Model files may be at most 8 GiB (`NERLNET_UPLOAD_MAX_FILE_MB`), one request may hold at most 256
parts (`NERLNET_UPLOAD_MAX_PARTS`) and 16 GiB in all (`NERLNET_UPLOAD_MAX_TOTAL_MB`). Anything larger
gets `413`. An upload is received into a private staging directory and replaces the files of the
running session only once it is complete, so a rejected upload changes nothing on the device. A
device receives one upload at a time: a second `/sendJsons` while one is being received gets
`409 {"error":"upload_in_progress"}`. Failure reasons in `GET /status` (`lastError`,
`entityFailures`) never show local paths.

## Firewall notes

Discovery needs **UDP 8484 inbound** on the devices (and the replies back to the client's
ephemeral port, which stateful firewalls allow). The TCP sweep and everything else need
**TCP 8484**.

* **macOS** (Application Firewall, System Settings → Network → Firewall): allow incoming
  connections for `beam.smp` of the Nerlnet release (the first start may ask). With "Block all
  incoming connections" or stealth mode on, broadcasts get no reply - use `--sweep`.
* **Linux, ufw:** `ufw allow from 192.168.1.0/24 to any port 8484 proto udp` (and `proto tcp`).
* **Linux, firewalld:** `firewall-cmd --add-port=8484/udp --add-port=8484/tcp` (`--permanent` to keep).
* **Linux, nftables/iptables:** accept `udp dport 8484` and `tcp dport 8484` from the cluster subnet.
* Broadcasts do not cross routers: for devices on other subnets use `--host IP` (unicast UDP) or
  `--sweep CIDR` (TCP). Some Wi-Fi networks (guest/client isolation) drop broadcasts too.

These rules need administrator rights and are outside the per-user installation; the Nerlnet
tools never change firewall settings.

---

## In the desktop apps

Both desktop apps use the protocol above directly (no Python needed for discovery).

**NerlDesigner** (cluster architecture)

* The **Discover hosts** panel next to the LAN ping scanner sends the UDP broadcast (protocol v1)
  with the sweep fallback and lists the hosts that answer (hostname, IP, version/release, state,
  session, backends, OS/arch), with refresh and a warning for version mismatches.
* A discovered host can be added as a device of the DC (name from the hostname, `ipv4` from `ip`,
  a choice among `ips` for multi-homed hosts) or assigned to an existing device; devices whose IP
  answers are marked online, busy (a session runs) or offline.
* The host's backends (torch / onnx) are shown when assigning workers.

**NerlWorld** (running experiments)

* **Discover & map**: before a run, every DC device is mapped to a discovered host (pre-filled by
  IP, editable); the mapping changes only the run's copy of the DC (`host_map` in the workspace),
  with reachability and version checks and a warning when a device runs another session.
* Session controls per cluster: **New session** (send JSONs), **End session** (`end_session`) and
  **Reset** (`/reset`), with the session state of every device (`device_sessions`).
* Sweeps and repeated runs end the session after each run (`end_session_after_run`) instead of
  restarting the daemons; restarting the daemons stays as a recovery action.
