# Nerlnet transport benchmark

`nerl_transport_bench.escript` measures how fast Nerlnet moves messages between
entities through a router. It records the **legacy** transport (HTTP via
`nerl_tools:http_router_request/5` → `routerGenserver` → HTTP to the
destination) as a baseline. The NerlFrame transport (WP6) has to beat that
baseline by fixed thresholds. Every scenario goes through a transport adapter,
so the same scenarios run against `--transport frame` without changing
them.

Everything runs in one BEAM on localhost. The harness needs no NIFs, no
JSON experiment files and no apiServer.

```
 bench sender process(es)                 real Nerlnet router "r1"                 8 sinks (entity stand-ins)
 ------------------------    HTTP     ---------------------------------    HTTP    ---------------------------
 Send(Ctx, Dests, Action, Body) ─────▶ routingHandler (cowboy, /unicast, ─────────▶ s1 … s8 cowboy listeners
   legacy = nerl_tools:                /broadcast, /statistics)                    read full body, binary_to_term,
   http_router_request/5               └─▶ gen_server:cast ─▶ routerGenserver       report {seq, send time} to the
                                           (decode, re-encode, synchronous httpc)   collector process
```

## Running it

```bash
# 1. compile the Erlang app into a private build dir (any dir works;
#    without --rebar-base the script uses <repo>/build/rebar)
cd src_erl/NerlnetApp
REBAR_BASE_DIR=/tmp/nerl_bench_build rebar3 compile
cd ../..

# 2. full run (about 25 s on an Apple M4): JSON on stdout, table on stderr
tests/bench/nerl_transport_bench.escript --rebar-base /tmp/nerl_bench_build > /tmp/bench.json

# short CI smoke run (about 5 s, 10x fewer messages, one repeat)
tests/bench/nerl_transport_bench.escript --rebar-base /tmp/nerl_bench_build --quick

# compare with the recorded legacy baseline (prints ratios, adds "comparison" to the JSON)
tests/bench/nerl_transport_bench.escript --rebar-base /tmp/nerl_bench_build \
    --baseline tests/bench/baseline_legacy.json

# re-record the baseline (do this on an idle machine)
tests/bench/nerl_transport_bench.escript --rebar-base /tmp/nerl_bench_build \
    --note "idle, on AC power" --out tests/bench/baseline_legacy.json > /dev/null
```

If you leave out `--rebar-base`, the script uses `$REBAR_BASE_DIR`, then
`<repo>/build/rebar` (the build dir of `nerlnet build`, found from the
script's own location). It adds
`<base>/default/lib/*/ebin` (nerlnetApp, cowboy, cowlib, ranch, jsx) to the
code path.

| option | meaning |
|---|---|
| `--transport legacy\|frame` | transport adapter under test (default `legacy`) |
| `--rebar-base DIR` | rebar3 base dir that holds `default/lib/*/ebin` |
| `--quick` | short CI run: S1 2,000, S2 20, S3 60, S4 250 messages, one repeat |
| `--only S1,S3` | run some of the scenarios |
| `--repeat N` | run each scenario N times and report per-metric medians (default 3; 5 for S2 and S3; 1 with `--quick`) |
| `--schedulers N` | schedulers online (default 4, `0` = all cores) |
| `--baseline FILE` | compare with an earlier report and print ratios |
| `--gate wp6` | needs `--baseline`: exit code 1 unless the WP6 thresholds hold |
| `--out FILE` | also write the JSON to FILE |
| `--note TEXT` | free text saved in the report |
| `--flood` | turn off the in-flight window, so senders run ahead of the router (see below) |
| `--routing 0\|1` | router policy of the S5 diamond: 0 shortest path (default), 1 ECMP |
| `--verbose` | show Nerlnet log output (on stderr) |

Exit codes: `0` ok, `1` gate failed, `2` usage or setup error.

## Scenarios

| id | traffic | normal | quick | window | action (K8 class) | destinations |
|---|---|---|---|---|---|---|
| S1 | unicast, 1 KiB payload, one sender | 20,000 msgs | 2,000 | 64 | `batch` (data) | s1 |
| S2 | unicast, 4 MiB payload, one sender | 200 msgs | 20 | 8 | `batch` (data) | s1 |
| S3 | S2-style bulk load (600 × 4 MiB) plus a 64 B control message every 10 ms from a second process | 600 bulk | 60 | 8 (bulk only) | bulk `batch`, control `clientReady` (control) | bulk s1, control s2 |
| S4 | broadcast, 16 KiB payload, one router request per broadcast | 2,500 broadcasts = 20,000 deliveries | 250 | 16 broadcasts | `pass` (fl) | s1 … s8 |
| S5 | broadcast, 16 KiB payload, through a diamond of three routers x1 → {x2, x3} → s1 … s4 with nerlRouting tables (`--routing`) | 2,500 broadcasts = 10,000 deliveries | 250 | 16 broadcasts | `pass` (fl) | s1 … s4 |

**S5 (router policies).** S5 runs last, on its own topology: three real
routers (routerGenserver, listeners, link senders) and the sinks s1 … s4,
configured like a deployment (`nerlTransport:configure/1` with the tables of
`nerlRouting:compute/1`). With `--routing 0` x1 sends every broadcast to x2
(one copy); with `--routing 1` (ECMP) x1 balances the destinations over x2
and x3 (s1, s3 via x2; s2, s4 via x3), so each broadcast leaves x1 as two
copies. The report adds `routing_policy` and `x1_link_msgs_sent` (messages
x1 sent to x2 and x3) to S5; `router_reductions_per_msg` counts the three
routers and their link senders.

**In-flight window.** A bulk or flood sender keeps at most `window` messages
in flight (sent but not yet delivered to every destination). It checks every
`window/4` messages, so at most 1.25 × window are in flight. This keeps
the router saturated but bounds its queue. The run then measures sustainable
capacity, and its latencies mean something.

Without the window (`--flood`), the legacy router accepts messages much faster
than it forwards them, because its handler replies `200` right after the cast.
The `routerGenserver` mailbox grows with the run length: in S4 it reached
about 2,200 messages, with p50 latency around 0.9 s and peak memory growing to
match. Flood mode shows that missing back-pressure, but its throughput was
bimodal from run to run (S4 measured both about 1,200 and about 10,500 msgs/s
in the same session), so it is not used for the baseline.

The action names are chosen so that a transport that prioritises by class
(K8 `class_of/1`) sees control traffic in S3 as control, and the data traffic
as data or fl. The legacy transport ignores the action name. S3 sends 3× the S2
message count so the control stream has enough samples (about 150) for a
meaningful p99.

Each message body is `{nerlBench, Tag, Seq, SendTimeUs, Payload}`. The sink
decodes it and reports the monotonic receive time. Sender and sinks share one
BEAM clock, so end-to-end latency is exact. For the S3 control stream the body
carries the *scheduled* send time. If the sender itself is held up, that delay
counts as latency, so the numbers are free of coordinated omission.

Before the scenarios run, a warm-up (300 small, 3 bulk, 20 broadcast messages,
not reported) loads code and opens the httpc and cowboy connections. Before
each scenario, every process is garbage collected.

## Metrics (per scenario, in the JSON `scenarios.<id>` object)

| key | meaning |
|---|---|
| `msgs_per_s` | deliveries per second: delivered messages ÷ (last delivery − first send) |
| `mb_per_s` | payload MiB delivered per second (1 MB = 2^20 bytes; payload only, no framing) |
| `lat_p50_ms`, `lat_p99_ms`, `lat_max_ms` | end-to-end latency per delivery, from sender to decoded at the sink |
| `max_delivery_gap_ms` | longest pause between two consecutive deliveries (shows stalls) |
| `send_call_p50_ms`, `send_call_p99_ms`, `send_call_max_ms`, `send_call_total_s` | how long the sender is blocked in `Send/4` |
| `send_phase_s`, `window` | time until the last send returned; the in-flight window used |
| `router_reductions_per_msg` | reductions of the adapter's `router_pids` (legacy: the routerGenserver) ÷ messages the router received |
| `vm_reductions_per_delivery` | reductions of the whole VM (sender, router handlers, httpc, sinks) ÷ deliveries |
| `peak_mem_mb`, `peak_mem_delta_mb`, `peak_binary_mb` | peak `erlang:memory(total)` (absolute and above the pre-scenario level) and peak binary memory, sampled every 5 ms |
| `router_peak_queue_len`, `router_peak_proc_mem_mb` | peak mailbox length and memory of the router processes |
| `ctrl_*` (S3 only) | control messages sent and received, and control latency p50, p99 and max |
| `deliveries_via_legacy`, `deliveries_via_frame` | which sink route delivered each message (guards the frame adapter) |
| `runs_msgs_per_s`, `runs_spread_pct` | throughput of every repeat, and (max − min) ÷ median |
| `incomplete` | true if any repeat lost a message, timed out or had a send error. The script then exits with code 1 |

The report also holds the machine (`otp_release`, `cpu`, cores, memory, load
average at start and end), the code (`git_commit`, whether `src_erl` is dirty,
and the `module_info(md5)` of `routerGenserver`, `routingHandler`, `nerl_tools`
and cowboy), and the scenario definitions. A baseline therefore records
exactly which router build it measured.

## Reproducibility

* **Fixed scheduler budget.** By default the run uses 4 schedulers online
  (`--schedulers`). On a 10-core Apple M4 with background load, using all
  schedulers made S1 swing between 5,500 and 10,400 msgs/s from run to run.
  With 4 schedulers the spread is under 3%. Four schedulers is also a typical
  edge-device budget.
* **Repeats and medians.** Each metric is the median of its repeats. The
  per-run throughput is kept, so noise shows up in the report.
* **Load warning.** If the 1-minute load average is above half the logical CPUs,
  the script warns, and the load is saved in the report. Record baselines only
  on an idle machine.
* **Stability (measured).** On the baseline machine, at a load average of
  3.4 to 5.4, two full runs right after recording were compared with
  `--baseline`:
  * throughput (`msgs_per_s`, `mb_per_s`) was within 12% in every scenario;
  * `router_reductions_per_msg` and `vm_reductions_per_delivery` were within
    1.5%;
  * S3 `ctrl_p99_ms` was within 6%;
  * peak memory was within 8%.

  The S1 latencies are the exception: p50 and p99 differed by up to 1.9×,
  because they depend on how much of the 64-message window is queued in the
  router. Treat S1 latency as indicative. Under heavy load (load average
  above 10, for example parallel compiler jobs), throughput dropped by 20 to
  40%, and single runs dropped further.

## Legacy baseline (tests/bench/baseline_legacy.json)

Apple M4 (4 performance + 6 efficiency cores), 24 GB, macOS 27.2.1, OTP 28,
4 schedulers online, normal mode, commit `328d9d3a` with uncommitted
`src_erl` changes (see `module_md5` in the file):

| scenario | msgs/s | MB/s | p50 ms | p99 ms | router red/msg | VM red/delivery | router queue max |
|---|---|---|---|---|---|---|---|
| S1 1 KiB unicast | 12,190 | 11.9 | 1.9 | 3.3 | 1,048 | 9,787 | 43 |
| S2 4 MiB unicast | 431 | 1,726 | 5.7 | 9.0 | 132,103 | 319,113 | 2 |
| S3 bulk + control | 421 | 1,684 | 17.4 | 22.1 | 106,936 | 321,340 | 10 |
| S3 control stream | 143 sent | | 16.4 | 21.3 | | | |
| S4 broadcast ×8 | 11,326 | 177 | 11.5 | 18.4 | 8,120 (per broadcast) | 5,940 | 19 |

With the in-flight window, the legacy control p99 in S3 (about 21 ms) is
already under the 50 ms WP6 threshold. So the S3 gate check does not tell
legacy and frame apart. Consider a relative threshold, for example
`ctrl_p99_ms` ≤ 0.5 × legacy, or a check under `--flood`.

## Interpreting results

* Primary metrics: S1 `msgs_per_s` (per-message overhead), S2 `mb_per_s`
  (bulk efficiency), `router_reductions_per_msg` (router CPU per message),
  S3 `ctrl_p99_ms` (head-of-line blocking of control traffic behind bulk data),
  S4 `msgs_per_s` (broadcast fan-out cost), and `router_peak_queue_len` /
  `peak_mem_delta_mb` (no back-pressure means unbounded queues).
* With the legacy router, the router's cowboy handler replies `200` as soon as
  it has *cast* the message to `routerGenserver`. A sender is only slowed
  down by the HTTP round trip to the router, not by the router's own
  forwarding. When forwarding is slower than intake, the gen_server mailbox
  grows without bound. Run `--flood` to see this. In S4 the gen_server sends
  each broadcast as 8 synchronous HTTP requests, one after another.
* `routerGenserver` is one process. Every forwarded message is decoded,
  re-encoded (`term_to_binary`) and sent with a synchronous `httpc:request`
  inside it. It also calls `httpc:set_options` on every request. So
  forwarding is serialised, and a 64 B control message waits behind 4 MiB
  bulk messages (S3).
* `router_reductions_per_msg` counts only the processes the adapter lists in
  `router_pids`. Work that runs in short-lived cowboy and httpc processes
  shows up in `vm_reductions_per_delivery`. If a new transport moves work out
  of the gen_server into link-sender processes, it must list those processes
  in `router_pids`, or the comparison is unfair.
* `--baseline FILE` prints `current / baseline` for each metric and a verdict.
  The verdict is "better" or "worse" depending on whether higher or lower is
  better for that metric, and "same" within ±5%. Only compare runs made in
  the same mode on the same machine. The script warns when the modes differ.

### WP6 gate (`--gate wp6`)

Thresholds from the transport redesign plan (with the lead's decisions),
checked against the baseline:

| check | threshold |
|---|---|
| S1 `msgs_per_s` ratio | ≥ 3.0 |
| S2 `mb_per_s` ratio | ≥ 1.5 |
| S1 `router_reductions_per_msg` ratio | ≤ 0.30 |
| S3 `ctrl_p99_ms` ratio | ≤ 0.5, both runs made with `--flood` |
| S3 `ctrl_p99_ms` (absolute) | < 50 ms |

For acceptance, re-record the legacy baseline on the same machine right before
the frame run (same `--schedulers`, same mode, both with `--flood`). Then run
`--transport frame --flood --baseline <fresh legacy file> --gate wp6`.

## Frame transport adapter

`--transport frame` runs the WP6 transport:

* `frame_setup/1` stores the transport settings (K6, `transport.wire =
  "frame"`, defaults otherwise) in `ets nerlnet_data`, calls
  `nerlTransport:configure/1`, starts `routerGenserver` and installs
  `nerlnetDeploy:router_routes/1` (which includes the router's `/nerlFrame`
  route), exactly as a deployment does.
* `frame_send/4` calls `nerlTransport:send_via/5` (what
  `nerl_tools:http_router_request/5` does for every entity).
* `frame_sink_routes/2` puts `/nerlFrame` (handled by `nerlFrameHandler`,
  which calls this script's `dispatch/3` with `route => frame`) before the
  legacy `/:action` route; `deliveries_via_frame` must equal `deliveries`.
* `frame_router_pids/1` returns `routerGenserver`, the router's link sender
  processes (`nerlTransport:link_pids(r1)`) and the reassembler. The legacy
  adapter also counts the router's link senders when the build has the
  transport (stage A moves the HTTP requests out of `routerGenserver`).

The pre-WP6 legacy router can be measured from a build whose `nerl_tools`,
`routerGenserver` and `routingHandler` are the former versions (no
`nerlTransport` modules in the code path): the legacy adapter then uses
`[routerGenserver]` as router processes, as in `baseline_legacy.json`.

`frame/frame_hop_bench.escript` is a single-hop microbenchmark of one link
sender (no router): `--wire frame|legacy --size B --count N --chunk B
--pipelining N --window N`.

## Fidelity and limitations

* **Real code paths.** The router is the real `routerGenserver` with the real
  `routingHandler` dispatch, as `nerlnetApp_app:createRouters/2` installs it.
  It is started standalone without changing those modules. The harness builds
  a `digraph` with vertices `{Host, Port, DeviceName}` for `r1` and the sinks,
  plus edges both ways, as `jsonParser` does. It then calls
  `routerGenserver:start_link({r1, Policy, Graph})`, which builds its routing
  table with `nerl_tools:make_routing_table/4`. The router listener opens on
  port 0 first and gets its dispatch after the gen_server starts. The sender
  calls `nerl_tools:http_router_request/5` unchanged.
* **Sinks stand in for entities.** They use the default cowboy listener
  options that Nerlnet entities use. Like entity handlers, they read the body
  and `binary_to_term` it. They do no entity work: no NIF, no state machine.
* **One BEAM, loopback.** The sender and the router share the default `httpc`
  profile and one scheduler pool. That is what happens when entities live on
  the same Nerlnet device. The run includes no NIC, no real network latency
  and no cross-host serialisation. The link emulation in WP6 stage C covers
  those separately.
* **Single router hop.** Multi-router paths (`unicast` re-wrapping between
  routers) and the `apiServer` final hop (JSON, not `term_to_binary`) are not
  covered.
* **Closed-loop senders.** S1, S2 and S4 send as fast as the window allows.
  Their latencies include up to one window of router queueing and are not
  service times.
* **Shared machine.** The baseline was recorded on a developer laptop while
  other work was running. Results swing with machine load (see
  Reproducibility), so re-record before any acceptance comparison.
