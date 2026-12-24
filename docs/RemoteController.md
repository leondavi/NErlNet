# Remote controller: NerlWorld here, the main server on another host

NerlWorld can run on one computer (your laptop) while the main server of the
experiment, together with its API endpoint (the Python ApiServer), runs on
another host that you reach over SSH. NerlWorld starts `nerlnet bridge` on that
host for each run, uploads the run's inputs, streams the run's events as for a
local run, and copies the results back into the workspace. Results, Compare and
Export then work as for any other run.

```
 this computer                             main server host (SSH)
 ┌───────────────────────┐   ssh -T …     ┌─────────────────────────────────────┐
 │ NerlWorld             │ ─────────────▶ │ nerlnet bridge  (bridge.py)         │
 │  prepare · stage      │  NDJSON over   │  ApiServer ── HTTP ──▶ main server  │
 │  run view · results   │  stdin/stdout  │  work dir: inputs/, results/        │
 └───────────────────────┘                └─────────────────────────────────────┘
```

Why the bridge runs on the host and is not reached through port forwarding:
the ApiServer's receiver must bind the API device's address from the DC file,
the ApiServer talks to every device directly during the run, and a tunnel
would carry the whole data stream. With the bridge on the host, only the
protocol lines (events, a few hundred bytes each) and the inputs (once,
cached by content) cross the SSH connection.

**Runs survive the connection.** On the host, each run is owned by a *run
host*, a process of its own started detached from the SSH login. When the
network drops, NerlWorld reconnects by itself and replays the events it
missed; you can also *Detach* on purpose, close NerlWorld, and *Reattach*
later (Run page, or Runs › Remote runs), from this computer or another one.
With `"detach": false` the run is attached to the connection instead and a
dropped connection cancels it, as for a local run.

## Setup

1. **Install Nerlnet 1.7.3 or newer on the host** (per user, no root):

   ```bash
   curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash
   nerlnet bridge probe --json      # prints the host facts NerlWorld checks
   ```

   Use the same minor version on both computers (the Doctor warns about a
   different patch version and fails on a different minor version).

2. **Log in with a key, without a password.** NerlWorld runs ssh with
   `BatchMode=yes`; it never asks for or stores a password.

   ```bash
   ssh-copy-id user@host            # or: ssh-add ~/.ssh/id_ed25519
   ssh user@host true               # must succeed without a prompt
   ```

3. **Place the main server on the host.** In Setup › Devices, the device that
   hosts the main server (its API endpoint moves with it) must have the host's
   IPv4 address. NerlWorld no longer requires that address to be one of this
   computer's in SSH mode; the Doctor checks it against the host's addresses.

4. **Set the connection.** Doctor › *Main server connection* › *SSH host*. An
   empty host uses the main server device's SSH host (Cluster step), else its
   IPv4; an empty user and key use that device's settings, else your ssh
   config and agent. Press *Test connection*: the *Remote controller* checks
   run (ssh client, settings, SSH port, login, Nerlnet and Python on the host,
   the work directory, the main server address, the API receiver port, and a
   bridge round trip).

5. **Run** as usual. The Run page shows *Connecting to the main server host*,
   *Uploading inputs* (with a progress bar), the run itself, and *Fetching
   results*. While the run is on the host the Run page offers **Detach**
   (let go: the run continues), **Reattach** (after a detach, or when
   reconnecting gave up) and **Stop on host** (cancel the run and end its run
   host).

For one session (automation), the command line overrides the workspace:

```bash
nerlworld --controller ssh://pi@gpu-box:2222 --run --quit-when-done my_workspace
```

## What happens during a run

1. **Connect.** `ssh -T -x … -- user@host "sh -c '<script>' nerlnet-bridge"`.
   The script runs `nerlnet bridge` (the `nerlnet` on PATH, else
   `~/.local/bin/nerlnet`; or `<remote_path>/bin/nerlnet`, or
   `nerlnet_command`). The bridge announces protocol 2 and its capabilities.
2. **Hello.** NerlWorld sends its version and, when the cluster uses a token,
   the token (over stdin, never on a command line). The host answers with its
   Nerlnet and Python versions, addresses, work root and free disk space.
3. **Retention.** Old work directories and unused cached inputs are removed
   (setting `retention`; a work directory whose run host is alive is kept).
4. **Device check from the host.** The pre-flight TCP check of port 8484 runs
   on the main server host, which is where the ApiServer will connect from.
5. **Stage.** NerlWorld resolves every model file of the DC (`pt_path` of torch
   models; `onnx_path`, `onnx_fp16_path`, `onnx_training_artifacts` of ONNX
   models, including the external-data files an `.onnx` names) and the
   dataset, the same way the ApiServer does: absolute paths as written,
   relative paths against the folder of your DC file, then the checkout.
   It rewrites the configs so they point into the work directory, asks the
   host which files its cache already holds (by sha256), uploads the rest in
   chunks (256 KiB, 8 in flight; resumable; each file verified by sha256 on
   the host) and creates the run's work directory. The rewritten configs and
   `bundle.json` (every file, its sha256 and its local source) are kept in
   `<run folder>/remote/`; `<run folder>/configs/` stays as prepared.
6. **Run host.** `run_spawn` starts the run host of the work directory,
   detached from the SSH login (its own session, stdin closed, output in
   `host.log`). It takes the host lock: a second run on the same host is
   refused with *busy: run X started at T from H*. NerlWorld then shows *The
   main server host is busy* (a dialog, and the same actions on the failed
   run's card on the Run page): **Reattach to the running experiment** (when
   that run was started from this workspace), **Stop the run on the host…**
   (asks first), **Retry** and **Details** (the refusal as sent, with a link to
   Runs › Remote runs). Otherwise NerlWorld closes this first session and
   attaches to the run host (`nerlnet bridge --attach <run id>`).
7. **Run.** `init` with `base_dir` set to the work directory, then the phases,
   as for a local bridge. Every line the run host sends has a sequence number
   and is kept in `events.ndjson`.
8. **Fetch.** The result files (`results.json`, `phase*_*.csv`) are copied into
   the local run folder, each verified by sha256. If that fails, the record
   streamed during the run is written as `results.json` and the manifest notes
   it under partial results.
9. **Finish.** NerlWorld ends the run host (it frees the host lock). The
   manifest gains a `controller` section: host, user, run id, remote work
   directory, remote Nerlnet and Python, uploaded bytes and cached files.

## When the connection drops, or NerlWorld closes

* **The run goes on.** The run host never cancels the run because a client went
  away. It keeps every event in `events.ndjson` (flushed per line, synced to
  disk at phase boundaries and when the run finished).
* **Reconnect.** When the connection drops (ssh keepalives notice a dead link
  in about a minute; a closed connection at once) the Run page shows
  *Connection lost – reconnecting* and NerlWorld tries again after 2, 4, 8 …
  60 s, for 30 minutes. It attaches *from the last event it has*: the host
  replays what was missed, then the live stream continues. Commands that did
  not reach the host are resent with their ids; the host ignores an id it has
  already handled, so nothing runs twice. If the run finished meanwhile, the
  results are fetched as usual.
* **Detach / NerlWorld closed.** The run folder keeps `remote.json` (run id,
  host, work directory, last event). After NerlWorld restarts, a notice points
  to *Runs › Remote runs*: *Check the host* lists the host's runs; *Reattach*
  replays the run's state (every event except all but the last 2000 log lines)
  and follows it to the end; *Fetch results* copies the results of a finished
  run, also of a run started from another computer (its configs come along
  into a new run folder); *Stop on host* ends a run.
* **The run host ended** (stopped, crashed, host restarted): attaching replays
  its log, reports it, and the results it wrote are still fetched.
* A run host whose run finished (or never started) ends by itself after
  `idle_exit_min` minutes without NerlWorld attached.
* **Stop on host** (or Cancel) asks the run host to cancel the run; if the run
  does not stop in time, or nothing is attached, NerlWorld runs `nerlnet bridge
  kill <run id>` on the host. Killing the local ssh alone would not stop it.

## On the host

Everything lives below the private runtime directory of the host
(`$NERLNET_RUNTIME_DIR`, else `~/.cache/nerlnet/run` on Linux and
`~/Library/Caches/nerlnet/run` on macOS; every directory mode 0700):

```
nerlworld/
├── cache/sha256/<aa>/<sha256>      uploaded inputs, by content (mode 0600)
├── cache/tmp/<sha256>.part         an upload in progress (resumed by the next run)
└── runs/<run id>/                  one run's work directory
    ├── dc.json conn.json exp.json  the configs as sent (paths into inputs/)
    ├── inputs/data/<file>.csv
    ├── inputs/models/<id>/<file>   model files, ONNX external data, training artifacts
    ├── results/                    results.json, phase*_*.csv
    ├── events.ndjson               every line of the run host, numbered ("seq")
    ├── state.json                  run host: pid, process start time, state, last event, last command id
    ├── host.log                    the run host's own output
    ├── ctl.sock                    the run host's socket (mode 0600; below /tmp/nw-<uid>/ when this path is too long)
    └── bridge.pid, host.pid
controller.lock, controller.json    held by the running run host (one run per host)
```

Files in a work directory are hard links into the cache, so a sweep of ten
variants uploads its dataset and models once.

## Settings reference (`nerlworld.json`)

```json
"controller": {
  "mode": "ssh",
  "ssh": {
    "host": "", "port": 22, "user": "", "key": "", "jump": "",
    "remote_path": "", "nerlnet_command": "",
    "connect_timeout_s": 10, "keepalive_interval_s": 15, "keepalive_count_max": 4,
    "host_key_policy": "accept-new",
    "retention": { "keep_runs": 10, "keep_days": 14, "cache_max_gib": 10 },
    "upload": { "chunk_kib": 256, "window": 8 },
    "csv_location": "local"
  }
}
```

| Key | Meaning |
|---|---|
| `mode` | `local` (default: the main server is on this computer) or `ssh`. The section is not written while it has its defaults. |
| `host`, `port`, `user`, `key` | Where to log in. Empty host / user / key: the main server device's SSH settings (Cluster step), else its IPv4 / your ssh config. |
| `jump` | `ProxyJump`: `[user@]host[:port]`, comma separated for several hops. |
| `remote_path` | A NErlNet checkout on the host (`~/` is the home directory); empty uses the installed `nerlnet`. |
| `nerlnet_command` | An explicit `nerlnet` on the host (wins over `remote_path`). |
| `connect_timeout_s`, `keepalive_interval_s`, `keepalive_count_max` | ssh `ConnectTimeout`, `ServerAliveInterval`, `ServerAliveCountMax`: a dead connection is noticed after about a minute. |
| `host_key_policy` | `accept-new` (trust a host seen for the first time; a changed key still fails) or `strict` (only hosts already in `known_hosts`). |
| `retention` | Keep at most `keep_runs` work directories, none older than `keep_days`, and at most `cache_max_gib` of cached inputs that no kept run uses. |
| `upload` | Chunk size (KiB, 1-4096) and chunks in flight (1-64). |
| `csv_location` | `local`: upload the dataset; `remote`: the dataset is already on the host and the experiment's `csvFilePath` is used there as written (use an absolute path, `~` or `$NERLNET_DATA_DIR`). |
| `detach` | `true` (default): runs are owned by a run host and survive the connection; `false`: attached runs, cancelled when the connection drops. A Nerlnet 1.7.3 development build without run hosts is driven attached. |
| `idle_exit_min` | A run host whose run finished (or never started) ends after this many minutes without NerlWorld (default 30). |
| `multiplex` | Read but not used (one shared SSH connection for the bridge and the Doctor is not implemented). |

## Security model

* **No secrets on command lines.** The ssh command line holds only validated
  tokens (host, user, port, key path, jump host, the remote path); it is logged
  in the run console. The cluster token travels in the `hello` command over
  stdin and reaches the remote ApiServer as `NERLNET_TOKEN`.
* **Your SSH setup.** NerlWorld uses your ssh client, config, agent and
  `known_hosts`. `BatchMode=yes`: no password prompts, ever.
* **Hardened connection.** `-T` (no TTY), `-x` (no X11), `ForwardAgent=no`,
  `ClearAllForwardings=yes`, `IdentitiesOnly=yes` with an explicit key, and
  `--` before the destination. Host, user and jump host are validated (no
  whitespace, quotes or a leading `-`).
* **Host keys.** `accept-new` trusts the first key of a new host, like a first
  `ssh` in a terminal; choose `strict` to require `known_hosts`. A changed key
  always fails.
* **No new ports.** Nothing listens on either computer besides what Nerlnet
  already uses; the bridge talks over the SSH channel only. The run host
  listens on a unix socket of mode 0600 in a 0700 directory, so only your user
  on the host can attach to a run.
* **On the host.** Uploads are named by their sha256 and verified; work
  directory paths from NerlWorld must be relative without `..`; symlinks are
  never followed; only plain file names (`[A-Za-z0-9._-]`) are fetched back,
  and never over `manifest.json` or the console log of the local run folder.

## Troubleshooting

The run and the Doctor turn ssh's messages into a fix:

| Message | Fix |
|---|---|
| *refused the SSH login* | `ssh-copy-id [-p PORT] user@host`, or `ssh-add <key>` |
| *the host key changed* | If the host was reinstalled, verify the new key and run `ssh-keygen -R host`; otherwise do not connect |
| *the host key is not known* (strict) | `ssh user@host` once in a terminal to check and save it |
| *cannot resolve the host name* | Fix the host name, or use the IP address |
| *timed out* / *no route* | Check the network, VPN, the SSH port, or set a jump host |
| *refused the connection on port N* | Start the SSH server on the host or fix the port |
| *Nerlnet was not found* | Install it on the host, or set `remote_path` / `nerlnet_command` |
| *no remote-controller support* | `nerlnet upgrade` on the host (1.7.3 or newer) |
| *python3 was not found* | Install Python 3 on the host, then `nerlnet install` |
| Remote Python: *missing …* | `nerlnet jupyter --env-only` on the host (creates the Nerlnet venv) |
| *API endpoint … not an address of the host* | Set the main server device's IPv4 to the host's address (Setup › Devices) |
| *Connection lost – reconnecting* | The run goes on on the host; NerlWorld reconnects by itself (Reattach to try now) |
| *busy: run X started at T from H* (*The main server host is busy*) | Another run holds the host. Use the dialog's buttons: **Reattach to the running experiment** (a run started from this workspace), **Stop the run on the host…**, or **Retry** once it finished; from a shell, `nerlnet bridge kill X` on the host |
| *the run host … ended before the run finished* | It was stopped or crashed: see `host.log` in the run's work directory on the host |
| *the connection … closed* during an attached run (`detach: false`) | The network dropped or the bridge stopped; the run was cancelled. End the session on the devices (Cluster step) and run again |

Run `nerlnet bridge probe --json` on the host to see what NerlWorld sees.

## Notebooks and Python on the host

The Python API does not need NerlWorld. To use the notebooks with the main
server on the host, start JupyterLab there and forward its port:

```bash
ssh user@host 'nerlnet jupyter -d ~/experiments --no-browser'
ssh -N -L 8888:127.0.0.1:8888 user@host      # then open http://127.0.0.1:8888
```

(or open the folder on the host with VS Code Remote-SSH).

## Limits

* The Cluster, Machines and Monitor steps still probe the devices from this
  computer, and LAN discovery sees this computer's network.
* One run per host at a time (the host lock).
* A run reattached after NerlWorld restarted continues as a full run; a run in
  step mode cannot be paused again from the reattached session.
* Each NerlWorld session opens its own SSH connections (no ControlMaster
  sharing).
* NerlWorld still needs a local NErlNet checkout (the configs and relative model
  paths resolve there).

## Protocol

The bridge protocol is newline-delimited JSON
(`src_py/nerlWorldBridge/protocol.py`, mirrored in
`src_rs/nerl_world/src/bridge/protocol.rs`). Protocol 2 adds:

| Command | Arguments → answer |
|---|---|
| `hello` | `{client, client_version, protocol, token?}` → `{protocol, bridge_version, capabilities, nerlnet_version, release, python, python_version, venv, runtime_dir, workroot, disk_free_bytes, ips, hostname, os, arch}` |
| `preflight` | `{targets: [{name, ip, port}], timeout_ms}` → `{unreachable: ["name (ip)", …]}` (from the bridge's host) |
| `stage_query` | `{files: [{sha256, size}]}` → `{files: [{sha256, present_bytes, complete}]}` |
| `stage_put` | `{sha256, offset, data (base64), last, size}` → `{sha256, size_now, complete}`; errors `OffsetMismatch` (with `size_now`), `ChecksumMismatch` (the partial upload is deleted) |
| `workdir_create` | `{run_id, files: [{path, sha256} \| {path, text}]}` → `{workdir}` |
| `results_list` | `{run_id}` → `{files: [{name, size, sha256}]}` |
| `file_read` | `{run_id, name, offset, length ≤ 1 MiB}` → `{data (base64), size, eof}` |
| `cleanup` | `{keep_runs, keep_days, cache_max_gib, protect}` → `{removed_runs, removed_parts, removed_cache_bytes}` |
| `run_spawn` | `{run_id, ui_host, idle_exit_s}` → `{run_id, pid, socket, workdir, started_at}`; error `Busy` |
| `runs_list` | → `{runs: [{run_id, state, alive, ok, cancelled, started_at, ui_host, last_seq, exit_code, has_results}], lock}` |
| `kill_run` | `{run_id, grace_s}` → `{killed, was_running, forced}` (SIGTERM, SIGKILL after the grace; the pid is checked against its start time) |
| `detach` | `{end}`: to a run host, `end: false` closes this connection (the run goes on), `end: true` ends the run host |

`init` accepts `base_dir`: relative `dc`, `conn`, `exp`, `csv_path` and
`results_dir` resolve against it and `results_dir` defaults to
`<base_dir>/results`. `ready` lists `capabilities`; clients test those, not
version numbers. Every protocol 1 command and event is unchanged, so a local
NerlWorld 1.7.2 keeps working with a 1.7.3 bridge.

**Attaching to a run host.** `nerlnet bridge --attach RUN_ID [--from-seq N]
[--replay full|state|none]` relays stdio to the run host's socket. The first
line is `{"event":"attached","run_id","last_seq","host_state","last_cmd_id","host_alive"}`,
then the replayed lines (with `"replay": true`), then
`{"event":"replay_done","last_seq","last_cmd_id","session","inflight"}` and the
live stream. Logged lines carry `"seq"`; answers to transfer commands
(`file_read` …) are not numbered or logged. `session` (new, initializing,
initialized, running, finished) and `inflight` (session commands the host is
executing) let a NerlWorld that restarted continue the run. A newer client
replaces an older one (`{"event":"detached","reason"}`); when the run host has
ended, the relay replays its log, sends `{"event":"host_exited","code"}` and
then answers the transfer commands itself.

**Host commands** (one JSON object on stdout): `nerlnet bridge runs --json`,
`nerlnet bridge kill RUN_ID [--grace S]`, `nerlnet bridge gc [--keep-runs N]
[--keep-days D] [--cache-max-gib G]`.

`nerlnet bridge probe --json [--bind IP:PORT]` prints the host facts plus the
interpreter report, whether the work root is writable, bind checks and (Linux)
`loginctl` linger, as one JSON line.
