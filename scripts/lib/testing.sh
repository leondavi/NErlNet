# shellcheck shell=bash
# -----------------------------------------------------------------------------
# testing.sh - helpers shared by the test scripts in tests/ (NIF unit tests and
# full-flow tests): runtime environment, Erlang test runner, test python
# selection, TorchScript models, and the managed full-flow runner.
# Sourced by the tests after scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
#
# Tests never need a system-wide link and never modify tracked files or
# config/*: generated inputs, runtime files and state live in a private
# temporary directory ($NERL_TEST_WORK) removed on exit; logs go to build/test/logs.
# -----------------------------------------------------------------------------

NERLNET_TEST_LOG_DIR="$NERLNET_REPO/build/test/logs"
NERL_TEST_WORK=""
NERL_TEST_DAEMON_PID=""

# nerl_test_init [BUILD_DIR] - export the runtime environment of this checkout
# (NERLNET_HOME/NERLNET_PATH, NERLNET_BUILD_DIR, ...) and TESTS_PATH; create the log dir.
nerl_test_init()
{
    if [ -n "${1:-}" ]; then nerl_set_build_dir "$1"; fi
    nerl_export_runtime_env
    export TESTS_PATH="$NERLNET_PATH/tests"
    NERLNET_TEST_LOG_DIR="$NERLNET_PATH/build/test/logs"
    mkdir -p "$NERLNET_TEST_LOG_DIR"
}

# nerl_test_work_dir - create (once) the private work directory of this test run
# in NERL_TEST_WORK, removed on exit unless NERLNET_TEST_KEEP_WORK=1.
# Call it directly (not in $(...)): the exit handler must be registered in this shell.
nerl_test_work_dir()
{
    if [ -z "$NERL_TEST_WORK" ]; then
        NERL_TEST_WORK="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-test.XXXXXX")" || nerl_die "cannot create a temporary directory"
        chmod 700 "$NERL_TEST_WORK"
        if [ "${NERLNET_TEST_KEEP_WORK:-0}" = 1 ]; then
            nerl_on_exit "nerl_info 'kept the test work directory $NERL_TEST_WORK (NERLNET_TEST_KEEP_WORK=1)'"
        else
            nerl_on_exit "rm -rf '$NERL_TEST_WORK'"
        fi
    fi
}

# nerl_test_temp_file FILE - delete FILE when the script exits.
nerl_test_temp_file() { nerl_on_exit "rm -f '$1'"; }

# Default virtualenv of the tests: NERLNET_TEST_VENV_PATH, else <repo>/build/test/venv.
nerl_test_venv() { printf '%s\n' "${NERLNET_TEST_VENV_PATH:-$NERLNET_REPO/build/test/venv}"; }

# Python used to generate TorchScript models: NERLNET_TEST_PYTHON, the tests
# venv, the Nerlnet venv (installer precedence), then python3.
nerl_test_python()
{
    local v
    if [ -n "${NERLNET_TEST_PYTHON:-}" ]; then echo "$NERLNET_TEST_PYTHON"; return; fi
    v="$(nerl_test_venv)"
    if [ -x "$v/bin/python" ]; then echo "$v/bin/python"; return; fi
    if v="$(nerl_pyenv_find_venv 2>/dev/null)"; then echo "$v/bin/python"; return; fi
    nerl_find_python || echo python3
}

# nerl_test_generate_torch_model PY OUTPUT [generator args...]
nerl_test_generate_torch_model()
{
    local py="$1" out="$2"; shift 2
    local gen="$NERLNET_REPO/tests/scripts/generate_torch_test_model.py"
    [ -f "$gen" ] || nerl_die "model generator not found: $gen"
    "$py" -c 'import torch' >/dev/null 2>&1 || nerl_die "torch is not importable by $py" \
        "Run: source tests/set_env.sh --torch   (or set NERLNET_TEST_PYTHON to a python with torch)"
    nerl_info "Generating TorchScript model $(basename "$out")"
    mkdir -p "$(dirname "$out")"
    # Use the wheel's own libtorch, not the one from build/torch_env.sh.
    env LD_LIBRARY_PATH= DYLD_FALLBACK_LIBRARY_PATH= "$py" "$gen" --output "$out" "$@" || \
        nerl_die "failed to generate TorchScript model $out"
}

# nerl_test_run_erl DIR LOG EVAL - run an Erlang test expression in DIR,
# streaming the output to the terminal and to LOG. Returns erl's status.
nerl_test_run_erl()
{
    local dir="$1" log="$2" eval_expr="$3" rc=0
    nerl_info "Running: erl -eval \"$eval_expr\""
    nerl_note "log: $log"
    ( cd "$dir" && erl -noshell -eval "$eval_expr" -s init stop ) 2>&1 | tee "$log" || rc=${PIPESTATUS[0]}
    # A crashed eval prints "init terminating in do_boot" but may still exit 0 on old OTPs.
    if [ "$rc" -eq 0 ] && grep -q "init terminating in do_boot\|{\"init terminating" "$log"; then rc=1; fi
    return "$rc"
}

# Print a pass/fail line and exit with STATUS.
nerl_test_finish()
{
    local status="$1" name="$2"
    if [ "$status" -eq 0 ]; then nerl_ok "${C_BOLD}$name passed${C_RESET} ($(nerl_fmt_duration $((SECONDS - NERLNET_SCRIPT_START))))"
    else nerl_error "$name failed (status $status)"; fi
    exit "$status"
}

# Raspberry Pi OS (32-bit) needs libatomic preloaded for the NIFs.
nerl_test_raspi_preload()
{
    if nerl_is_raspi && [ -f /usr/lib/arm-linux-gnueabihf/libatomic.so.1.2.0 ]; then
        export LD_PRELOAD=/usr/lib/arm-linux-gnueabihf/libatomic.so.1.2.0
    fi
}

# ----------------------------------------------------------------------------
# Full-flow tests (NerlnetApp + apiServer experiment on this machine)
# ----------------------------------------------------------------------------
# Options read by nerl_test_full_flow (set by the full-flow scripts):
#   NERL_TEST_REGEN_MODEL=1        regenerate the TorchScript model into the work dir
#   NERL_TEST_RECORD_BASELINE=1    record a new baseline (NERLNET_TEST_RECORD_BASELINE)
#   NERL_TEST_RECORD_RUNS=N        experiment runs to aggregate when recording (default 5)
#   NERL_TEST_RECORD_DIR=DIR       where to record (default build/test/baseline/<name>, recreated;
#                                  an explicit DIR accumulates runs)
# Environment: NERLNET_DEVICE_IP (default 127.0.0.1), NERLNET_MANUAL_START=1,
#   NERLNET_TEST_REBAR_BASE_DIR (default build/test/rebar), NERLNET_TEST_VENV_PATH,
#   NERLNET_RUNNING_TIMEOUT_SEC, NERLNET_TEST_KEEP_WORK=1.

# nerl_test_prepare_dc NOIP OUT IP MODELS_DIR - write the DC with the device IP
# and every relative "pt_path" made absolute (MODELS_DIR replaces the tracked
# tests/.../models directory when given).
nerl_test_prepare_dc()
{
    local noip="$1" out="$2" ip="$3" models="${4:-}" py
    py="$(nerl_find_python)" || nerl_die "python3 is needed to prepare the test DC"
    "$py" -I - "$noip" "$out" "$ip" "$NERLNET_REPO" "$models" <<'PY' || nerl_die "could not prepare the DC from $noip"
import json, os, sys
src, out, ip, repo, models = sys.argv[1:6]
with open(src) as f:
    dc = json.load(f, object_pairs_hook=lambda kv: __import__("collections").OrderedDict(kv))

def walk(node):
    if isinstance(node, dict):
        for k, v in list(node.items()):
            if isinstance(v, str) and v == "x.x.x.x":
                node[k] = ip
            elif k == "pt_path" and isinstance(v, str) and v and not os.path.isabs(v):
                path = os.path.join(repo, v)
                if models:
                    path = os.path.join(models, os.path.basename(v))
                node[k] = path
            else:
                walk(v)
    elif isinstance(node, list):
        for i, v in enumerate(node):
            if isinstance(v, str) and v == "x.x.x.x":
                node[i] = ip
            else:
                walk(v)

walk(dc)
with open(out, "w") as f:
    json.dump(dc, f, indent=4)
    f.write("\n")
PY
}

# Stop the daemon this test started (by PID only - never by node name).
nerl__test_stop_daemon()
{
    # same budget as './NerlnetRun.sh daemon stop': the node may take INITIATOR_SHUTDOWN_MS (30 s) to
    # tear a deployment down, so a shorter wait would kill a node that is still stopping cleanly
    local pid="$NERL_TEST_DAEMON_PID" i=0 limit="${NERLNET_STOP_TIMEOUT:-35}"
    [ -n "$pid" ] || return 0
    if kill -0 "$pid" 2>/dev/null; then
        nerl_info "Stopping NerlnetApp (PID $pid)"
        kill -TERM "$pid" 2>/dev/null || true
        while kill -0 "$pid" 2>/dev/null && [ "$i" -lt "$limit" ]; do sleep 1; i=$((i + 1)); done
        if kill -0 "$pid" 2>/dev/null; then
            nerl_warn "NerlnetApp (PID $pid) did not stop within ${limit}s - killing it"
            kill -KILL "$pid" 2>/dev/null || true
            sleep 1
        else
            nerl_info "NerlnetApp stopped cleanly in ${i}s"
        fi
    fi
    NERL_TEST_DAEMON_PID=""
}

# Copy the daemon log of this run to build/test/logs (read by the *Post.sh scripts).
nerl__test_save_log()
{
    local name="$1" log="$NERLNET_STATE_DIR/nerlnet.log" dest
    [ -f "$log" ] || return 0
    mkdir -p "$NERLNET_TEST_LOG_DIR"
    dest="$NERLNET_TEST_LOG_DIR/$name-$(date +%Y-%m-%d_%H_%M_%S).log"
    cp "$log" "$dest"
    # standard output of the node (native libraries, start banner): after the Erlang log
    if [ -f "$NERLNET_STATE_DIR/nerlnet.console.log" ]; then
        { printf '\n===== standard output of the node (nerlnet.console.log) =====\n'; cat "$NERLNET_STATE_DIR/nerlnet.console.log"; } >> "$dest"
    fi
    cp "$dest" "$NERLNET_TEST_LOG_DIR/$name.log"
    nerl_info "NerlnetApp log: $dest (print it with tests/$( [ "$name" = fullflow ] && echo NerlnetFullFlowTestPost.sh || echo NerlnetFullFlowTorchTestPost.sh))"
}

# nerl_test_full_flow NAME INPUT_DIR DC_NOIP CONN_JSON EXP_JSON
# Starts NerlnetApp from this checkout (daemon, private state/runtime dirs,
# device IP 127.0.0.1 unless NERLNET_DEVICE_IP is set), runs
# src_py/apiServer/experiment_flow_test.py in managed mode and stops the node by
# PID. Nothing under config/ or other tracked files is modified.
# shellcheck disable=SC2317  # set_env.sh ends in 'return || exit'; code after it is reachable
nerl_test_full_flow()
{
    local name="$1" dc_noip="$3" conn="$4" exp="$5"   # $2: input directory (informational)
    local work ip rc=0 models="" manual="${NERLNET_MANUAL_START:-}"
    local port="${NERLNET_INIT_PORT:-8484}"

    export NERLNET_RUNNING_TIMEOUT_SEC="${NERLNET_RUNNING_TIMEOUT_SEC:-30}"
    for f in "$dc_noip" "$conn" "$exp"; do [ -f "$f" ] || nerl_die "missing test input $f"; done

    nerl_step "Prepare a private test environment"
    nerl_test_work_dir
    work="$NERL_TEST_WORK"
    ip="${NERLNET_DEVICE_IP:-127.0.0.1}"
    nerl_validate_device_ip "$ip" || nerl_die "NERLNET_DEVICE_IP=$ip is not a local IPv4 address" \
        "Local addresses: $(nerl_local_ipv4s | tr '\n' ' ')"
    mkdir -p "$work/inputs" "$work/user" "$work/state"
    ( umask 077 && mkdir -p "$work/run" )
    if [ "${NERL_TEST_REGEN_MODEL:-0}" = 1 ]; then
        models="$work/models"
        nerl_test_generate_torch_model "$(nerl_test_python)" "$models/placeholder_perceptron.pt"
    fi
    nerl_test_prepare_dc "$dc_noip" "$work/inputs/$(basename "${dc_noip%.noip}")" "$ip" "$models"
    cp "$conn" "$exp" "$work/inputs/"
    NERLNET_TEST_DC="$work/inputs/$(basename "${dc_noip%.noip}")"
    NERLNET_TEST_CONN="$work/inputs/$(basename "$conn")"
    NERLNET_TEST_EXP="$work/inputs/$(basename "$exp")"
    export NERLNET_TEST_DC NERLNET_TEST_CONN NERLNET_TEST_EXP
    # The JSON-directory list (~/.nerlnet/settings.json) is private to this run.
    export NERLNET_USER_DIR="$work/user"
    printf '{"json_dirs": ["%s"]}\n' "$work/inputs" > "$NERLNET_USER_DIR/settings.json"
    export NERLNET_STATE_DIR="$work/state"
    export NERLNET_RUNTIME_DIR="$work/run"
    export REBAR_BASE_DIR="${NERLNET_TEST_REBAR_BASE_DIR:-$NERLNET_REPO/build/test/rebar}"
    export NERLNET_DAEMON_IGNORE_AUTOSTART=1
    export NERLNET_DEVICE_IP="$ip"
    nerl_kv "Work dir" "$work"
    nerl_kv "Device IP" "$ip"
    nerl_kv "Build dir" "$NERLNET_BUILD_DIR"
    nerl_kv "rebar3 dir" "$REBAR_BASE_DIR"
    nerl_step_done ok

    nerl_step "Python environment"
    # set_env.sh is written to be sourced (never exits the caller).
    local env_rc=0
    set +eu; trap - ERR
    set --   # a sourced file inherits the function's arguments otherwise
    # shellcheck source=../../tests/set_env.sh
    . "$NERLNET_REPO/tests/set_env.sh" || env_rc=$?
    set -eu; trap 'nerl__on_err $? $LINENO "$BASH_COMMAND"' ERR
    [ "$env_rc" -eq 0 ] || nerl_die "tests/set_env.sh failed (status $env_rc)"
    nerl_info "Python: $(command -v python3) ${VIRTUAL_ENV:+(venv $VIRTUAL_ENV)}"
    nerl_step_done ok

    if [ -n "$manual" ]; then
        nerl_info "Manual start mode - NerlnetApp must already be running (port $port)"
    else
        nerl_step "Start NerlnetApp"
        if nerl_port_in_use "$port"; then
            nerl_die "port $port is already in use by $(nerl_port_owner "$port" || echo 'another process')" \
                "Stop the running Nerlnet node first (./NerlnetRun.sh daemon stop), or run with --manual-start against it."
        fi
        nerl_on_exit "nerl__test_save_log '$name'"
        nerl_on_exit "nerl__test_stop_daemon"
        local start_rc=0 vflag=()
        if [ "$NERLNET_VERBOSE" = 1 ]; then vflag=(--verbose); fi
        /bin/bash "$NERLNET_REPO/NerlnetRun.sh" daemon start --build-dir "$NERLNET_BUILD_DIR" \
            --device-ip "$ip" --yes ${vflag[@]+"${vflag[@]}"} || start_rc=$?
        if [ -f "$NERLNET_STATE_DIR/nerlnet.pid" ]; then NERL_TEST_DAEMON_PID="$(cat "$NERLNET_STATE_DIR/nerlnet.pid")"; fi
        if [ "$start_rc" -ne 0 ] || [ -z "$NERL_TEST_DAEMON_PID" ] || ! nerl_port_in_use "$port"; then
            nerl_step_done failed
            nerl_die "NerlnetApp did not start (see the log above / $NERLNET_STATE_DIR/nerlnet.log)"
        fi
        nerl_step_done ok
    fi

    export NERLNET_TEST_MANAGED=1
    export NERLNET_TEST_RUN_LOG="$NERLNET_STATE_DIR/experiment_flow_test.log"
    if [ "${NERL_TEST_RECORD_BASELINE:-0}" = 1 ]; then
        # Each run is saved under <dir>/runs/<id>/; the baseline files and baseline_meta.json
        # are re-aggregated over all runs there after every run (experiment_baseline.py).
        local runs="${NERL_TEST_RECORD_RUNS:-5}" i=1 dir
        dir="${NERL_TEST_RECORD_DIR:-$NERLNET_REPO/build/test/baseline/$name}"
        if [ -z "${NERL_TEST_RECORD_DIR:-}" ] && [ -d "$dir" ]; then rm -rf "$dir"; fi   # fresh default recording
        mkdir -p "$dir"
        export NERLNET_TEST_RECORD_BASELINE="$dir"
        nerl_info "Recording a baseline: $runs run(s) -> $dir"
        while [ "$i" -le "$runs" ] && [ "$rc" -eq 0 ]; do
            nerl_step "Run experiment_flow_test.py (baseline run $i/$runs)"
            ( cd "$NERLNET_REPO" && python3 src_py/apiServer/experiment_flow_test.py ) || rc=$?
            if [ "$rc" -eq 0 ]; then nerl_step_done ok; else nerl_step_done failed; fi
            i=$((i + 1))
        done
        if [ "$rc" -eq 0 ]; then
            nerl_ok "Baseline recorded in $dir"
            nerl_hint "Review it, then copy $(basename "$TEST_BASELINE_LOSS_MIN"), $(basename "$TEST_BASELINE_MODEL_STATS") and baseline_meta.json to $TEST_BASELINE_DIR/"
        fi
    else
        nerl_step "Run experiment_flow_test.py"
        ( cd "$NERLNET_REPO" && python3 src_py/apiServer/experiment_flow_test.py ) || rc=$?
        if [ "$rc" -eq 0 ]; then nerl_step_done ok; else nerl_step_done failed; fi
    fi
    if [ -n "${VIRTUAL_ENV:-}" ] && command -v deactivate >/dev/null 2>&1; then deactivate || true; fi
    return "$rc"
}

# Common option parsing of the full-flow scripts. Returns 0 when "$1" was consumed;
# NERL_TEST_SHIFT tells the caller how many arguments it used.
# shellcheck disable=SC2034  # read by the full-flow scripts
NERL_TEST_SHIFT=1
# shellcheck disable=SC2034  # NERL_TEST_SHIFT / NERL_TEST_RECORD_* are read by the callers
nerl_test_full_flow_option()
{
    NERL_TEST_SHIFT=1
    case "$1" in
        --manual-start) export NERLNET_MANUAL_START=1 ;;
        --build-dir) nerl_need_value "$1" "$2" "${3:-}"; nerl_set_build_dir "$3"; NERL_TEST_SHIFT=2 ;;
        --build-dir=*) nerl_set_build_dir "${1#*=}" ;;
        --device-ip) nerl_need_value "$1" "$2" "${3:-}"; export NERLNET_DEVICE_IP="$3"; NERL_TEST_SHIFT=2 ;;
        --device-ip=*) export NERLNET_DEVICE_IP="${1#*=}" ;;
        --record-baseline) NERL_TEST_RECORD_BASELINE=1 ;;
        --runs) nerl_need_value "$1" "$2" "${3:-}"; NERL_TEST_RECORD_RUNS="$3"; NERL_TEST_SHIFT=2
                nerl_is_uint "$NERL_TEST_RECORD_RUNS" && [ "$NERL_TEST_RECORD_RUNS" -ge 1 ] || nerl_die "invalid --runs '$3'" ;;
        --record-dir) nerl_need_value "$1" "$2" "${3:-}"; NERL_TEST_RECORD_DIR="$(nerl_abspath "$3")"; NERL_TEST_SHIFT=2 ;;
        --keep-work) export NERLNET_TEST_KEEP_WORK=1 ;;
        *) return 1 ;;
    esac
    return 0
}

# shellcheck disable=SC2034  # printed by the full-flow scripts
NERL_TEST_FULL_FLOW_HELP="Options:
      --build-dir <dir>  Native build directory (default: \$NERLNET_BUILD_DIR or build/release)
      --device-ip <ip>   Device IP written into the DC (default: 127.0.0.1; or NERLNET_DEVICE_IP)
      --manual-start     NerlnetApp is already running (e.g. ./NerlnetRun.sh in another terminal);
                         do not start/stop it
      --record-baseline  Record a new baseline instead of comparing (NERLNET_TEST_RECORD_BASELINE):
                         runs go to build/test/baseline/<suite>/runs/, the aggregated baseline
                         files + baseline_meta.json next to them (copy them to the suite's baseline/)
      --runs <N>         Experiment runs aggregated by --record-baseline (default 5)
      --record-dir <dir> Record into <dir> instead (runs accumulate across invocations)
      --keep-work        Keep the temporary work directory (inputs, state, runtime files)
  -v, --verbose          Print executed commands
      --no-color         Disable colors
  -h, --help             Show this help

Nothing under config/ or other tracked files is modified: inputs, NerlnetApp state and
runtime files live in a temporary directory; the node log is copied to build/test/logs/.
Environment: NERLNET_TEST_VENV_PATH (default build/test/venv), NERLNET_TEST_REBAR_BASE_DIR
(default build/test/rebar), NERLNET_RUNNING_TIMEOUT_SEC (default 30)."
