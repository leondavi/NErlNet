#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetRun.sh - run NerlnetApp on this device (foreground, shell or daemon)
# and manage its lifecycle as a background service (start/stop/status/logs,
# start at boot/login with systemd or launchd).
# NerlnetInstall.sh (install, which also builds; or build) must have run first. Nothing here
# needs root: Nerlnet runs from this checkout (no system-wide link).
# Run ./NerlnetRun.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLNET RUN"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

# ----------------------------------------------------------------------------
# Paths
# ----------------------------------------------------------------------------
NERLNET_APP_DIR="$NERLNET_REPO/src_erl/NerlnetApp"
# Release start script under REBAR_BASE_DIR (resolved by nerl_release_bin after the build).
NERLNET_APP_RELEASE_BIN=""
NERLNET_INIT_PORT="${NERLNET_INIT_PORT:-8484}"
INPUT_DATA_DIR="$NERLNET_REPO/inputDataDir"
# Runtime root (private, per user) and its sub-directories: set by setup_paths.
RUNTIME_ROOT=""
TMP_DIR_RUN=""
REMOTE_JSONS_DIR=""
TORCH_MODELS_DIR=""
START_LOG_DIR=""

# Daemon state (per user, survives reboots for the log).
NERLNET_STATE_DIR="$(nerl_state_dir)"
DAEMON_PID_FILE="$NERLNET_STATE_DIR/nerlnet.pid"
# The Erlang log goes to DAEMON_LOG_FILE (NERLNET_LOG_FILE: rotated by the node at
# NERLNET_LOG_MAX_MB, NERLNET_LOG_FILES older files kept); standard output and error
# (start banner, native libraries, a VM that fails to boot) go to the console log.
DAEMON_LOG_FILE="$NERLNET_STATE_DIR/nerlnet.log"
DAEMON_CONSOLE_FILE="$NERLNET_STATE_DIR/nerlnet.console.log"
DAEMON_CONSOLE_MAX_BYTES=$(( ${NERLNET_LOG_MAX_MB:-10} * 1024 * 1024 ))
DAEMON_TOKEN_FILE="$NERLNET_STATE_DIR/token"
DAEMON_TIMEOUT="${NERLNET_DAEMON_TIMEOUT:-90}"
# The node may take up to 30 s to tear a deployment down on SIGTERM
# (INITIATOR_SHUTDOWN_MS in nerlnetApp.hrl): wait longer than that before SIGKILL.
STOP_TIMEOUT="${NERLNET_STOP_TIMEOUT:-35}"

# Autostart units.
SERVICE_NAME="nerlnet"
LAUNCHD_LABEL="org.nerlnet.nerlnet"
LAUNCHD_PLIST="${HOME:-/tmp}/Library/LaunchAgents/$LAUNCHD_LABEL.plist"
SYSTEMD_USER_UNIT="${XDG_CONFIG_HOME:-${HOME:-/tmp}/.config}/systemd/user/$SERVICE_NAME.service"
SYSTEMD_SYSTEM_UNIT="/etc/systemd/system/$SERVICE_NAME.service"

# ----------------------------------------------------------------------------
# Options
# ----------------------------------------------------------------------------
RunMode="shell"
DaemonAction=""
OptClear=0
OptBeamKill=0
OptBuild=0
OptReleaseBuild=1
OptFollow=0
OptLines=100
OptSystem=0
OptNow=0
OptBuildDir=""
OptDeviceIp=""

usage()
{
    cat <<EOF
${C_BOLD}NerlnetRun.sh${C_RESET} - run NerlnetApp on this device and manage it as a service.

${C_BOLD}Usage:${C_RESET}
  ./NerlnetRun.sh [MODE] [options]
  ./NerlnetRun.sh daemon <start|stop|restart|status|logs|enable|disable> [options]

Run modes (foreground unless noted):
  shell                  Interactive rebar3 shell (default)
  release                Build the release and run it in the foreground (used by systemd/launchd)
  release-bg             Same as 'daemon start' (kept for compatibility)
  stop                   Same as 'daemon stop'
  status                 Same as 'daemon status'
  The mode can also be given as -r/--run-mode <mode>.

Daemon (background service) actions:
  daemon start           Start Nerlnet detached; waits until port $NERLNET_INIT_PORT listens
  daemon stop            Graceful stop (SIGTERM, SIGKILL after ${STOP_TIMEOUT}s); removes stale PID files
  daemon restart         stop + start
  daemon status          Running/stopped, PID, uptime, listening ports, log, autostart state
  daemon logs [-f] [-n N]   Show the last N log lines (default $OptLines); -f follows
                         (standard output of the node: $DAEMON_CONSOLE_FILE)
  daemon enable [--now]  Start Nerlnet at login/boot: launchd LaunchAgent on macOS,
                         systemd user unit on Linux (--system: system unit; prints the root
                         commands to run unless already root)
  daemon disable         Remove the autostart unit (and stop it)

Options:
  -c, --clear            Remove the rebar3 artefacts (\$REBAR_BASE_DIR, default build/rebar) before running
  -k, --beam-kill        Kill this user's running beam.smp processes before starting
  -b, --build            Run 'nerlnet build' (last backend choice) before starting
      --no-release-build Reuse the existing Erlang release instead of running 'rebar3 release'
  -f, --follow           daemon logs: follow the log
  -n, --lines <N>        daemon logs: number of lines (default $OptLines; -n alone = --dry-run)
      --system           daemon enable/disable: system-wide systemd unit (Linux, root)
      --now              daemon enable: also start the service immediately (Linux)
      --timeout <sec>    daemon start: readiness timeout (default $DAEMON_TIMEOUT)
      --build-dir <dir>  Native build directory with the NIFs (default: \$NERLNET_BUILD_DIR or build/release)
      --device-ip <ip>   This device's IP in the distributed config (overrides the subnet match;
                         must be a local IPv4 address or 127.0.0.1). Exported as NERLNET_DEVICE_IP and
                         written into the autostart unit by 'daemon enable'.
$NERL_COMMON_FLAGS_HELP

${C_BOLD}Files:${C_RESET}
  PID file  $DAEMON_PID_FILE
  Log file  $DAEMON_LOG_FILE   (systemd-managed: journalctl --user -u $SERVICE_NAME)
  Override the directory with NERLNET_STATE_DIR.
  Runtime files (jsons, models, logs) go to the private runtime root (NERLNET_RUNTIME_DIR).

${C_BOLD}Environment exported to Nerlnet:${C_RESET} NERLNET_HOME, NERLNET_PATH (this checkout),
  NERLNET_BUILD_DIR, REBAR_BASE_DIR (default build/rebar), NERLNET_STATE_DIR, NERLNET_RUNTIME_DIR,
  NERLNET_DEVICE_IP (with --device-ip). NERLNET_DAEMON_IGNORE_AUTOSTART=1 makes 'daemon' ignore
  launchd/systemd units (tests).

${C_BOLD}Examples:${C_RESET}
  ./NerlnetRun.sh                       # rebar3 shell (development)
  ./NerlnetRun.sh release               # production run in the foreground
  ./NerlnetRun.sh daemon start          # run in the background
  ./NerlnetRun.sh daemon logs -f        # follow its log
  ./NerlnetRun.sh daemon status
  ./NerlnetRun.sh daemon enable         # start automatically at login/boot
  ./NerlnetRun.sh daemon start --device-ip 127.0.0.1   # single machine, no subnet edit
  ./NerlnetRun.sh -k --clear release    # kill stale VMs, clean rebar3 build, run
EOF
}

parse_args()
{
    local positional_done=0
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            -r|--run-mode) nerl_need_value "$1" $# "${2:-}"; RunMode="$2"; shift ;;
            --run-mode=*) RunMode="${1#*=}" ;;
            -c|--clear) OptClear=1 ;;
            --no-clear) OptClear=0 ;;
            -k|--beam-kill) OptBeamKill=1 ;;
            --no-beam-kill) OptBeamKill=0 ;;
            -b|--build) OptBuild=1 ;;
            --no-release-build) OptReleaseBuild=0 ;;
            -f|--follow) OptFollow=1 ;;
            -n|--lines)
                # -n is --dry-run elsewhere; here it takes a number when one follows.
                if [ -n "${2:-}" ] && nerl_is_uint "$2"; then OptLines="$2"; shift
                else NERLNET_DRY_RUN=1; fi ;;
            --lines=*) OptLines="${1#*=}" ;;
            --system) OptSystem=1 ;;
            --now) OptNow=1 ;;
            --timeout) nerl_need_value "$1" $# "${2:-}"; DAEMON_TIMEOUT="$2"; shift ;;
            --build-dir) nerl_need_value "$1" $# "${2:-}"; OptBuildDir="$2"; shift ;;
            --build-dir=*) OptBuildDir="${1#*=}"; [ -n "$OptBuildDir" ] || nerl_need_value --build-dir 1 "" ;;
            --device-ip) nerl_need_value "$1" $# "${2:-}"; OptDeviceIp="$2"; shift ;;
            --device-ip=*) OptDeviceIp="${1#*=}"; [ -n "$OptDeviceIp" ] || nerl_need_value --device-ip 1 "" ;;
            -*) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
            *)
                if [ "$RunMode" = daemon ] && [ -z "$DaemonAction" ]; then
                    DaemonAction="$1"
                elif [ "$positional_done" = 0 ]; then
                    RunMode="$1"; positional_done=1
                else
                    nerl_unknown_arg "$1"
                fi ;;
        esac
        shift
    done
    # Legacy aliases map onto the daemon actions.
    case "$RunMode" in
        release-bg) RunMode=daemon; DaemonAction=start ;;
        stop|status|restart|logs) DaemonAction="$RunMode"; RunMode=daemon ;;
        shell|release|daemon) ;;
        *) nerl_die "unknown run mode '$RunMode'" "Use shell, release, release-bg, stop, status or 'daemon <action>'" ;;
    esac
    if [ "$RunMode" = daemon ]; then
        case "$DaemonAction" in
            start|stop|restart|status|logs|enable|disable) ;;
            "") nerl_die "missing daemon action" "Use: ./NerlnetRun.sh daemon start|stop|restart|status|logs|enable|disable" ;;
            *) nerl_die "unknown daemon action '$DaemonAction'" "Use: start, stop, restart, status, logs, enable or disable" ;;
        esac
    fi
    nerl_is_uint "$OptLines" || nerl_die "invalid --lines value '$OptLines'"
    nerl_is_uint "$DAEMON_TIMEOUT" || nerl_die "invalid --timeout value '$DAEMON_TIMEOUT'"
    if [ -n "$OptDeviceIp" ]; then
        local vrc=0
        nerl_validate_device_ip "$OptDeviceIp" || vrc=$?
        case "$vrc" in
            0) ;;
            1) nerl_die "invalid --device-ip '$OptDeviceIp': not an IPv4 address (expected e.g. 192.168.1.10 or 127.0.0.1)" ;;
            *) nerl_die "--device-ip $OptDeviceIp is not an address of this machine" \
                   "Local IPv4 addresses: $(nerl_local_ipv4s | tr '\n' ' ')" ;;
        esac
    fi
    if [ -n "$OptBuildDir" ] && [ ! -d "$OptBuildDir" ] && [ "$NERLNET_DRY_RUN" != 1 ]; then
        nerl_die "--build-dir '$OptBuildDir' does not exist" "Build first: nerlnet build (or pass the CMake build directory)"
    fi
}

# Export the runtime environment and compute the runtime paths.
setup_paths()
{
    if [ -n "$OptBuildDir" ]; then nerl_set_build_dir "$OptBuildDir"; fi
    nerl_export_runtime_env
    if [ -n "$OptDeviceIp" ]; then
        NERLNET_DEVICE_IP="$OptDeviceIp"
        export NERLNET_DEVICE_IP
    fi
    # rebar3 bootstrapped by the installer lives in P/bin.
    if ! nerl_have rebar3 && [ -x "$(nerl_prefix)/bin/rebar3" ]; then
        PATH="$(nerl_prefix)/bin:$PATH"; export PATH
    fi
    RUNTIME_ROOT="$NERLNET_RUNTIME_DIR"
    TMP_DIR_RUN="$RUNTIME_ROOT/run"
    REMOTE_JSONS_DIR="$RUNTIME_ROOT/jsons"
    TORCH_MODELS_DIR="$RUNTIME_ROOT/torch/models/pt"
    START_LOG_DIR="$RUNTIME_ROOT/logs/start"
    NERLNET_APP_RELEASE_BIN="$(nerl_release_bin)"
}

# One line about the device IP the node will use.
report_device_ip()
{
    if [ -n "$OptDeviceIp" ]; then
        nerl_info "Device IP: $OptDeviceIp (override)"
    elif [ -n "${NERLNET_DEVICE_IP:-}" ]; then
        nerl_info "Device IP: $NERLNET_DEVICE_IP (from NERLNET_DEVICE_IP)"
        if ! nerl_validate_device_ip "$NERLNET_DEVICE_IP"; then
            nerl_warn "NERLNET_DEVICE_IP=$NERLNET_DEVICE_IP is not a local IPv4 address - Nerlnet will refuse it"
        fi
    else
        nerl_debug "Device IP: matched against config/subnets.nerlconfig at startup (override with --device-ip)"
    fi
}

# ----------------------------------------------------------------------------
# Preparation shared by every way of starting Nerlnet
# ----------------------------------------------------------------------------
# Create DIR inside the private runtime root (every component verified: a real
# directory owned by this user, no group/other write - see nerl_ensure_private_dir)
# and empty it when CLEAR=1. rm -rf on the entries removes symlinks themselves,
# never what they point to; the directory itself is never a symlink.
runtime_dir()
{
    local d="$1" clear="${2:-0}" rel rc=0
    if type nerl_runtime_dir_ensure >/dev/null 2>&1 && [ "$NERLNET_DRY_RUN" != 1 ]; then
        rel="${d#"$RUNTIME_ROOT"}"; rel="${rel#/}"
        if [ -n "$rel" ]; then nerl_runtime_dir_ensure "$rel" >/dev/null || rc=$?
        else nerl_runtime_dir_ensure >/dev/null || rc=$?; fi
    else
        nerl_ensure_private_dir "$d" "$RUNTIME_ROOT" || rc=$?
    fi
    [ "$rc" -eq 0 ] || nerl_die "refusing to use the runtime directory $d" \
        "Use a private location: export NERLNET_RUNTIME_DIR=<dir owned by you, mode 700>"
    if [ "$clear" = 1 ] && [ -d "$d" ] && [ ! -L "$d" ]; then
        nerl_run find "$d" -mindepth 1 -maxdepth 1 -exec rm -rf {} +
    fi
}

preflight()
{
    nerl_have erl || nerl_die "Erlang (erl) not found" "$(nerl_pkg_hint "erlang-nox erlang-dev" erlang)"
    nerl_have rebar3 || nerl_die "rebar3 not found in PATH" \
        "./NerlnetInstall.sh sets it up (no root), or: $(nerl_pkg_hint rebar3 rebar3)"
    if [ "$OptBuild" = 1 ]; then
        nerl_info "Building first (--build)"
        local bargs=()
        if [ "$NERLNET_ASSUME_YES" = 1 ]; then bargs[${#bargs[@]}]="--yes"; fi
        nerl_run "$NERLNET_REPO/NerlnetInstall.sh" build --build-dir "$NERLNET_BUILD_DIR" ${bargs[@]+"${bargs[@]}"}
    fi
    if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_require_built_libs; fi
    nerl_info "Repository: $NERLNET_HOME"
    nerl_info "Native libraries: $NERLNET_BUILD_DIR (worker backends: $(nerl_built_backends | sed 's/^$/none/'))"
    nerl_debug "REBAR_BASE_DIR=$REBAR_BASE_DIR NERLNET_STATE_DIR=$NERLNET_STATE_DIR NERLNET_RUNTIME_DIR=$NERLNET_RUNTIME_DIR"
    report_device_ip
}

prepare_runtime()
{
    if [ ! -d "$INPUT_DATA_DIR" ]; then
        nerl_run mkdir -p "$INPUT_DATA_DIR"
        nerl_info "Created empty $INPUT_DATA_DIR - add input data there."
    fi
    nerl_info "Runtime directory: $RUNTIME_ROOT"
    runtime_dir "$RUNTIME_ROOT"
    runtime_dir "$TMP_DIR_RUN" 1
    runtime_dir "$REMOTE_JSONS_DIR" 1
    runtime_dir "$TORCH_MODELS_DIR" 1
    runtime_dir "$START_LOG_DIR"

    # libatomic workaround for Raspberry Pi OS (32-bit).
    if nerl_is_raspi && [ -f /usr/lib/arm-linux-gnueabihf/libatomic.so.1.2.0 ]; then
        export LD_PRELOAD=/usr/lib/arm-linux-gnueabihf/libatomic.so.1.2.0
    fi
    # Runtime library path for libtorch workers (the build also sets an rpath).
    if nerl_built_lib nerlnet_torch >/dev/null && [ -f "$NERLNET_TORCH_ENV_FILE" ]; then
        # shellcheck disable=SC1090
        . "$NERLNET_TORCH_ENV_FILE"
        nerl_debug "loaded $NERLNET_TORCH_ENV_FILE"
    fi
    # ... and for ONNX Runtime workers.
    local onnx_env="${NERLNET_ONNX_ENV_FILE:-$NERLNET_REPO/build/onnx_env.sh}"
    if nerl_built_lib nerlnet_onnx >/dev/null && [ -f "$onnx_env" ]; then
        # shellcheck disable=SC1090
        . "$onnx_env"
        nerl_debug "loaded $onnx_env"
    fi
    if [ "$OptClear" = 1 ]; then
        case "$REBAR_BASE_DIR" in
            "$NERLNET_REPO"/build/*|*/rebar|*/rebar_*|*/rebar-*) ;;
            *) nerl_die "--clear refuses to delete REBAR_BASE_DIR=$REBAR_BASE_DIR (not under build/ and not named rebar*)" ;;
        esac
        nerl_info "Clearing rebar3 artefacts ($REBAR_BASE_DIR)"
        nerl_run rm -rf "$REBAR_BASE_DIR"
    fi
    if [ "$OptBeamKill" = 1 ]; then
        local procs
        procs="$(pgrep -u "$(id -u)" -l beam.smp 2>/dev/null || pgrep -u "$(id -u)" -fl beam.smp 2>/dev/null || true)"
        if [ -n "$procs" ]; then
            nerl_warn "Killing this user's Erlang VMs (beam.smp):"
            printf '%s\n' "$procs" | while IFS= read -r l; do nerl_note "$l"; done
            nerl_run pkill -u "$(id -u)" beam.smp || true
            sleep 1
        else
            nerl_info "No running beam.smp processes to kill."
        fi
    fi
    if nerl_port_in_use "$NERLNET_INIT_PORT"; then
        nerl_die "port $NERLNET_INIT_PORT (Nerlnet initiator) is already in use by $(nerl_port_owner "$NERLNET_INIT_PORT" || echo "another process")" \
            "Is Nerlnet already running? Check: ./NerlnetRun.sh daemon status" \
            "Stop it with ./NerlnetRun.sh daemon stop, or use --beam-kill to kill stale Erlang VMs."
    fi
}

build_release()
{
    if [ "$OptReleaseBuild" = 0 ] && [ -x "$NERLNET_APP_RELEASE_BIN" ]; then
        nerl_info "Reusing the existing release (--no-release-build)"
        return 0
    fi
    nerl_info "Building the Erlang release (rebar3 release, REBAR_BASE_DIR=$REBAR_BASE_DIR)"
    nerl_run_in "$NERLNET_APP_DIR" rebar3 release
    NERLNET_APP_RELEASE_BIN="$(nerl_release_bin)"
    if [ "$NERLNET_DRY_RUN" != 1 ] && [ ! -x "$NERLNET_APP_RELEASE_BIN" ]; then
        nerl_die "release binary not found at $NERLNET_APP_RELEASE_BIN" "Check the rebar3 output above."
    fi
    nerl_debug "release: $NERLNET_APP_RELEASE_BIN"
}

# ----------------------------------------------------------------------------
# Foreground modes
# ----------------------------------------------------------------------------
run_shell()
{
    preflight
    prepare_runtime
    nerl_info "Starting Nerlnet in a rebar3 shell (quit with q(). or Ctrl+C twice)"
    cd "$NERLNET_APP_DIR"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run rebar3 shell; return 0; fi
    exec rebar3 shell
}

run_release()
{
    preflight
    prepare_runtime
    build_release
    nerl_info "Starting Nerlnet release in the foreground (initiator port $NERLNET_INIT_PORT)"
    cd "$NERLNET_APP_DIR"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "$NERLNET_APP_RELEASE_BIN" foreground; return 0; fi
    exec "$NERLNET_APP_RELEASE_BIN" foreground
}

# ----------------------------------------------------------------------------
# Daemon helpers
# ----------------------------------------------------------------------------
daemon_pid()
{
    [ -f "$DAEMON_PID_FILE" ] || return 1
    local pid
    pid="$(cat "$DAEMON_PID_FILE" 2>/dev/null)"
    nerl_is_uint "$pid" || return 1
    kill -0 "$pid" 2>/dev/null || return 1
    # The PID file survives crashes and reboots, so its PID may have been reused
    # by an unrelated process: only accept it while it still runs the Nerlnet
    # release (the start script / beam.smp command line contains "nerlnetApp").
    case "$(ps -ww -o command= -p "$pid" 2>/dev/null || true)" in
        *nerlnetApp*) ;;
        *) return 1 ;;
    esac
    echo "$pid"
}

clean_stale_pid()
{
    if [ -f "$DAEMON_PID_FILE" ] && ! daemon_pid >/dev/null; then
        nerl_info "Removing stale PID file $DAEMON_PID_FILE"
        nerl_run rm -f "$DAEMON_PID_FILE"
    fi
}

# Autostart manager in use: systemd-user | systemd-system | launchd | none
# (always none with NERLNET_DAEMON_IGNORE_AUTOSTART=1, so tests never touch a user's unit).
autostart_kind()
{
    if [ "${NERLNET_DAEMON_IGNORE_AUTOSTART:-0}" = 1 ]; then echo none; return; fi
    if nerl_is_macos; then
        if [ -f "$LAUNCHD_PLIST" ]; then echo launchd; return; fi
    else
        if [ -f "$SYSTEMD_USER_UNIT" ]; then echo systemd-user; return; fi
        if [ -f "$SYSTEMD_SYSTEM_UNIT" ]; then echo systemd-system; return; fi
    fi
    echo none
}

# Run systemctl for the installed unit. A system unit is managed only as root:
# otherwise the exact command is printed (Nerlnet never runs sudo itself).
service_ctl()
{
    case "$(autostart_kind)" in
        systemd-system)
            if [ "$(id -u)" -eq 0 ]; then nerl_run systemctl "$@"
            else nerl_die "the system-wide unit '$SERVICE_NAME' is managed by root" "Run: sudo systemctl $*"; fi ;;
        *) nerl_run systemctl --user "$@" ;;
    esac
}

# True when the autostart service is currently running Nerlnet.
service_active()
{
    case "$(autostart_kind)" in
        launchd)
            local info
            info="$(launchctl print "gui/$(id -u)/$LAUNCHD_LABEL" 2>/dev/null || true)"
            grep -q "state = running" <<< "$info" ;;
        systemd-user) systemctl --user is-active --quiet "$SERVICE_NAME" 2>/dev/null ;;
        systemd-system) systemctl is-active --quiet "$SERVICE_NAME" 2>/dev/null ;;
        *) return 1 ;;
    esac
}

service_pid()
{
    local pid=""
    case "$(autostart_kind)" in
        launchd) pid="$(launchctl print "gui/$(id -u)/$LAUNCHD_LABEL" 2>/dev/null | awk '/^[[:space:]]*pid = /{print $3; exit}')" ;;
        systemd-user) pid="$(systemctl --user show -p MainPID --value "$SERVICE_NAME" 2>/dev/null || true)" ;;
        systemd-system) pid="$(systemctl show -p MainPID --value "$SERVICE_NAME" 2>/dev/null || true)" ;;
    esac
    if nerl_is_uint "$pid" && [ "$pid" -gt 0 ]; then echo "$pid"; return 0; fi
    return 1
}

wait_ready()
{
    local pid="$1" waited=0
    while [ "$waited" -lt "$DAEMON_TIMEOUT" ]; do
        if ! kill -0 "$pid" 2>/dev/null; then return 1; fi
        if nerl_port_in_use "$NERLNET_INIT_PORT"; then return 0; fi
        sleep 1; waited=$((waited + 1))
        if [ $((waited % 10)) -eq 0 ]; then nerl_note "still starting... (${waited}s)"; fi
    done
    return 2
}

# ----------------------------------------------------------------------------
# Daemon actions
# ----------------------------------------------------------------------------
daemon_start()
{
    local pid
    if pid="$(daemon_pid)"; then
        nerl_ok "Nerlnet is already running (PID $pid). Use 'daemon restart' to restart it."
        return 0
    fi
    if service_active; then
        nerl_ok "Nerlnet is already running under $(autostart_kind) (PID $(service_pid || echo '?'))."
        return 0
    fi
    clean_stale_pid
    case "$(autostart_kind)" in
        systemd-user|systemd-system)
            nerl_info "Starting the $(autostart_kind) unit '$SERVICE_NAME'"
            service_ctl start "$SERVICE_NAME"
            nerl_hint "Logs: ./NerlnetRun.sh daemon logs -f"
            return 0 ;;
        launchd)
            nerl_info "Starting the launchd agent $LAUNCHD_LABEL"
            nerl_run launchctl kickstart "gui/$(id -u)/$LAUNCHD_LABEL"
            nerl_hint "Logs: ./NerlnetRun.sh daemon logs -f"
            return 0 ;;
    esac

    preflight
    prepare_runtime
    build_release
    nerl_run mkdir -p "$NERLNET_STATE_DIR"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run env "NERLNET_LOG_FILE=$DAEMON_LOG_FILE" nohup "$NERLNET_APP_RELEASE_BIN" foreground ">>$DAEMON_CONSOLE_FILE" "2>&1" "&"
        return 0
    fi
    rotate_console_log
    printf '\n===== Nerlnet daemon start %s (repo %s, build %s%s) =====\n' "$(date '+%Y-%m-%d %H:%M:%S')" \
        "$NERLNET_REPO" "$NERLNET_BUILD_DIR" "${NERLNET_DEVICE_IP:+, device ip $NERLNET_DEVICE_IP}" | tee -a "$DAEMON_LOG_FILE" >> "$DAEMON_CONSOLE_FILE"
    (
        cd "$NERLNET_APP_DIR" || exit 1
        export NERLNET_LOG_FILE="$DAEMON_LOG_FILE" # the node logs there and rotates it
        # setsid detaches from the terminal session where available (Linux);
        # on macOS nohup + background is enough (asynchronous jobs ignore SIGINT).
        if nerl_have setsid; then
            exec setsid nohup "$NERLNET_APP_RELEASE_BIN" foreground >> "$DAEMON_CONSOLE_FILE" 2>&1 < /dev/null
        else
            exec nohup "$NERLNET_APP_RELEASE_BIN" foreground >> "$DAEMON_CONSOLE_FILE" 2>&1 < /dev/null
        fi
    ) &
    pid=$!
    echo "$pid" > "$DAEMON_PID_FILE"
    nerl_info "Started Nerlnet (PID $pid); waiting for port $NERLNET_INIT_PORT (timeout ${DAEMON_TIMEOUT}s)..."
    local rc=0
    wait_ready "$pid" || rc=$?
    case "$rc" in
        0) nerl_ok "Nerlnet is up (PID $pid, initiator port $NERLNET_INIT_PORT)"
           nerl_kv "Log" "$DAEMON_LOG_FILE"
           nerl_kv "Stop" "./NerlnetRun.sh daemon stop" ;;
        1) rm -f "$DAEMON_PID_FILE"
           nerl_error "Nerlnet exited during startup. Last log lines:"
           tail -n 15 "$DAEMON_LOG_FILE" 2>/dev/null | sed 's/^/      /' >&2
           nerl_error "Last lines of its standard output:"
           tail -n 15 "$DAEMON_CONSOLE_FILE" 2>/dev/null | sed 's/^/      /' >&2
           nerl_die "daemon start failed" "Full logs: $DAEMON_LOG_FILE and $DAEMON_CONSOLE_FILE" ;;
        *) nerl_warn "Nerlnet (PID $pid) is running but port $NERLNET_INIT_PORT is not listening after ${DAEMON_TIMEOUT}s"
           nerl_hint "Inspect the log: ./NerlnetRun.sh daemon logs -f" ;;
    esac
}

# The console log is not rotated by the node: keep one older copy when it is too big.
rotate_console_log()
{
    local size
    [ -f "$DAEMON_CONSOLE_FILE" ] || return 0
    size="$(wc -c < "$DAEMON_CONSOLE_FILE" | tr -d ' ')"
    if nerl_is_uint "$size" && [ "$size" -gt "$DAEMON_CONSOLE_MAX_BYTES" ]; then
        mv -f "$DAEMON_CONSOLE_FILE" "$DAEMON_CONSOLE_FILE.0"
    fi
}

stop_pid()
{
    local pid="$1" waited=0
    nerl_info "Stopping Nerlnet (PID $pid) gracefully..."
    nerl_run kill -TERM "$pid" 2>/dev/null || true
    [ "$NERLNET_DRY_RUN" = 1 ] && return 0
    while kill -0 "$pid" 2>/dev/null && [ "$waited" -lt "$STOP_TIMEOUT" ]; do
        sleep 1; waited=$((waited + 1))
    done
    if kill -0 "$pid" 2>/dev/null; then
        nerl_warn "still running after ${STOP_TIMEOUT}s - sending SIGKILL"
        kill -KILL "$pid" 2>/dev/null || true
        sleep 1
    fi
    nerl_ok "Nerlnet stopped (PID $pid)"
}

daemon_stop()
{
    local stopped=0 pid
    if service_active; then
        case "$(autostart_kind)" in
            launchd)
                # SIGTERM -> clean exit; KeepAlive only restarts on failures.
                nerl_run launchctl kill SIGTERM "gui/$(id -u)/$LAUNCHD_LABEL" ;;
            *) service_ctl stop "$SERVICE_NAME" ;;
        esac
        nerl_ok "Stopped the $(autostart_kind) service (it starts again at next login/boot; 'daemon disable' prevents that)"
        stopped=1
    fi
    if pid="$(daemon_pid)"; then
        stop_pid "$pid"
        nerl_run rm -f "$DAEMON_PID_FILE"
        stopped=1
    fi
    clean_stale_pid
    # A release started some other way (e.g. 'release' in another terminal): ask it to stop.
    if [ "$stopped" = 0 ] && [ -x "$NERLNET_APP_RELEASE_BIN" ] && "$NERLNET_APP_RELEASE_BIN" ping >/dev/null 2>&1; then
        nerl_info "Stopping a Nerlnet release node that was not started by the daemon"
        nerl_run "$NERLNET_APP_RELEASE_BIN" stop || true
        stopped=1
    fi
    if [ "$stopped" = 0 ]; then nerl_info "Nerlnet is not running."; fi
}

daemon_status()
{
    local pid="" how="" kind
    kind="$(autostart_kind)"
    if pid="$(daemon_pid)"; then how="daemon (PID file)"
    elif service_active && pid="$(service_pid)"; then how="$kind service"
    fi
    nerl_banner "Nerlnet status"
    if [ -n "$pid" ]; then
        nerl_kv "State" "${C_GREEN}running${C_RESET} via $how"
        nerl_kv "PID" "$pid"
        nerl_kv "Uptime" "$(ps -o etime= -p "$pid" 2>/dev/null | tr -d ' ' || echo '?')"
        local ports=""
        if nerl_have lsof; then
            # lsof exits 1 when nothing listens yet; with pipefail that is not an error here.
            ports="$( { lsof -nP -a -p "$pid" -iTCP -sTCP:LISTEN 2>/dev/null || true; } | awk 'NR > 1 { sub(/.*:/, "", $9); print $9 }' | sort -n | uniq | tr '\n' ' ')"
        fi
        nerl_kv "Ports" "${ports:-$( nerl_port_in_use "$NERLNET_INIT_PORT" && echo "$NERLNET_INIT_PORT (initiator)" || echo 'none listening yet' )}"
    else
        nerl_kv "State" "${C_YELLOW}stopped${C_RESET}"
        if nerl_port_in_use "$NERLNET_INIT_PORT"; then
            nerl_kv "Note" "port $NERLNET_INIT_PORT is in use by $(nerl_port_owner "$NERLNET_INIT_PORT" || echo 'another process') (Nerlnet started outside the daemon?)"
        fi
    fi
    case "$kind" in
        systemd-*) nerl_kv "Log" "journalctl $( [ "$kind" = systemd-user ] && echo '--user ')-u $SERVICE_NAME" ;;
        *) nerl_kv "Log" "$DAEMON_LOG_FILE" ;;
    esac
    case "$kind" in
        launchd) nerl_kv "Autostart" "enabled (launchd agent $LAUNCHD_PLIST)" ;;
        systemd-user) nerl_kv "Autostart" "enabled (systemd user unit $SYSTEMD_USER_UNIT)" ;;
        systemd-system) nerl_kv "Autostart" "enabled (systemd system unit $SYSTEMD_SYSTEM_UNIT)" ;;
        *) nerl_kv "Autostart" "disabled (./NerlnetRun.sh daemon enable)" ;;
    esac
    nerl_kv "Backends" "$(nerl_built_backends | sed 's/^$/none built/')"
    [ -n "$pid" ]
}

daemon_logs()
{
    case "$(autostart_kind)" in
        systemd-user|systemd-system)
            local j=(journalctl -u "$SERVICE_NAME" -n "$OptLines" --no-pager)
            if [ "$(autostart_kind)" = systemd-user ]; then j=(journalctl --user -u "$SERVICE_NAME" -n "$OptLines" --no-pager); fi
            if [ "$OptFollow" = 1 ]; then j[${#j[@]}]="-f"; fi
            nerl_run "${j[@]}"
            return ;;
    esac
    if [ ! -f "$DAEMON_LOG_FILE" ]; then
        nerl_info "No log yet at $DAEMON_LOG_FILE (start Nerlnet with ./NerlnetRun.sh daemon start)"
        return 0
    fi
    nerl_info "Log: $DAEMON_LOG_FILE (standard output of the node: $DAEMON_CONSOLE_FILE)"
    if [ "$OptFollow" = 1 ]; then
        nerl_run tail -n "$OptLines" -f "$DAEMON_LOG_FILE"
    else
        nerl_run tail -n "$OptLines" "$DAEMON_LOG_FILE"
    fi
}

# XML-escape a string for the launchd plist.
xml_escape() { printf '%s' "$1" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g'; }

# Extra environment for the autostart unit: the checkout, plus the build
# directory / device IP when they were given explicitly. Lines "KEY=VALUE".
unit_env_lines()
{
    printf 'NERLNET_HOME=%s\n' "$NERLNET_REPO"
    printf 'NERLNET_PATH=%s\n' "$NERLNET_REPO"
    if [ -n "$OptBuildDir" ]; then printf 'NERLNET_BUILD_DIR=%s\n' "$NERLNET_BUILD_DIR"; fi
    if [ -n "$OptDeviceIp" ]; then printf 'NERLNET_DEVICE_IP=%s\n' "$OptDeviceIp"; fi
    if [ -n "${NERLNET_STATE_DIR:-}" ]; then printf 'NERLNET_STATE_DIR=%s\n' "$NERLNET_STATE_DIR"; fi
    # access control of the control requests (docs/Discovery.md, "Securing a Nerlnet cluster"):
    # the secret itself never goes into the unit file, only the path of a private file
    if [ -n "${NERLNET_TOKEN_FILE:-}" ]; then printf 'NERLNET_TOKEN_FILE=%s\n' "$NERLNET_TOKEN_FILE"
    elif [ -n "${NERLNET_TOKEN:-}" ]; then printf 'NERLNET_TOKEN_FILE=%s\n' "$DAEMON_TOKEN_FILE"; fi
    if [ -n "${NERLNET_CONTROL_ALLOW:-}" ]; then printf 'NERLNET_CONTROL_ALLOW=%s\n' "$NERLNET_CONTROL_ALLOW"; fi
    if [ -n "${NERLNET_LOG_LEVEL:-}" ]; then printf 'NERLNET_LOG_LEVEL=%s\n' "$NERLNET_LOG_LEVEL"; fi
}

# NERLNET_TOKEN given to 'daemon enable' without NERLNET_TOKEN_FILE: stored in a
# private file of the state directory (mode 600) that the unit points to.
store_unit_token()
{
    [ -z "${NERLNET_TOKEN_FILE:-}" ] && [ -n "${NERLNET_TOKEN:-}" ] || return 0
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_info "[dry-run] would store NERLNET_TOKEN in $DAEMON_TOKEN_FILE (mode 600)"
        return 0
    fi
    mkdir -p "$NERLNET_STATE_DIR"
    ( umask 077; printf '%s\n' "$NERLNET_TOKEN" > "$DAEMON_TOKEN_FILE" )
    chmod 600 "$DAEMON_TOKEN_FILE"
    nerl_info "NERLNET_TOKEN stored in $DAEMON_TOKEN_FILE (mode 600) for the autostart unit"
}

launchd_plist()
{
    local kv k v
    cat <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<!-- Generated by NerlnetRun.sh daemon enable. Remove with: ./NerlnetRun.sh daemon disable -->
<plist version="1.0">
<dict>
    <key>Label</key><string>$LAUNCHD_LABEL</string>
    <key>ProgramArguments</key>
    <array>
        <string>/bin/bash</string>
        <string>$(xml_escape "$NERLNET_REPO/NerlnetRun.sh")</string>
        <string>release</string>
        <string>--yes</string>
    </array>
    <key>WorkingDirectory</key><string>$(xml_escape "$NERLNET_REPO")</string>
    <key>EnvironmentVariables</key>
    <dict>
        <key>PATH</key><string>$(xml_escape "$PATH")</string>
        <key>NO_COLOR</key><string>1</string>
        <key>NERLNET_LOG_FILE</key><string>$(xml_escape "$DAEMON_LOG_FILE")</string>
EOF
    while IFS= read -r kv; do
        [ -n "$kv" ] || continue
        k="${kv%%=*}"; v="${kv#*=}"
        printf '        <key>%s</key><string>%s</string>\n' "$k" "$(xml_escape "$v")"
    done <<EOF
$(unit_env_lines)
EOF
    cat <<EOF
    </dict>
    <key>RunAtLoad</key><true/>
    <key>KeepAlive</key><dict><key>SuccessfulExit</key><false/></dict>
    <key>ThrottleInterval</key><integer>15</integer>
    <key>StandardOutPath</key><string>$(xml_escape "$DAEMON_CONSOLE_FILE")</string>
    <key>StandardErrorPath</key><string>$(xml_escape "$DAEMON_CONSOLE_FILE")</string>
</dict>
</plist>
EOF
}

# systemd quoting: Environment="KEY=VALUE" with \ and " escaped.
systemd_quote() { printf '"%s"' "$(printf '%s' "$1" | sed -e 's/\\/\\\\/g' -e 's/"/\\"/g')"; }

systemd_unit()
{
    local user_line="$1" wanted="$2" kv
    cat <<EOF
# Generated by NerlnetRun.sh daemon enable. Remove with: ./NerlnetRun.sh daemon disable
[Unit]
Description=Nerlnet distributed machine learning runtime
After=network-online.target
Wants=network-online.target

[Service]
Type=simple
$user_line
WorkingDirectory=$NERLNET_REPO
Environment=NO_COLOR=1
Environment=$(systemd_quote "PATH=$PATH")
EOF
    while IFS= read -r kv; do
        [ -n "$kv" ] || continue
        printf 'Environment=%s\n' "$(systemd_quote "$kv")"
    done <<EOF
$(unit_env_lines)
EOF
    cat <<EOF
ExecStart=$NERLNET_REPO/NerlnetRun.sh release --yes
Restart=on-failure
RestartSec=10
TimeoutStopSec=$STOP_TIMEOUT

[Install]
WantedBy=$wanted
EOF
}

daemon_enable()
{
    store_unit_token
    if nerl_is_macos; then
        nerl_info "Installing launchd agent $LAUNCHD_PLIST"
        if [ "$NERLNET_DRY_RUN" = 1 ]; then
            nerl_info "[dry-run] would write $LAUNCHD_PLIST:"
            launchd_plist | sed 's/^/    /'
            nerl_run launchctl bootstrap "gui/$(id -u)" "$LAUNCHD_PLIST"
            return 0
        fi
        mkdir -p "$(dirname "$LAUNCHD_PLIST")" "$NERLNET_STATE_DIR"
        launchd_plist > "$LAUNCHD_PLIST"
        plutil -lint "$LAUNCHD_PLIST" >/dev/null || nerl_die "generated plist is invalid: $LAUNCHD_PLIST"
        launchctl bootout "gui/$(id -u)/$LAUNCHD_LABEL" >/dev/null 2>&1 || true
        nerl_run launchctl bootstrap "gui/$(id -u)" "$LAUNCHD_PLIST"
        nerl_ok "Autostart enabled - Nerlnet starts at every login (and was started now)."
        nerl_hint "Status: ./NerlnetRun.sh daemon status   Logs: ./NerlnetRun.sh daemon logs -f"
        return 0
    fi

    local unit_file="$SYSTEMD_USER_UNIT" wanted="default.target" user_line="" content
    if [ "$OptSystem" = 1 ]; then
        unit_file="$SYSTEMD_SYSTEM_UNIT"; wanted="multi-user.target"
        user_line="User=$(id -un)"
    fi
    content="$(systemd_unit "$user_line" "$wanted")"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_info "[dry-run] would write $unit_file:"
        printf '%s\n' "$content" | sed 's/^/    /'
        return 0
    fi
    nerl_have systemctl || nerl_die "systemd (systemctl) is not available on this system" \
        "Start Nerlnet manually with ./NerlnetRun.sh daemon start (e.g. from your init system or cron @reboot)."
    local now=()
    if [ "$OptNow" = 1 ]; then now=(--now); fi
    if [ "$OptSystem" = 1 ] && [ "$(id -u)" -ne 0 ]; then
        # Nerlnet never runs sudo: write the unit next to the state and print the root commands.
        local staged="$NERLNET_STATE_DIR/$SERVICE_NAME.service"
        mkdir -p "$NERLNET_STATE_DIR"
        printf '%s\n' "$content" > "$staged"
        nerl_ok "System unit written to $staged"
        nerl_info "Install it as root (Nerlnet does not use sudo itself):"
        nerl_note "sudo install -m 644 $staged $unit_file && sudo systemctl daemon-reload && sudo systemctl enable $( [ "$OptNow" = 1 ] && printf -- '--now ')$SERVICE_NAME"
        nerl_hint "A user unit needs no root: ./NerlnetRun.sh daemon enable (without --system)"
        return 0
    fi
    nerl_info "Installing systemd unit $unit_file"
    mkdir -p "$(dirname "$unit_file")"
    printf '%s\n' "$content" > "$unit_file.tmp.$$"
    chmod 644 "$unit_file.tmp.$$"
    mv -f "$unit_file.tmp.$$" "$unit_file"
    if [ "$OptSystem" = 1 ]; then
        nerl_run systemctl daemon-reload
        nerl_run systemctl enable ${now[@]+"${now[@]}"} "$SERVICE_NAME"
    else
        nerl_run systemctl --user daemon-reload
        nerl_run systemctl --user enable ${now[@]+"${now[@]}"} "$SERVICE_NAME"
    fi
    nerl_ok "Autostart enabled ($unit_file)."
    if [ "$OptSystem" = 0 ]; then
        nerl_hint "User units start at login. To start at boot without logging in: sudo loginctl enable-linger $(id -un)"
    fi
    if [ "$OptNow" = 0 ]; then nerl_hint "Start it now with: ./NerlnetRun.sh daemon start"; fi
}

daemon_disable()
{
    case "$(autostart_kind)" in
        launchd)
            if [ "$NERLNET_DRY_RUN" != 1 ]; then launchctl bootout "gui/$(id -u)/$LAUNCHD_LABEL" >/dev/null 2>&1 || true; fi
            nerl_run rm -f "$LAUNCHD_PLIST"
            nerl_ok "launchd agent removed" ;;
        systemd-user)
            nerl_run systemctl --user disable --now "$SERVICE_NAME" || true
            nerl_run rm -f "$SYSTEMD_USER_UNIT"
            nerl_run systemctl --user daemon-reload
            nerl_ok "systemd user unit removed" ;;
        systemd-system)
            if [ "$(id -u)" -ne 0 ]; then
                nerl_die "the system-wide unit $SYSTEMD_SYSTEM_UNIT belongs to root" \
                    "Remove it with: sudo systemctl disable --now $SERVICE_NAME && sudo rm -f $SYSTEMD_SYSTEM_UNIT && sudo systemctl daemon-reload"
            fi
            nerl_run systemctl disable --now "$SERVICE_NAME" || true
            nerl_run rm -f "$SYSTEMD_SYSTEM_UNIT"
            nerl_run systemctl daemon-reload
            nerl_ok "systemd system unit removed" ;;
        *) nerl_info "Autostart is not enabled." ;;
    esac
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
main()
{
    parse_args "$@"
    nerl_strict
    setup_paths
    case "$RunMode" in
        shell) run_shell ;;
        release) run_release ;;
        daemon)
            case "$DaemonAction" in
                start) daemon_start ;;
                stop) daemon_stop ;;
                restart) daemon_stop; daemon_start ;;
                status) daemon_status || exit 3 ;;
                logs) daemon_logs ;;
                enable) daemon_enable ;;
                disable) daemon_disable ;;
            esac ;;
    esac
}

main "$@"
