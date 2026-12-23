#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetRunArgsTest.sh - checks NerlnetRun.sh argument handling without
# starting a node: --device-ip validation, --build-dir, dry-run output, the
# autostart unit environment, NERLNET_DAEMON_IGNORE_AUTOSTART, invocation
# through a symlinked wrapper from another directory and the port probe
# (nerl_port_in_use). Everything runs with a
# temporary HOME / state / runtime directory and a fake sudo that must never run.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-RUN-ARGS-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

BuildDirArg=""
while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help)
            echo "Usage: ./tests/NerlnetRunArgsTest.sh [--build-dir <dir>] [-v] [--no-color]"
            echo "Checks NerlnetRun.sh argument handling (no node is started)."
            exit 0 ;;
        --build-dir) nerl_need_value "$1" $# "${2:-}"; BuildDirArg="$2"; shift ;;
        --build-dir=*) BuildDirArg="${1#*=}" ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "NerlnetRun.sh argument tests"

nerl_test_work_dir
WORK="$NERL_TEST_WORK"
RUN="$NERLNET_REPO/NerlnetRun.sh"
BD="${BuildDirArg:-$WORK/build}"
mkdir -p "$BD" "$WORK/home" "$WORK/bin" "$WORK/state" "$WORK/cwd"
case "$BD" in /*) ;; *) BD="$PWD/$BD" ;; esac

# Fake sudo: records any call (none is allowed).
cat > "$WORK/bin/sudo" <<EOF
#!/bin/sh
echo "\$*" >> "$WORK/sudo.log"
exit 1
EOF
chmod +x "$WORK/bin/sudo"
# Stubs when the Erlang toolchain is missing (the dry-runs never run them).
for t in erl rebar3; do
    if ! nerl_have "$t"; then printf '#!/bin/sh\nexit 0\n' > "$WORK/bin/$t"; chmod +x "$WORK/bin/$t"; fi
done

PASSED=0; FAILED=0; OUT=""

# run_case NAME EXPECT(ok|fail) PATTERN -- command...
run_case()
{
    local name="$1" expect="$2" pattern="$3" rc=0
    shift 4
    OUT="$( trap - ERR; cd "$WORK/cwd" && env -u NERLNET_DEVICE_IP -u NERLNET_BUILD_DIR -u REBAR_BASE_DIR \
            HOME="$WORK/home" XDG_CONFIG_HOME="$WORK/home/.config" XDG_STATE_HOME="$WORK/home/.local/state" \
            XDG_CACHE_HOME="$WORK/home/.cache" NERLNET_STATE_DIR="$WORK/state" NERLNET_RUNTIME_DIR="$WORK/run" \
            NERLNET_USER_DIR="$WORK/home/.nerlnet" PATH="$WORK/bin:$PATH" NO_COLOR=1 "$@" 2>&1 )" || rc=$?
    local ok=1
    case "$expect" in
        ok) [ "$rc" -eq 0 ] || ok=0 ;;
        fail) [ "$rc" -ne 0 ] || ok=0 ;;
    esac
    if [ "$ok" = 1 ] && [ -n "$pattern" ] && ! grep -qE -- "$pattern" <<<"$OUT"; then ok=0; fi
    if [ "$ok" = 1 ]; then
        nerl_ok "$name"
        PASSED=$((PASSED + 1))
    else
        nerl_error "$name (exit $rc, expected $expect${pattern:+, output matching /$pattern/})"
        printf '%s\n' "$OUT" | tail -n 15 | sed 's/^/      | /' >&2
        FAILED=$((FAILED + 1))
    fi
}

nerl_step "Device IP"
run_case "dry-run release with --device-ip 127.0.0.1" ok "Device IP: 127\.0\.0\.1 \(override\)" -- \
    /bin/bash "$RUN" --dry-run release --build-dir "$BD" --device-ip 127.0.0.1
run_case "--device-ip=127.0.0.1 form" ok "Device IP: 127\.0\.0\.1 \(override\)" -- \
    /bin/bash "$RUN" --dry-run release --build-dir "$BD" --device-ip=127.0.0.1
run_case "non-local address 8.8.8.8 is refused" fail "not an address of this machine" -- \
    /bin/bash "$RUN" --dry-run release --build-dir "$BD" --device-ip 8.8.8.8
for bad in abc 1.2.3 999.1.1.1 01.2.3.4 ::1; do
    run_case "malformed address '$bad' is refused" fail "not an IPv4 address" -- \
        /bin/bash "$RUN" --dry-run release --build-dir "$BD" --device-ip "$bad"
done
run_case "missing --device-ip value" fail "requires a value" -- /bin/bash "$RUN" --dry-run release --device-ip
LOCAL_IP="$(nerl_local_ipv4s | grep -v '^127\.' | head -n 1 || true)"
if [ -n "$LOCAL_IP" ]; then
    run_case "local interface address $LOCAL_IP is accepted" ok "Device IP: $LOCAL_IP \(override\)" -- \
        /bin/bash "$RUN" --dry-run release --build-dir "$BD" --device-ip "$LOCAL_IP"
fi
nerl_step_done ok

nerl_step "Build directory and runtime environment"
run_case "--build-dir is used for the native libraries" ok "Native libraries: $BD" -- \
    /bin/bash "$RUN" --dry-run release --build-dir "$BD"
mkdir -p "$WORK/cwd/relbuild"
run_case "relative --build-dir is resolved against the current directory" ok "Native libraries: .*/cwd/relbuild" -- \
    /bin/bash "$RUN" --dry-run release --build-dir relbuild
run_case "NERLNET_BUILD_DIR is honoured" ok "Native libraries: $BD" -- \
    env NERLNET_BUILD_DIR="$BD" /bin/bash "$RUN" --dry-run release
run_case "missing --build-dir directory is an error" fail "does not exist" -- \
    /bin/bash "$RUN" release --build-dir "$WORK/does-not-exist"
run_case "runtime files go to NERLNET_RUNTIME_DIR" ok "Runtime directory: $WORK/run" -- \
    /bin/bash "$RUN" --dry-run release --build-dir "$BD"
# rebar3 builds under REBAR_BASE_DIR; relx may write the release to <repo>/build/rebar (output_dir).
run_case "the release binary comes from this checkout's rebar3 output" ok "($WORK/rebar|$NERLNET_REPO/build/rebar)/(nerlnetApp|default/rel/nerlnetApp)/bin/nerlnetApp foreground" -- \
    env REBAR_BASE_DIR="$WORK/rebar" /bin/bash "$RUN" --dry-run release --build-dir "$BD"
run_case "no system-wide link is referenced" ok "" -- /bin/bash -c \
    "! '$RUN' --dry-run release --build-dir '$BD' 2>&1 | grep -q nerlnet-lib"
nerl_step_done ok

nerl_step "Wrapper invocation"
ln -sf "$RUN" "$WORK/bin/nerlnet-run-link"
run_case "symlinked wrapper from another directory finds the checkout" ok "Repository: $NERLNET_REPO" -- \
    "$WORK/bin/nerlnet-run-link" --dry-run release --build-dir "$BD" --device-ip 127.0.0.1
run_case "daemon subcommand through the wrapper" ok "Device IP: 127\.0\.0\.1 \(override\)" -- \
    "$WORK/bin/nerlnet-run-link" daemon start --dry-run --build-dir "$BD" --device-ip 127.0.0.1
nerl_step_done ok

nerl_step "Autostart units"
run_case "daemon enable --dry-run writes NERLNET_DEVICE_IP into the unit" ok "NERLNET_DEVICE_IP" -- \
    /bin/bash "$RUN" daemon enable --dry-run --build-dir "$BD" --device-ip 127.0.0.1
run_case "the unit carries NERLNET_HOME and starts this checkout" ok "NERLNET_HOME.*$NERLNET_REPO" -- \
    /bin/bash "$RUN" daemon enable --dry-run --device-ip 127.0.0.1
run_case "without --device-ip the unit has no device IP" ok "" -- /bin/bash -c \
    "! '$RUN' daemon enable --dry-run 2>&1 | grep -q NERLNET_DEVICE_IP"
if nerl_is_macos; then
    mkdir -p "$WORK/home/Library/LaunchAgents"
    printf '<plist/>\n' > "$WORK/home/Library/LaunchAgents/org.nerlnet.nerlnet.plist"
else
    mkdir -p "$WORK/home/.config/systemd/user"
    printf '[Unit]\n' > "$WORK/home/.config/systemd/user/nerlnet.service"
fi
run_case "daemon status reports the autostart unit" fail "Autostart +enabled" -- /bin/bash "$RUN" daemon status
run_case "NERLNET_DAEMON_IGNORE_AUTOSTART=1 ignores it" fail "Autostart +disabled" -- \
    env NERLNET_DAEMON_IGNORE_AUTOSTART=1 /bin/bash "$RUN" daemon status
run_case "daemon status shows the state directory" fail "$WORK/state/nerlnet.log" -- \
    env NERLNET_DAEMON_IGNORE_AUTOSTART=1 /bin/bash "$RUN" daemon status
if ! nerl_is_macos; then
    run_case "daemon enable --system --dry-run needs no root" ok "nerlnet.service" -- \
        /bin/bash "$RUN" daemon enable --system --dry-run
fi
nerl_step_done ok

nerl_step "Helpers"
run_case "nerl_validate_device_ip / nerl_ipv4_valid" ok "^helpers ok$" -- /bin/bash -c "
    NERLNET_REPO='$NERLNET_REPO'; . '$NERLNET_REPO/scripts/lib/nerlnet_common.sh'
    nerl_validate_device_ip 127.0.0.1 || exit 1
    NERLNET_LOCAL_IPV4S='10.0.0.5 127.0.0.1' nerl_validate_device_ip 10.0.0.5 || exit 2
    rc=0; NERLNET_LOCAL_IPV4S='10.0.0.5' nerl_validate_device_ip 10.0.0.6 || rc=\$?; [ \$rc -eq 2 ] || exit 3
    for b in '' 1.2.3.4.5 256.1.1.1 1..2.3 a.b.c.d ' 1.2.3.4' 1.2.3.04; do
        rc=0; nerl_validate_device_ip \"\$b\" || rc=\$?; [ \$rc -eq 1 ] || { echo \"accepted '\$b'\"; exit 4; }
    done
    echo 'helpers ok'"
run_case "nerl_detect_legacy_link honours NERLNET_LEGACY_LIB_DIR" ok "^legacy ok$" -- /bin/bash -c "
    NERLNET_REPO='$NERLNET_REPO'; . '$NERLNET_REPO/scripts/lib/nerlnet_common.sh'
    d='$WORK/legacy/nerlnet-lib'
    NERLNET_LEGACY_LIB_DIR=\$d; NERLNET_LEGACY_REBAR3='$WORK/legacy/rebar3'
    ! nerl_detect_legacy_link >/dev/null || exit 1
    mkdir -p \$d/log && ln -s '$NERLNET_REPO' \$d/NErlNet && ln -s '$NERLNET_REPO/src_erl/rebar3/rebar3' '$WORK/legacy/rebar3'
    out=\$(nerl_detect_legacy_link) || exit 2
    printf '%s\n' \"\$out\" | grep -q '^link' || exit 3
    printf '%s\n' \"\$out\" | grep -q '^rebar3' || exit 4
    nerl_legacy_cleanup_cmd | grep -q \"sudo rm -f \$d/NErlNet\" || exit 5
    echo 'legacy ok'"
nerl_step_done ok

nerl_step "Port probe"
# nerl_port_in_use: a listening socket is "in use"; the TIME_WAIT sockets a stopped
# node leaves behind are not (NerlnetRun.sh can start again right after a stop).
cat > "$WORK/port_probe.py" <<'PY'
import socket, sys, time
mode = sys.argv[1]
if mode == "free":
    s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()
elif mode == "listen":            # listen on PORT for SECONDS
    s = socket.socket(); s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    s.bind(("0.0.0.0", int(sys.argv[2]))); s.listen(4); print("ready", flush=True); time.sleep(float(sys.argv[3]))
elif mode == "time_wait":         # a served connection closed by the server, then the listener closed
    port = int(sys.argv[2])
    s = socket.socket(); s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    s.bind(("0.0.0.0", port)); s.listen(4)
    c = socket.create_connection(("127.0.0.1", port)); a, _ = s.accept()
    a.close(); time.sleep(0.1); c.close(); s.close()
PY
run_case "nerl_port_in_use: listening port is in use, TIME_WAIT after a stop is free" ok "^port probe ok$" -- /bin/bash -c "
    NERLNET_REPO='$NERLNET_REPO'; . '$NERLNET_REPO/scripts/lib/nerlnet_common.sh'
    py=\$(nerl_find_python) || { echo 'port probe ok'; exit 0; }  # no python: nothing to set up the sockets with
    port=\$(\"\$py\" '$WORK/port_probe.py' free)
    nerl_port_in_use \$port && { echo 'free port reported in use'; exit 1; }
    \"\$py\" '$WORK/port_probe.py' listen \$port 5 > '$WORK/listen.out' & lp=\$!
    for i in 1 2 3 4 5 6 7 8 9 10; do grep -q ready '$WORK/listen.out' 2>/dev/null && break; sleep 0.2; done
    nerl_port_in_use \$port || { kill \$lp; echo 'listening port reported free'; exit 2; }
    kill \$lp; wait \$lp 2>/dev/null
    \"\$py\" '$WORK/port_probe.py' time_wait \$port || exit 3
    nerl_port_in_use \$port && { echo 'TIME_WAIT port reported in use'; exit 4; }
    echo 'port probe ok'"
nerl_step_done ok

if [ -s "$WORK/sudo.log" ]; then
    nerl_error "sudo was called:"; sed 's/^/      | /' "$WORK/sudo.log" >&2
    FAILED=$((FAILED + 1))
else
    nerl_ok "sudo was never called"
    PASSED=$((PASSED + 1))
fi

printf '\n'
nerl_info "$PASSED passed, $FAILED failed"
rc=0; [ "$FAILED" -eq 0 ] || rc=1
nerl_test_finish "$rc" "NerlnetRun.sh argument tests"
