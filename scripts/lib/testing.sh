# shellcheck shell=bash
# -----------------------------------------------------------------------------
# testing.sh - helpers shared by the test scripts in tests/ (NIF unit tests and
# full-flow tests): repository/link checks, config backup with guaranteed
# restore, Erlang test runner, test python selection, TorchScript models.
# Sourced by the tests after scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------

# nerl_test_init - resolve NERLNET_PATH/TESTS_PATH and verify the install link.
# The Erlang sources include headers and load NIFs through /usr/local/lib/
# nerlnet-lib/NErlNet, so tests can only run when it points to this checkout.
nerl_test_init()
{
    export NERLNET_PATH="${NERLNET_PATH:-$NERLNET_REPO}"
    export TESTS_PATH="$NERLNET_PATH/tests"
    nerl_check_link strict
    NERLNET_TEST_LOG_DIR="$NERLNET_PATH/build/test/logs"
    mkdir -p "$NERLNET_TEST_LOG_DIR"
}

# nerl_test_backup FILE - back FILE up and restore it when the script exits
# (also on failure or Ctrl+C). A backup left by a crashed run is restored first.
nerl_test_backup()
{
    local f="$1" bak="$1.bac"
    if [ -f "$bak" ]; then
        nerl_warn "found $bak from an interrupted run - restoring it first"
        cp "$bak" "$f"
    fi
    cp "$f" "$bak"
    nerl_on_exit "nerl__test_restore '$f'"
}

nerl__test_restore()
{
    local f="$1"
    if [ -f "$f.bac" ]; then
        mv "$f.bac" "$f"
        nerl_debug "restored $f"
    fi
}

# nerl_test_temp_file FILE - delete FILE when the script exits.
nerl_test_temp_file() { nerl_on_exit "rm -f '$1'"; }

# Python used to generate TorchScript models (NERLNET_TEST_PYTHON overrides).
nerl_test_python()
{
    local default="${NERLNET_TEST_VENV_PATH:-$NERLNET_TMP_DIR/virtualenv}/bin/python"
    if [ -n "${NERLNET_TEST_PYTHON:-}" ]; then echo "$NERLNET_TEST_PYTHON"
    elif [ -x "$default" ]; then echo "$default"
    else nerl_find_python || echo python3; fi
}

# nerl_test_generate_torch_model PY OUTPUT [generator args...]
nerl_test_generate_torch_model()
{
    local py="$1" out="$2"; shift 2
    local gen="$NERLNET_PATH/tests/scripts/generate_torch_test_model.py"
    [ -f "$gen" ] || nerl_die "model generator not found: $gen"
    "$py" -c 'import torch' >/dev/null 2>&1 || nerl_die "torch is not importable by $py" \
        "Run: source tests/set_env.sh --torch   (or set NERLNET_TEST_PYTHON to a python with torch)"
    nerl_info "Generating TorchScript model $(basename "$out")"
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
# nerl_test_full_flow INPUT_JSONS_DIR DC_JSON_NOIP DC_JSON
# Points Nerlnet at INPUT_JSONS_DIR, adds this host's IP to the subnets config
# and runs src_py/apiServer/experiment_flow_test.py. All config edits are
# reverted on exit (success, failure or Ctrl+C). Returns the test's status.
# shellcheck disable=SC2317  # set_env.sh ends in 'return || exit'; code after it is reachable
nerl_test_full_flow()
{
    local input_dir="$1" dc_noip="$2" dc_json="$3"
    local config_dir="$NERLNET_PATH/config"
    local subnets="$config_dir/subnets.nerlconfig" jsons_dir="$config_dir/jsonsDir.nerlconfig"
    local ip rc=0

    export NERLNET_RUNNING_TIMEOUT_SEC="${NERLNET_RUNNING_TIMEOUT_SEC:-30}"

    nerl_step "Configure this host for the experiment"
    ip="$(nerl_device_ip)" || nerl_die "could not determine this machine's IPv4 address" \
        "Set it explicitly: NERLNET_DEVICE_IP=<ip> $0"
    nerl_info "This machine's IPv4: $ip"
    [ -f "$dc_noip" ] || nerl_die "missing DC template $dc_noip"

    nerl_test_backup "$subnets"
    nerl_test_backup "$jsons_dir"
    nerl_ensure_trailing_newline "$subnets"
    echo "$ip" >> "$subnets"
    echo "$input_dir" > "$jsons_dir"
    # The JSON-directory list (~/.nerlnet/settings.json) puts the repo and user
    # folders first; point a private settings file at the test folder only, so
    # setJsons(0,0,0) picks this test's files.
    NERLNET_USER_DIR="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet_test_user.XXXXXX")"
    export NERLNET_USER_DIR
    nerl_on_exit "rm -rf '$NERLNET_USER_DIR'"
    printf '{"json_dirs": ["%s"]}\n' "$input_dir" > "$NERLNET_USER_DIR/settings.json"

    cp "$dc_noip" "$dc_json"
    nerl_test_temp_file "$dc_json"
    nerl_replace_in_file "$dc_json" "x.x.x.x" "$ip"
    nerl_step_done ok

    nerl_step "Python environment"
    # set_env.sh is written to be sourced (never exits the caller).
    local env_rc=0
    set +eu; trap - ERR
    # shellcheck source=../../tests/set_env.sh
    set --   # a sourced file inherits the function's arguments otherwise
    . "$NERLNET_PATH/tests/set_env.sh" || env_rc=$?
    set -eu; trap 'nerl__on_err $? $LINENO "$BASH_COMMAND"' ERR
    [ "$env_rc" -eq 0 ] || nerl_die "tests/set_env.sh failed (status $env_rc)"
    nerl_info "Python: $(command -v python3) ${VIRTUAL_ENV:+(venv $VIRTUAL_ENV)}"
    nerl_step_done ok

    nerl_step "Run experiment_flow_test.py"
    if [ -n "${NERLNET_MANUAL_START:-}" ]; then
        nerl_info "Manual start mode - NerlnetApp must already be running"
    else
        nerl_info "NerlnetApp output goes to /tmp/nerlnet_run_log.txt (print it with tests/NerlnetFullFlowTestPost.sh)"
    fi
    ( cd "$NERLNET_PATH" && python3 src_py/apiServer/experiment_flow_test.py ) || rc=$?
    if [ "$rc" -eq 0 ]; then nerl_step_done ok; else nerl_step_done failed; fi
    if [ -n "${VIRTUAL_ENV:-}" ] && command -v deactivate >/dev/null 2>&1; then deactivate || true; fi
    return "$rc"
}
