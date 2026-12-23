#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetPlannerLauncherTest.sh - checks the deprecated NerlnetPlanner.sh
# launcher: it starts NerlDesigner with the given files (a fake launcher set
# through NERLPLANNER_DESIGNER_LAUNCHER records the arguments), fails clearly
# with a --classic hint when NerlDesigner is missing (no automatic fallback),
# and --classic keeps the classic planner flow. Nothing is installed: HOME and
# the caches point to a temporary directory and every run is a dry-run or fake.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLPLANNER-LAUNCHER-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) echo "Usage: ./tests/NerlnetPlannerLauncherTest.sh [-v] [--no-color]"; exit 0 ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "NerlnetPlanner.sh launcher tests"

nerl_test_work_dir
WORK="$NERL_TEST_WORK"
PLANNER="$NERLNET_REPO/NerlnetPlanner.sh"
FAKE="$WORK/fake_designer.sh"
mkdir -p "$WORK/home"
cat > "$FAKE" <<'EOF'
#!/usr/bin/env bash
printf 'FAKE-DESIGNER ARGS:'
for a in "$@"; do printf ' [%s]' "$a"; done
printf '\n'
EOF
chmod +x "$FAKE"

PASSED=0; FAILED=0; OUT=""

# run_case NAME EXPECT(ok|fail) MUST_MATCH MUST_NOT_MATCH -- command...
run_case()
{
    local name="$1" expect="$2" yes="$3" no="$4" rc=0 ok=1
    shift 5
    OUT="$( trap - ERR; cd "$WORK" && env HOME="$WORK/home" XDG_CACHE_HOME="$WORK/home/.cache" \
            XDG_STATE_HOME="$WORK/home/.local/state" NERLNET_USER_DIR="$WORK/home/.nerlnet" NO_COLOR=1 "$@" 2>&1 )" || rc=$?
    case "$expect" in ok) [ "$rc" -eq 0 ] || ok=0 ;; fail) [ "$rc" -ne 0 ] || ok=0 ;; esac
    if [ -n "$yes" ] && ! grep -qE -- "$yes" <<<"$OUT"; then ok=0; fi
    if [ -n "$no" ] && grep -qE -- "$no" <<<"$OUT"; then ok=0; fi
    if [ "$ok" = 1 ]; then nerl_ok "$name"; PASSED=$((PASSED + 1))
    else
        nerl_error "$name (exit $rc, expected $expect${yes:+, matching /$yes/}${no:+, not matching /$no/})"
        printf '%s\n' "$OUT" | tail -n 15 | sed 's/^/      | /' >&2
        FAILED=$((FAILED + 1))
    fi
}

nerl_step "Default: deprecation note, then NerlDesigner"
run_case "files are forwarded to NerlDesigner" ok 'FAKE-DESIGNER ARGS: \[--\] \[a\.json\] \[dir with space/b\.json\]' "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" a.json "dir with space/b.json"
run_case "a deprecation note is printed" ok "deprecated.*NerlDesigner" "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER"
run_case "--dry-run is forwarded" ok 'FAKE-DESIGNER ARGS: \[--dry-run\] \[--\] \[x\.json\]' "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --dry-run x.json
run_case "arguments after -- are passed unchanged" ok 'FAKE-DESIGNER ARGS: \[--\] \[--weird\]' "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" -- --weird
nerl_step_done ok

nerl_step "NerlDesigner missing"
run_case "missing designer fails with a --classic hint" fail "NerlnetPlanner.sh --classic" "Starting the classic|FAKE-DESIGNER" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$WORK/missing.sh" /bin/bash "$PLANNER" a.json
run_case "--check reports a missing designer" fail "NerlDesigner launcher not found" "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$WORK/missing.sh" /bin/bash "$PLANNER" --check
if nerl_find_cargo >/dev/null 2>&1 || [ -x "$NERLNET_REPO/src_rs/target/release/nerldesigner" ]; then
    run_case "--check passes when NerlDesigner can start" ok "NerlDesigner prerequisites are present" "FAKE-DESIGNER" -- \
        env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --check
fi
nerl_step_done ok

nerl_step "Classic planner"
run_case "--venv-path needs --classic" fail "only valid with --classic" "FAKE-DESIGNER" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --venv-path "$WORK/venv"
run_case "--reinstall needs --classic" fail "only valid with --classic" "FAKE-DESIGNER" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --reinstall
run_case "--classic --dry-run takes the classic path" ok "legacy OpenNN-format files only" "FAKE-DESIGNER|deprecated: NerlPlanner was replaced" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --classic --dry-run --venv-path "$WORK/venv"
run_case "--classic --dry-run would run src_py/nerlPlanner/main.py" ok "nerlPlanner/main\.py" "" -- \
    env NERLPLANNER_DESIGNER_LAUNCHER="$FAKE" /bin/bash "$PLANNER" --classic --dry-run --venv-path "$WORK/venv"
if [ -e "$WORK/venv" ]; then
    nerl_error "the dry-run created $WORK/venv"; FAILED=$((FAILED + 1))
fi
nerl_step_done ok

printf '\n'
nerl_info "$PASSED passed, $FAILED failed"
rc=0; [ "$FAILED" -eq 0 ] || rc=1
nerl_test_finish "$rc" "NerlnetPlanner.sh launcher tests"
