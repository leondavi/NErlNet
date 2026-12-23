# shellcheck shell=bash
# -----------------------------------------------------------------------------
# exec.sh - strict mode, traps/cleanup, dry-run aware command execution, sudo, prompts.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------

# ----------------------------------------------------------------------------
# Strict mode, error trap and cleanup stack
# ----------------------------------------------------------------------------
NERL_CLEANUPS=()
NERL_SUMMARY_ON_EXIT="${NERL_SUMMARY_ON_EXIT:-0}"
NERL_FAIL_HINTS=()

# Register a command (string, eval'ed) to run on exit, in LIFO order.
nerl_on_exit() { NERL_CLEANUPS[${#NERL_CLEANUPS[@]}]="$1"; }

# Register a hint that is printed if the script fails.
nerl_on_fail_hint() { NERL_FAIL_HINTS[${#NERL_FAIL_HINTS[@]}]="$1"; }

nerl__on_err()
{
    local rc="$1" line="$2" cmd="$3"
    # bash 3.2 fires ERR for `return N` even inside `f || true`; those are
    # intentional status codes, not failures.
    case "$cmd" in return*|exit*) return 0 ;; esac
    # Only report once per failure (ERR fires in every subshell level with -E).
    if [ -z "${NERL__ERR_REPORTED:-}" ]; then
        NERL__ERR_REPORTED=1
        nerl_error "command failed (exit $rc) at line $line: $cmd"
    fi
}

nerl__on_exit()
{
    local rc=$?
    trap - EXIT
    set +e
    if [ "$rc" -ne 0 ] && [ -n "$NERL_CUR_STEP" ]; then
        nerl__step_close "failed"
    else
        nerl__step_close "ok"
    fi
    local i=$(( ${#NERL_CLEANUPS[@]} - 1 ))
    while [ "$i" -ge 0 ]; do
        eval "${NERL_CLEANUPS[$i]}" || nerl_warn "cleanup step failed: ${NERL_CLEANUPS[$i]}"
        i=$((i - 1))
    done
    if [ "$NERL_SUMMARY_ON_EXIT" = 1 ]; then
        nerl_print_summary
    fi
    if [ "$rc" -ne 0 ] && [ "$rc" -ne 130 ] && [ ${#NERL_FAIL_HINTS[@]} -gt 0 ]; then
        local h
        for h in "${NERL_FAIL_HINTS[@]}"; do nerl_hint "$h"; done
    fi
    exit "$rc"
}

nerl__on_signal()
{
    printf '\n' >&2
    nerl_warn "interrupted by user"
    exit 130
}

# Enable `set -Eeuo pipefail` together with the error/exit/interrupt traps.
nerl_strict()
{
    set -Eeuo pipefail
    trap 'nerl__on_err $? $LINENO "$BASH_COMMAND"' ERR
    trap nerl__on_exit EXIT
    trap nerl__on_signal INT TERM
}

# ----------------------------------------------------------------------------
# Command execution (dry-run / verbose aware)
# ----------------------------------------------------------------------------
nerl_quote_cmd()
{
    local out="" a
    for a in "$@"; do
        case "$a" in
            *[!A-Za-z0-9_./:=@%+,-]*|"") out="$out $(printf '%q' "$a")" ;;
            *) out="$out $a" ;;
        esac
    done
    printf '%s' "${out# }"
}

# nerl_run CMD [ARGS...] - run a command, echoing it in verbose/dry-run mode.
nerl_run()
{
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        printf '%s %s[dry-run]%s %s\n' "$(nerl__prefix)" "$C_YELLOW" "$C_RESET" "$(nerl_quote_cmd "$@")"
        return 0
    fi
    nerl_debug "+ $(nerl_quote_cmd "$@")"
    "$@"
}

# nerl_run_in DIR CMD [ARGS...] - like nerl_run but inside DIR (in a subshell).
nerl_run_in()
{
    local dir="$1"; shift
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        printf '%s %s[dry-run]%s (cd %s && %s)\n' "$(nerl__prefix)" "$C_YELLOW" "$C_RESET" \
            "$(nerl_quote_cmd "$dir")" "$(nerl_quote_cmd "$@")"
        return 0
    fi
    nerl_debug "+ (cd $dir && $(nerl_quote_cmd "$@"))"
    ( cd "$dir" && "$@" )
}

# Run with root privileges: directly when already root, otherwise via sudo.
nerl_sudo()
{
    if [ "$(id -u)" -eq 0 ]; then
        nerl_run "$@"
    elif nerl_have sudo; then
        nerl_run sudo "$@"
    else
        nerl_die "root privileges are required to run: $(nerl_quote_cmd "$@")" \
            "Install sudo or re-run this script as root."
    fi
}

# ----------------------------------------------------------------------------
# Prompts
# ----------------------------------------------------------------------------
# nerl_confirm "Question?" [y|n]  - returns 0 for yes. Honours NERLNET_ASSUME_YES.
# The optional second argument is the default answer (n unless given).
# Without a terminal: a default-yes question proceeds, a default-no question
# fails with a hint to use --yes (so CI never hangs on a prompt).
nerl_confirm()
{
    local question="$1" default="${2:-n}" reply choices="[y/N]"
    if [ "$NERLNET_ASSUME_YES" = 1 ]; then
        nerl_info "$question ${C_DIM}[auto-yes]${C_RESET}"
        return 0
    fi
    if [ ! -t 0 ]; then
        if [ "$default" = y ]; then
            nerl_info "$question ${C_DIM}[non-interactive: yes]${C_RESET}"
            return 0
        fi
        nerl_error "$question - cannot ask for confirmation (stdin is not a terminal)."
        nerl_hint "Re-run with --yes (or NERLNET_ASSUME_YES=1) to proceed non-interactively."
        return 1
    fi
    if [ "$default" = y ]; then choices="[Y/n]"; fi
    printf '%s %s%s%s %s ' "$(nerl__prefix)" "$C_BOLD" "$question" "$C_RESET" "$choices"
    read -r reply || reply=""
    case "$reply" in
        [Yy]|[Yy][Ee][Ss]) return 0 ;;
        "") [ "$default" = y ] ;;
        *) return 1 ;;
    esac
}

