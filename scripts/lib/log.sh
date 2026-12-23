# shellcheck shell=bash
# -----------------------------------------------------------------------------
# log.sh - colored, prefixed logging, step headers with timing and summaries.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------
# Variables defined here (colors, symbols) are used by the sourcing scripts.
# shellcheck disable=SC2034

# ----------------------------------------------------------------------------
# Colors and symbols
# ----------------------------------------------------------------------------
nerl__init_colors()
{
    local use_color=0
    if [ -n "${FORCE_COLOR:-}" ] && [ "${FORCE_COLOR:-}" != "0" ]; then
        use_color=1
    elif [ -z "${NO_COLOR:-}" ] && [ -t 1 ] && [ "${TERM:-dumb}" != "dumb" ]; then
        use_color=1
    fi
    if [ "$use_color" = 1 ]; then
        C_RESET=$'\033[0m'; C_BOLD=$'\033[1m'; C_DIM=$'\033[2m'
        C_RED=$'\033[31m'; C_GREEN=$'\033[32m'; C_YELLOW=$'\033[33m'
        C_BLUE=$'\033[34m'; C_MAGENTA=$'\033[35m'; C_CYAN=$'\033[36m'
    else
        C_RESET=""; C_BOLD=""; C_DIM=""; C_RED=""; C_GREEN=""
        C_YELLOW=""; C_BLUE=""; C_MAGENTA=""; C_CYAN=""
    fi
    case "${LC_ALL:-${LC_CTYPE:-${LANG:-}}}" in
        *UTF-8*|*utf8*|*UTF8*|*utf-8*)
            S_OK="✔"; S_ERR="✖"; S_WARN="⚠"; S_INFO="•"; S_STEP="▶"; S_SKIP="↷" ;;
        *)
            S_OK="OK"; S_ERR="XX"; S_WARN="!!"; S_INFO="--"; S_STEP=">>"; S_SKIP="--" ;;
    esac
}
nerl__init_colors

# Re-evaluate colors (call after parsing --no-color).
nerl_disable_color() { NO_COLOR=1; FORCE_COLOR=; nerl__init_colors; }

# ----------------------------------------------------------------------------
# Logging
# ----------------------------------------------------------------------------
nerl__prefix() { printf '%s[%s]%s' "$C_BOLD$C_BLUE" "$NERLNET_COMPONENT" "$C_RESET"; }

# NERLNET_LOG_FILE=<file>: also append every info/ok/warn/error line (without
# colors, with a timestamp) to that file. Unset in dry-run mode (writes nothing).
nerl__logf()
{
    [ -n "${NERLNET_LOG_FILE:-}" ] || return 0
    printf '%s %-5s %s\n' "$(date '+%Y-%m-%dT%H:%M:%S')" "$1" "$2" \
        | sed $'s/\033\\[[0-9;]*m//g' >> "$NERLNET_LOG_FILE" 2>/dev/null || true
}

nerl_info()  { printf '%s %s\n' "$(nerl__prefix)" "$*"; nerl__logf info "$*"; }
nerl_ok()    { printf '%s %s%s%s %s\n' "$(nerl__prefix)" "$C_GREEN" "$S_OK" "$C_RESET" "$*"; nerl__logf ok "$*"; }
nerl_warn()  { printf '%s %s%s warning:%s %s\n' "$(nerl__prefix)" "$C_YELLOW$C_BOLD" "$S_WARN" "$C_RESET" "$*" >&2; nerl__logf warn "$*"; }
nerl_error() { printf '%s %s%s error:%s %s\n' "$(nerl__prefix)" "$C_RED$C_BOLD" "$S_ERR" "$C_RESET" "$*" >&2; nerl__logf error "$*"; }
nerl_hint()  { printf '%s   %s↳ %s%s\n' "$(nerl__prefix)" "$C_CYAN" "$*" "$C_RESET" >&2; }
nerl_debug() { if [ "$NERLNET_VERBOSE" = 1 ]; then printf '%s %s%s%s\n' "$(nerl__prefix)" "$C_DIM" "$*" "$C_RESET" >&2; fi; }
nerl_note()  { printf '%s   %s%s%s\n' "$(nerl__prefix)" "$C_DIM" "$*" "$C_RESET"; }

# nerl_kv KEY VALUE  - aligned key/value line (environment summaries).
nerl_kv() { printf '  %s%-15s%s %s\n' "$C_BOLD" "$1" "$C_RESET" "$2"; }

nerl_banner()
{
    local title="$1"
    local line="------------------------------------------------------------"
    printf '%s%s%s\n' "$C_MAGENTA" "$line" "$C_RESET"
    printf '%s  %s%s\n' "$C_BOLD$C_MAGENTA" "$title" "$C_RESET"
    printf '%s%s%s\n' "$C_MAGENTA" "$line" "$C_RESET"
}

# nerl_die MESSAGE [HINT...]  - print an actionable error and exit 1.
# Set NERL_EXIT_CODE to change the exit status.
nerl_die()
{
    local msg="$1"; shift || true
    nerl_error "$msg"
    local h
    for h in "$@"; do nerl_hint "$h"; done
    exit "${NERL_EXIT_CODE:-1}"
}

# Format a duration given in seconds: 75 -> "1m 15s".
nerl_fmt_duration()
{
    local s="${1:-0}"
    if [ "$s" -ge 3600 ]; then printf '%dh %dm %ds' $((s/3600)) $((s%3600/60)) $((s%60))
    elif [ "$s" -ge 60 ]; then printf '%dm %ds' $((s/60)) $((s%60))
    else printf '%ds' "$s"; fi
}

# ----------------------------------------------------------------------------
# Steps (headers + elapsed time + final summary)
# ----------------------------------------------------------------------------
NERL_STEP_NAMES=()
NERL_STEP_STATUS=()
NERL_STEP_TIMES=()
NERL_CUR_STEP=""
NERL_CUR_STEP_START=0
NERL_STEP_INDEX=0
NERL_STEP_TOTAL="${NERL_STEP_TOTAL:-}"

nerl_step()
{
    nerl__step_close "ok"
    NERL_STEP_INDEX=$((NERL_STEP_INDEX + 1))
    NERL_CUR_STEP="$1"
    NERL_CUR_STEP_START=$SECONDS
    local counter="$NERL_STEP_INDEX"
    if [ -n "$NERL_STEP_TOTAL" ]; then counter="$NERL_STEP_INDEX/$NERL_STEP_TOTAL"; fi
    printf '\n%s %s%s Step %s: %s%s\n' "$(nerl__prefix)" "$C_BOLD$C_CYAN" "$S_STEP" "$counter" "$1" "$C_RESET"
}

# Close the current step. Status: ok | unchanged | skipped | failed | warn
# (in dry-run mode "ok"/"unchanged" are reported as "dry-run": nothing was changed).
nerl_step_done()
{
    nerl__step_close "${1:-ok}"
}

nerl__step_close()
{
    local status="$1"
    if [ -z "$NERL_CUR_STEP" ]; then return 0; fi
    local took=$((SECONDS - NERL_CUR_STEP_START))
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        case "$status" in ok|unchanged) status="dry-run" ;; esac
    fi
    NERL_STEP_NAMES[${#NERL_STEP_NAMES[@]}]="$NERL_CUR_STEP"
    NERL_STEP_STATUS[${#NERL_STEP_STATUS[@]}]="$status"
    NERL_STEP_TIMES[${#NERL_STEP_TIMES[@]}]="$took"
    case "$status" in
        ok)      nerl_ok "$NERL_CUR_STEP ${C_DIM}($(nerl_fmt_duration "$took"))${C_RESET}" ;;
        unchanged) nerl_ok "$NERL_CUR_STEP ${C_DIM}(unchanged)${C_RESET}" ;;
        dry-run) nerl_info "${C_DIM}$S_SKIP $NERL_CUR_STEP: planned (dry-run, nothing changed)${C_RESET}" ;;
        skipped) nerl_info "${C_DIM}$S_SKIP $NERL_CUR_STEP skipped${C_RESET}" ;;
        warn)    nerl_warn "$NERL_CUR_STEP finished with warnings ($(nerl_fmt_duration "$took"))" ;;
        failed)  nerl_error "$NERL_CUR_STEP failed after $(nerl_fmt_duration "$took")" ;;
    esac
    NERL_CUR_STEP=""
}

# Print a table of all steps and the total elapsed time.
nerl_print_summary()
{
    local title="${1:-Summary}"
    local n=${#NERL_STEP_NAMES[@]}
    [ "$n" -eq 0 ] && return 0
    printf '\n%s%s%s\n' "$C_BOLD" "$title" "$C_RESET"
    local i sym color
    i=0
    while [ "$i" -lt "$n" ]; do
        case "${NERL_STEP_STATUS[$i]}" in
            ok|unchanged) sym="$S_OK"; color="$C_GREEN" ;;
            skipped|dry-run) sym="$S_SKIP"; color="$C_DIM" ;;
            warn)    sym="$S_WARN"; color="$C_YELLOW" ;;
            *)       sym="$S_ERR";  color="$C_RED" ;;
        esac
        local note
        case "${NERL_STEP_STATUS[$i]}" in
            unchanged|skipped|dry-run) note="${NERL_STEP_STATUS[$i]}" ;;
            *) note="$(nerl_fmt_duration "${NERL_STEP_TIMES[$i]}")" ;;
        esac
        printf '  %s%s%s %-44s %s%10s%s\n' "$color" "$sym" "$C_RESET" "${NERL_STEP_NAMES[$i]}" \
            "$C_DIM" "$note" "$C_RESET"
        i=$((i + 1))
    done
    printf '  %sTotal: %s%s\n' "$C_DIM" "$(nerl_fmt_duration $((SECONDS - NERLNET_SCRIPT_START)))" "$C_RESET"
}

