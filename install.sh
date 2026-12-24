#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# install.sh - install Nerlnet with one line on macOS, Debian or Ubuntu:
#
#   curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash
#   curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash -s -- --yes --infra onnx
#
# It clones Nerlnet (with its submodules) into ~/NErlNet - or updates an existing
# clone without touching local changes - at the latest release, runs the guided
# installer ./NerlnetInstall.sh, then 'nerlnet doctor'. Nerlnet installs per user
# (~/.local, ~/.nerlnet); the only step that may use sudo is installing missing
# Debian/Ubuntu packages, and only after you confirm it in the terminal.
# No telemetry: the only network calls are GitHub (latest release tag, git clone)
# and the downloads of the installer itself.
#
# Options of this script (everything else is passed to NerlnetInstall.sh):
#   --dir DIR         where to clone (default: $NERLNET_DIR or ~/NErlNet)
#   --version TAG     a release, e.g. v1.7.2 (default: the latest release)
#   --branch NAME     a branch instead of a release, e.g. master
#   --repo URL        git URL to clone (default: $NERLNET_REPO_URL or the GitHub repository)
#   --no-doctor       do not run 'nerlnet doctor' at the end
#   -n, --dry-run     show what would be done; also passed to the installer
#   -h, --help        show this help
#
# The whole script is inside main(), called on the last line: a partially
# downloaded copy does nothing.
# -----------------------------------------------------------------------------

if [ -z "${BASH_VERSION:-}" ]; then
    echo "install.sh: please run it with bash:  curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash" >&2
    exit 1
fi

nerlnet_bootstrap_main()
{
    set -euo pipefail

    local DEFAULT_REPO="https://github.com/leondavi/NErlNet.git"
    local RELEASES_API="${NERLNET_RELEASES_API:-https://api.github.com/repos/leondavi/NErlNet/releases/latest}"
    local repo="${NERLNET_REPO_URL:-$DEFAULT_REPO}"
    local dir="${NERLNET_DIR:-$HOME/NErlNet}"
    local ref="" ref_kind="" doctor=1 dry=0 assume_yes=0 allow_root=0
    local fwd=()

    # ---- output -------------------------------------------------------------
    local B="" D="" G="" Y="" R="" C="" X=""
    if [ -t 1 ] && [ -z "${NO_COLOR:-}" ] && [ "${TERM:-dumb}" != dumb ]; then
        B=$'\033[1m'; D=$'\033[2m'; G=$'\033[32m'; Y=$'\033[33m'; R=$'\033[31m'; C=$'\033[36m'; X=$'\033[0m'
    fi
    say()  { printf '%s[nerlnet]%s %s\n' "$B$C" "$X" "$*"; }
    ok()   { printf '%s[nerlnet]%s %s✔%s %s\n' "$B$C" "$X" "$G" "$X" "$*"; }
    warn() { printf '%s[nerlnet]%s %swarning:%s %s\n' "$B$C" "$X" "$Y$B" "$X" "$*" >&2; }
    die()  { local rc="$1"; shift; printf '%s[nerlnet]%s %serror:%s %s\n' "$B$C" "$X" "$R$B" "$X" "$1" >&2; shift
             local h; for h in "$@"; do printf '%s[nerlnet]%s   %s↳ %s%s\n' "$B$C" "$X" "$C" "$h" "$X" >&2; done; exit "$rc"; }
    show_cmd() { printf '\n    %s\n\n' "$*"; }
    have() { command -v "$1" >/dev/null 2>&1; }

    usage()
    {
        cat <<'EOF'
Usage: curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash -s -- [OPTIONS]

  --dir DIR         where to clone (default: ~/NErlNet)
  --version TAG     a release, e.g. v1.7.2 (default: the latest release)
  --branch NAME     a branch instead of a release, e.g. master
  --repo URL        git URL to clone
  --no-doctor       do not run 'nerlnet doctor' at the end
  -n, --dry-run     show what would be done (also passed to NerlnetInstall.sh)
  -h, --help        this help
Any other option goes to NerlnetInstall.sh, e.g. --yes, --infra torch|onnx|all, --no-apps,
--modify-path yes|no (see ./NerlnetInstall.sh --help).
EOF
    }

    # ---- arguments ----------------------------------------------------------
    while [ $# -gt 0 ]; do
        case "$1" in
            --dir) [ $# -ge 2 ] || die 1 "--dir needs a directory"; dir="$2"; shift ;;
            --dir=*) dir="${1#*=}" ;;
            --version) [ $# -ge 2 ] || die 1 "--version needs a tag (e.g. v1.7.2)"; ref="$2"; ref_kind=tag; shift ;;
            --version=*) ref="${1#*=}"; ref_kind=tag ;;
            --branch) [ $# -ge 2 ] || die 1 "--branch needs a name"; ref="$2"; ref_kind=branch; shift ;;
            --branch=*) ref="${1#*=}"; ref_kind=branch ;;
            --repo) [ $# -ge 2 ] || die 1 "--repo needs a URL"; repo="$2"; shift ;;
            --repo=*) repo="${1#*=}" ;;
            --no-doctor) doctor=0 ;;
            -n|--dry-run) dry=1; fwd[${#fwd[@]}]="--dry-run" ;;
            -h|--help) usage; return 0 ;;
            --) shift; while [ $# -gt 0 ]; do fwd[${#fwd[@]}]="$1"; shift; done; break ;;
            *)
                case "$1" in
                    -y|--yes) assume_yes=1 ;;
                    --allow-root) allow_root=1 ;;
                esac
                fwd[${#fwd[@]}]="$1" ;;
        esac
        shift
    done
    if [ "$ref_kind" = tag ]; then
        case "$ref" in [0-9]*) ref="v$ref" ;; esac
    fi
    # shellcheck disable=SC2088  # a literal "~/" passed in quotes
    case "$dir" in "~") dir="$HOME" ;; "~/"*) dir="$HOME/${dir#\~/}" ;; esac
    case "$dir" in /*) ;; *) dir="$PWD/$dir" ;; esac

    # A terminal for questions, even when this script arrives through a pipe.
    local tty_ok=0
    if [ -t 0 ]; then tty_ok=1
    elif [ "${NERLNET_BOOTSTRAP_NO_TTY:-0}" != 1 ] && [ -r /dev/tty ] && [ -w /dev/tty ] && ( : </dev/tty ) 2>/dev/null; then tty_ok=2; fi
    ask_yes() {   # ask_yes QUESTION -> 0 for yes (default yes)
        local reply=""
        if [ "$tty_ok" = 1 ]; then printf '%s[nerlnet]%s %s%s%s [Y/n] ' "$B$C" "$X" "$B" "$1" "$X"; read -r reply || reply=""
        else printf '%s[nerlnet]%s %s%s%s [Y/n] ' "$B$C" "$X" "$B" "$1" "$X" >/dev/tty; read -r reply </dev/tty || reply=""; fi
        case "$reply" in ""|[Yy]|[Yy][Ee][Ss]) return 0 ;; *) return 1 ;; esac
    }

    printf '%s%s%s\n' "$B" "Nerlnet - one-line installer" "$X"

    # ---- platform -----------------------------------------------------------
    local kernel os_name="" family=""
    kernel="${NERLNET_UNAME_S:-$(uname -s 2>/dev/null || echo unknown)}"
    case "$kernel" in
        Darwin)
            family=macos
            os_name="macOS ${NERLNET_MACOS_VERSION:-$(sw_vers -productVersion 2>/dev/null || echo)} ($(uname -m 2>/dev/null))" ;;
        Linux)
            local osr="${NERLNET_OS_RELEASE:-/etc/os-release}" id="" like="" pretty=""
            # shellcheck disable=SC1090
            if [ -r "$osr" ]; then
                id="$(. "$osr" 2>/dev/null && printf '%s' "${ID:-}")"
                like="$(. "$osr" 2>/dev/null && printf '%s' "${ID_LIKE:-}")"
                pretty="$(. "$osr" 2>/dev/null && printf '%s' "${PRETTY_NAME:-}")"
            fi
            case " $id $like " in
                *" ubuntu "*|*" debian "*|*" raspbian "*) family=apt; os_name="${pretty:-$id} ($(uname -m 2>/dev/null))" ;;
            esac ;;
    esac
    if [ -z "$family" ]; then
        die 1 "this one-line installer supports macOS, Debian and Ubuntu (found: ${pretty:-$kernel})" \
            "Other Linux distributions work too, with a manual install:" \
            "  git clone --recurse-submodules $DEFAULT_REPO && cd NErlNet && ./NerlnetInstall.sh" \
            "The installer prints the package command for your distribution. Guide: https://leondavi.github.io/NErlNet/get-started.html"
    fi
    if [ "$(id -u)" -eq 0 ] && [ "$allow_root" != 1 ] && [ -z "${RUNNING_IN_DOCKER:-}" ] && [ ! -f /.dockerenv ]; then
        die 1 "please run the installer as your own user, not as root or with sudo" \
            "Nerlnet installs into your home directory and never needs root (it asks before the one apt-get step that does)." \
            "Run: curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash"
    fi

    # ---- git ----------------------------------------------------------------
    local need_git=0
    if [ "$family" = macos ]; then
        if ! xcode-select -p >/dev/null 2>&1 && [ "${NERLNET_SKIP_XCODE_CHECK:-0}" != 1 ]; then
            die 2 "the Xcode Command Line Tools (compiler, git) are needed first" \
                "Install them with:  xcode-select --install" \
                "then run this installer again."
        fi
        have git || need_git=1
        if [ "$need_git" = 1 ]; then
            die 2 "git was not found" "Install it with:  xcode-select --install   (or: brew install git), then run this installer again."
        fi
    else
        have git || need_git=1
    fi

    # ---- the release / branch -----------------------------------------------
    if [ -z "$ref" ]; then
        if [ "$repo" = "$DEFAULT_REPO" ] || [ -n "${NERLNET_RELEASES_API:-}" ]; then
            local api_out=""
            api_out="$(curl -fsSL --max-time 15 -H 'Accept: application/vnd.github+json' "$RELEASES_API" 2>/dev/null || true)"
            ref="$(printf '%s\n' "$api_out" | sed -n 's/^[[:space:]]*"tag_name"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' | head -n 1)"
        fi
        if [ -n "$ref" ]; then ref_kind=tag
        else ref="master"; ref_kind=branch
            if [ "$repo" = "$DEFAULT_REPO" ]; then warn "could not ask GitHub for the latest release - using the master branch"; fi
        fi
    fi

    # ---- the plan -----------------------------------------------------------
    local state="clone"
    if [ -e "$dir" ]; then
        if [ -d "$dir/.git" ] || git -C "$dir" rev-parse --git-dir >/dev/null 2>&1; then state="update"
        elif [ -d "$dir" ] && [ -z "$(ls -A "$dir" 2>/dev/null)" ]; then state="clone"
        else die 1 "$dir exists and is not a git clone of Nerlnet" "Choose another directory: --dir DIR (or move $dir away)"; fi
    fi
    printf '\n%sThis will:%s\n' "$B" "$X"
    printf '  1. %s\n' "check the system: $os_name"
    if [ "$need_git" = 1 ]; then printf '  %s\n' "   install git (asks before running sudo apt-get)"; fi
    if [ "$state" = clone ]; then
        printf '  2. clone Nerlnet %s %s (with submodules) into %s\n' "$ref_kind" "$ref" "$dir"
    else
        printf '  2. update the existing clone %s to %s %s (local changes are never overwritten)\n' "$dir" "$ref_kind" "$ref"
    fi
    printf '  3. run the guided installer: ./NerlnetInstall.sh install%s\n' "$( [ ${#fwd[@]} -gt 0 ] && printf ' %s' "${fwd[@]}")"
    printf '     %s(detects your hardware, recommends libtorch / ONNX Runtime builds, installs into ~/.local)%s\n' "$D" "$X"
    if [ "$doctor" = 1 ] && [ "$dry" != 1 ]; then printf '  4. check the result: nerlnet doctor\n'; fi
    printf '  %sSource: %s%s\n\n' "$D" "$repo" "$X"

    # ---- install git (Debian/Ubuntu) ------------------------------------------
    if [ "$need_git" = 1 ]; then
        local gitcmd="sudo apt-get update && sudo apt-get install -y git ca-certificates"
        [ "$(id -u)" -eq 0 ] && gitcmd="apt-get update && apt-get install -y git ca-certificates"
        if [ "$dry" = 1 ]; then say "[dry-run] would install git: $gitcmd"
        elif [ "$tty_ok" != 0 ] && { [ "$assume_yes" = 1 ] || ask_yes "git is missing. Install it with: $gitcmd ?"; }; then
            say "Installing git (sudo asks for your password):"
            show_cmd "$gitcmd"
            # shellcheck disable=SC2024  # stdin of sudo from the terminal (password prompt)
            if [ "$(id -u)" -eq 0 ]; then apt-get update && apt-get install -y git ca-certificates
            elif [ "$tty_ok" = 2 ]; then sudo apt-get update </dev/tty && sudo apt-get install -y git ca-certificates </dev/tty
            else sudo apt-get update && sudo apt-get install -y git ca-certificates; fi
            have git || die 2 "git is still missing after apt-get"
        else
            say "git is needed. Install it with this command, then run the installer again:"
            show_cmd "$gitcmd"
            exit 2
        fi
    fi

    # ---- clone or update ------------------------------------------------------
    if [ "$dry" = 1 ]; then
        if [ "$state" = clone ]; then say "[dry-run] git clone --recurse-submodules --branch $ref $repo $dir"
        else say "[dry-run] git -C $dir fetch --tags origin && git -C $dir checkout $ref"; fi
    elif [ "$state" = clone ]; then
        say "Cloning Nerlnet $ref ..."
        mkdir -p "$(dirname "$dir")"
        git clone --recurse-submodules --branch "$ref" "$repo" "$dir" \
            || die 1 "git clone failed" "Check the network, or choose a release with --version / a branch with --branch"
        ok "cloned into $dir"
    else
        [ -f "$dir/NerlnetInstall.sh" ] || die 1 "$dir is a git clone, but not of Nerlnet (no NerlnetInstall.sh)" "Choose another directory: --dir DIR"
        local dirty origin
        dirty="$(git -C "$dir" status --porcelain --untracked-files=no 2>/dev/null || true)"
        origin="$(git -C "$dir" remote get-url origin 2>/dev/null || true)"
        if [ -n "$origin" ] && [ "$origin" != "$repo" ] && [ "${origin%.git}" != "${repo%.git}" ]; then
            warn "the clone's origin is $origin (not $repo) - updating from its origin"
        fi
        if [ -n "$dirty" ]; then
            warn "$dir has local changes - not updating it (nothing is overwritten); installing it as it is"
        else
            say "Updating $dir to $ref_kind $ref ..."
            if git -C "$dir" fetch --tags origin; then
                if [ "$ref_kind" = tag ]; then
                    git -C "$dir" checkout -q "$ref" 2>/dev/null \
                        || warn "could not check out $ref - keeping $(git -C "$dir" rev-parse --abbrev-ref HEAD 2>/dev/null)"
                else
                    if git -C "$dir" checkout -q "$ref" 2>/dev/null; then
                        git -C "$dir" merge -q --ff-only "origin/$ref" 2>/dev/null \
                            || warn "$ref cannot be fast-forwarded to origin/$ref (local commits?) - keeping it as it is"
                    else
                        warn "could not check out $ref - keeping the current branch"
                    fi
                fi
                git -C "$dir" submodule update --init --recursive || warn "git submodule update failed"
                ok "updated $dir ($(git -C "$dir" describe --tags --always 2>/dev/null || echo "$ref"))"
            else
                warn "git fetch failed (offline?) - installing the clone as it is"
            fi
        fi
    fi

    # ---- the guided installer -------------------------------------------------
    if [ "$dry" = 1 ] && [ ! -x "$dir/NerlnetInstall.sh" ]; then
        say "[dry-run] then: cd $dir && ./NerlnetInstall.sh install${fwd[*]:+ ${fwd[*]}}"
        say "Dry run finished - nothing was changed."
        return 0
    fi
    [ -x "$dir/NerlnetInstall.sh" ] || die 1 "$dir/NerlnetInstall.sh is missing"
    say "Starting the guided installer in $dir"
    local rc=0
    cd "$dir"
    if [ "$doctor" = 1 ]; then NERLNET_INSTALL_NO_DOCTOR=1; export NERLNET_INSTALL_NO_DOCTOR; fi
    if [ "$tty_ok" = 2 ]; then
        ./NerlnetInstall.sh install ${fwd[@]+"${fwd[@]}"} </dev/tty || rc=$?
    else
        ./NerlnetInstall.sh install ${fwd[@]+"${fwd[@]}"} || rc=$?
    fi
    if [ "$rc" -ne 0 ]; then
        case "$rc" in
            2) say "Install the system packages shown above, then run the same one-line command again (it continues where it stopped)." ;;
            130) say "Interrupted. Run the same command again to continue." ;;
            *) say "The installer stopped (exit $rc). Fix the error above and run the same command again - finished steps are skipped." ;;
        esac
        exit "$rc"
    fi
    [ "$dry" = 1 ] && return 0

    # ---- doctor ---------------------------------------------------------------
    if [ "$doctor" = 1 ] && [ -x "$dir/bin/nerlnet" ]; then
        # the doctor checks the build directory the installer used
        local dargs=(doctor) i=0 a
        while [ "$i" -lt ${#fwd[@]} ]; do
            a="${fwd[$i]}"
            case "$a" in
                --build-dir) dargs[${#dargs[@]}]="--build-dir"; dargs[${#dargs[@]}]="${fwd[$((i + 1))]:-}"; i=$((i + 1)) ;;
                --build-dir=*|--prefix|--prefix=*) dargs[${#dargs[@]}]="$a"
                    if [ "$a" = --prefix ]; then dargs[${#dargs[@]}]="${fwd[$((i + 1))]:-}"; i=$((i + 1)); fi ;;
            esac
            i=$((i + 1))
        done
        printf '\n'
        say "Checking the installation (nerlnet ${dargs[*]}):"
        if ! "$dir/bin/nerlnet" "${dargs[@]}"; then
            warn "nerlnet doctor reported problems - each one above comes with a fix command"
            exit 3
        fi
    fi
    printf '\n'
    ok "${B}Nerlnet is ready.${X} Checkout: $dir   Update later with: nerlnet upgrade"
    say "First steps: https://leondavi.github.io/NErlNet/get-started.html"
}

nerlnet_bootstrap_main "$@"
