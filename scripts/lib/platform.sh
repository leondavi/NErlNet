# shellcheck shell=bash
# -----------------------------------------------------------------------------
# platform.sh - OS/arch detection and portable replacements for GNU/BSD differences.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------

# ----------------------------------------------------------------------------
# Platform detection
# ----------------------------------------------------------------------------
nerl_have() { command -v "$1" >/dev/null 2>&1; }

nerl_lower() { printf '%s' "$1" | tr '[:upper:]' '[:lower:]'; }

# NERLNET_UNAME_S / NERLNET_UNAME_M override uname -s / -m (tests of the hardware
# detection and of the per-platform recommendations; never needed otherwise).
NERL_KERNEL="${NERLNET_UNAME_S:-$(uname -s 2>/dev/null || echo unknown)}"
NERL_ARCH="${NERLNET_UNAME_M:-$(uname -m 2>/dev/null || echo unknown)}"
case "$NERL_KERNEL" in
    Darwin) NERL_OS="macos" ;;
    Linux)  NERL_OS="linux" ;;
    *)      NERL_OS="$(nerl_lower "$NERL_KERNEL")" ;;
esac

nerl_is_macos() { [ "$NERL_OS" = "macos" ]; }
nerl_is_linux() { [ "$NERL_OS" = "linux" ]; }
nerl_in_docker() { [ -n "${RUNNING_IN_DOCKER:-}" ] || [ -f /.dockerenv ]; }

# Linux distribution id (ubuntu, debian, raspbian, fedora...) or "macos".
nerl_distro_id()
{
    local osr="${NERLNET_OS_RELEASE:-/etc/os-release}"
    if nerl_is_macos; then echo "macos"; return; fi
    if [ -r "$osr" ]; then
        # shellcheck disable=SC1090
        ( . "$osr" && echo "${ID:-unknown}" )
    else
        echo "unknown"
    fi
}

# Package-manager family from /etc/os-release ID / ID_LIKE:
# apt (debian, ubuntu, raspbian...) | dnf (fedora, rhel, rocky, alma, centos) |
# pacman (arch, manjaro, endeavouros) | zypper (opensuse, sles) | brew (macOS) | unknown
nerl_distro_family()
{
    if nerl_is_macos; then echo "brew"; return; fi
    local id="" like="" w osr="${NERLNET_OS_RELEASE:-/etc/os-release}"
    if [ -r "$osr" ]; then
        # shellcheck disable=SC1090
        id="$( . "$osr" && echo "${ID:-}")"
        # shellcheck disable=SC1090
        like="$( . "$osr" && echo "${ID_LIKE:-}")"
    fi
    for w in $id $like; do
        case "$(nerl_lower "$w")" in
            debian|ubuntu|raspbian|linuxmint|pop|elementary|kali|neon) echo apt; return ;;
            fedora|rhel|centos|rocky|almalinux|alma|ol|amzn) echo dnf; return ;;
            arch|manjaro|endeavouros|garuda|artix) echo pacman; return ;;
            opensuse*|suse|sles|sled) echo zypper; return ;;
        esac
    done
    if nerl_have apt-get; then echo apt
    elif nerl_have dnf; then echo dnf
    elif nerl_have pacman; then echo pacman
    elif nerl_have zypper; then echo zypper
    else echo unknown; fi
}

# VERSION_ID from /etc/os-release (e.g. 22.04), empty when unknown.
nerl_distro_version()
{
    local osr="${NERLNET_OS_RELEASE:-/etc/os-release}"
    [ -r "$osr" ] || return 0
    # shellcheck disable=SC1090
    ( . "$osr" && echo "${VERSION_ID:-}" )
}

nerl_os_pretty()
{
    local osr="${NERLNET_OS_RELEASE:-/etc/os-release}"
    if nerl_is_macos; then
        printf 'macOS %s' "${NERLNET_MACOS_VERSION:-$(sw_vers -productVersion 2>/dev/null || echo '?')}"
    elif [ -r "$osr" ]; then
        # shellcheck disable=SC1090
        ( . "$osr" && printf '%s' "${PRETTY_NAME:-${NAME:-Linux}}" )
    else
        printf '%s' "$NERL_KERNEL"
    fi
}

# True on Raspberry Pi OS / Raspberry Pi hardware.
nerl_is_raspi()
{
    local osr="${NERLNET_OS_RELEASE:-/etc/os-release}" model="${NERLNET_SYSFS_ROOT:-}/proc/device-tree/model"
    nerl_is_linux || return 1
    if [ -r "$osr" ] && grep -qi raspbian "$osr" 2>/dev/null; then return 0; fi
    if [ -r "$model" ] && grep -qi "raspberry pi" "$model" 2>/dev/null; then return 0; fi
    return 1
}

# Number of online CPUs (portable).
nerl_nproc()
{
    local n=""
    n="$(getconf _NPROCESSORS_ONLN 2>/dev/null || true)"
    [ -z "$n" ] && n="$(nproc 2>/dev/null || true)"
    [ -z "$n" ] && n="$(sysctl -n hw.ncpu 2>/dev/null || true)"
    case "$n" in ''|*[!0-9]*) n=4 ;; esac
    [ "$n" -lt 1 ] && n=1
    echo "$n"
}

# Default parallel jobs: CPUs, but 1 on 32-bit ARM boards with little memory.
nerl_default_jobs()
{
    case "$NERL_ARCH" in
        armv6l|armv7l) echo 1 ;;
        *) nerl_nproc ;;
    esac
}

# Physical path of a file or directory (portable replacement for readlink -f).
nerl_realpath()
{
    local p="$1" dir base target n=0
    # Follow a chain of symlinks on the last component.
    while [ -L "$p" ] && [ "$n" -lt 40 ]; do
        target="$(readlink "$p")"
        case "$target" in
            /*) p="$target" ;;
            *)  p="$(dirname "$p")/$target" ;;
        esac
        n=$((n + 1))
    done
    if [ -d "$p" ]; then
        (cd -P "$p" 2>/dev/null && pwd)
    else
        dir="$(dirname "$p")"; base="$(basename "$p")"
        if [ -d "$dir" ]; then
            printf '%s/%s\n' "$(cd -P "$dir" && pwd)" "$base"
        else
            printf '%s\n' "$p"
        fi
    fi
}

# nerl_version_ge A B - true when version A >= version B (numeric dot-separated).
nerl_version_ge()
{
    awk -v a="$1" -v b="$2" 'BEGIN {
        na = split(a, x, /[^0-9]+/); nb = split(b, y, /[^0-9]+/);
        n = (na > nb) ? na : nb;
        for (i = 1; i <= n; i++) {
            xi = (i in x && x[i] != "") ? x[i] + 0 : 0;
            yi = (i in y && y[i] != "") ? y[i] + 0 : 0;
            if (xi > yi) exit 0;
            if (xi < yi) exit 1;
        }
        exit 0
    }'
}

# Validate a positive integer.
nerl_is_uint() { case "$1" in ''|*[!0-9]*) return 1 ;; *) return 0 ;; esac; }

# Normalise a boolean-ish value to ON/OFF; returns 1 on invalid input.
nerl_onoff()
{
    case "$(nerl_lower "$1")" in
        on|yes|true|1|y) echo ON ;;
        off|no|false|0|n) echo OFF ;;
        *) return 1 ;;
    esac
}

# sha256 of a file (sha256sum / shasum / openssl fallbacks).
nerl_sha256()
{
    if nerl_have sha256sum; then sha256sum "$1" | awk '{print $1}'
    elif nerl_have shasum; then shasum -a 256 "$1" | awk '{print $1}'
    elif nerl_have openssl; then openssl dgst -sha256 "$1" | awk '{print $NF}'
    else python3 -c 'import hashlib,sys;print(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest())' "$1"
    fi
}

# Replace every occurrence of a fixed string in a file without `sed -i`
# (which differs between GNU and BSD). Usage: nerl_replace_in_file FILE FROM TO
nerl_replace_in_file()
{
    local file="$1" from="$2" to="$3" tmp
    tmp="$(mktemp "${file}.XXXXXX")"
    awk -v from="$from" -v to="$to" '{
        out = ""; line = $0;
        while ((i = index(line, from)) > 0) { out = out substr(line, 1, i - 1) to; line = substr(line, i + length(from)); }
        print out line
    }' "$file" > "$tmp" && mv "$tmp" "$file"
}

# Make sure a file ends with a newline (portable `sed -i '$a\'`).
nerl_ensure_trailing_newline()
{
    local file="$1"
    if [ -s "$file" ] && [ -n "$(tail -c 1 "$file")" ]; then
        printf '\n' >> "$file"
    fi
}

# Download URL to FILE using curl (preferred) or wget.
nerl_download()
{
    local url="$1" out="$2"
    if nerl_have curl; then
        nerl_run curl -fL --retry 3 --retry-delay 2 --connect-timeout 20 -o "$out" "$url"
    elif nerl_have wget; then
        nerl_run wget -q --show-progress -O "$out" "$url"
    else
        nerl_die "neither curl nor wget is available to download $url" \
            "$(nerl_pkg_hint "curl" "curl")"
    fi
}

# Primary IPv4 address of this machine (no loopback). NERLNET_DEVICE_IP overrides.
nerl_device_ip()
{
    if [ -n "${NERLNET_DEVICE_IP:-}" ]; then echo "$NERLNET_DEVICE_IP"; return 0; fi
    local ip="" iface=""
    if nerl_is_macos; then
        iface="$(route -n get default 2>/dev/null | awk '/interface:/{print $2; exit}')"
        [ -n "$iface" ] && ip="$(ipconfig getifaddr "$iface" 2>/dev/null || true)"
        if [ -z "$ip" ]; then
            ip="$(ifconfig 2>/dev/null | awk '/inet /{ if ($2 != "127.0.0.1") { print $2; exit } }')"
        fi
    else
        if nerl_have ip; then
            ip="$(ip -4 route get 1.1.1.1 2>/dev/null | awk '{for (i = 1; i < NF; i++) if ($i == "src") { print $(i+1); exit }}')"
            if [ -z "$ip" ]; then
                ip="$(ip -4 addr show 2>/dev/null | awk '/inet /{ split($2, a, "/"); if (a[1] != "127.0.0.1") { print a[1]; exit } }')"
            fi
        fi
        if [ -z "$ip" ] && nerl_have hostname; then
            ip="$(hostname -I 2>/dev/null | awk '{print $1}')"
        fi
        if [ -z "$ip" ] && nerl_have ifconfig; then
            ip="$(ifconfig 2>/dev/null | awk '/inet /{ sub("addr:", "", $2); if ($2 != "127.0.0.1") { print $2; exit } }')"
        fi
    fi
    [ -n "$ip" ] || return 1
    echo "$ip"
}

# True if a socket LISTENs on TCP PORT. The TIME_WAIT sockets a stopped node
# leaves behind for ~30 s do not count: the node binds with SO_REUSEADDR.
# ss (Linux, every user's sockets) or lsof (own processes); then a connect to
# 127.0.0.1 and a bind with SO_REUSEADDR (python3) for listeners they miss.
nerl_port_in_use()
{
    local port="$1" py
    if nerl_have ss; then
        ss -ltn "( sport = :$port )" 2>/dev/null | awk 'NR > 1 { found = 1 } END { exit found ? 0 : 1 }' && return 0
    elif nerl_have lsof; then
        lsof -nP -iTCP:"$port" -sTCP:LISTEN >/dev/null 2>&1 && return 0
    fi
    py="$(nerl_find_python 2>/dev/null || true)"
    [ -n "$py" ] || return 1
    "$py" - "$port" <<'PY' >/dev/null 2>&1
import socket, sys
port = int(sys.argv[1])
busy = False
c = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
c.settimeout(0.3)
try:
    busy = c.connect_ex(("127.0.0.1", port)) == 0
finally:
    c.close()
if not busy:
    s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)  # TIME_WAIT sockets do not block the bind
    try:
        s.bind(("0.0.0.0", port))
    except OSError:
        busy = True
    finally:
        s.close()
sys.exit(0 if busy else 1)
PY
}

# Describe the process listening on PORT (best effort).
nerl_port_owner()
{
    if nerl_have lsof; then
        lsof -nP -iTCP:"$1" -sTCP:LISTEN 2>/dev/null | awk 'NR == 2 { print $1 " (pid " $2 ")" }'
    fi
}

# ----------------------------------------------------------------------------
# Package-manager hints
# ----------------------------------------------------------------------------
# nerl_pkg_hint "<apt packages>" "<brew packages>" ["<dnf/pacman/zypper packages>"]
# Prints the command a user would run (the installer itself never runs sudo).
nerl_pkg_hint()
{
    local apt_pkgs="$1" brew_pkgs="${2:-$1}" dnf_pkgs="${3:-$1}"
    case "$(nerl_distro_family)" in
        brew)
            if nerl_have brew; then echo "brew install $brew_pkgs"
            else echo "Install Homebrew (https://brew.sh), then: brew install $brew_pkgs"; fi ;;
        apt)    echo "sudo apt-get install -y $apt_pkgs" ;;
        dnf)    echo "sudo dnf install -y $dnf_pkgs" ;;
        pacman) echo "sudo pacman -S --needed $dnf_pkgs" ;;
        zypper) echo "sudo zypper install -y $dnf_pkgs" ;;
        *)      echo "Install with your package manager: $apt_pkgs" ;;
    esac
}

# nerl_require CMD "<apt pkgs>" "<brew pkgs>" [WHY] - die with a hint if CMD missing.
nerl_require()
{
    local cmd="$1" apt_pkgs="${2:-$1}" brew_pkgs="${3:-${2:-$1}}" why="${4:-}"
    nerl_have "$cmd" && return 0
    local msg="'$cmd' is required but was not found in PATH"
    [ -n "$why" ] && msg="$msg ($why)"
    nerl_die "$msg" "$(nerl_pkg_hint "$apt_pkgs" "$brew_pkgs")"
}

# ----------------------------------------------------------------------------
# Tool discovery / versions
# ----------------------------------------------------------------------------
# Find a usable python3 interpreter (honours NERLNET_PYTHON).
nerl_find_python()
{
    local c
    for c in "${NERLNET_PYTHON:-}" python3 python; do
        [ -z "$c" ] && continue
        if nerl_have "$c" && "$c" -c 'import sys; sys.exit(0 if sys.version_info[0] == 3 else 1)' >/dev/null 2>&1; then
            command -v "$c"
            return 0
        fi
    done
    return 1
}

# nerl_python_at_least PY MAJOR.MINOR
nerl_python_at_least()
{
    "$1" -c "import sys; sys.exit(0 if sys.version_info[:2] >= tuple(int(x) for x in '$2'.split('.')) else 1)" >/dev/null 2>&1
}

nerl_python_version() { "$1" -c 'import platform; print(platform.python_version())' 2>/dev/null; }

# ERL_CRASH_DUMP_SECONDS=0: a probe whose reader went away (closed pipe at boot) must not leave an
# erl_crash.dump in the current directory.
nerl_erlang_otp()
{
    nerl_have erl || return 1
    ERL_CRASH_DUMP_SECONDS=0 erl -noshell -eval 'io:format("~s", [erlang:system_info(otp_release)]), halt().' 2>/dev/null
}

nerl_erlang_root()
{
    nerl_have erl || return 1
    ERL_CRASH_DUMP_SECONDS=0 erl -noshell -eval 'io:format("~s", [code:root_dir()]), halt().' 2>/dev/null
}

nerl_cmake_version() { cmake --version 2>/dev/null | awk 'NR == 1 { print $3 }'; }

nerl_cxx()
{
    local c
    for c in "${CXX:-}" c++ g++ clang++; do
        [ -z "$c" ] && continue
        if nerl_have "$c"; then echo "$c"; return 0; fi
    done
    return 1
}

nerl_cxx_version()
{
    local cxx
    cxx="$(nerl_cxx)" || return 1
    "$cxx" --version 2>/dev/null | head -n 1
}

# Homebrew prefix of a formula (empty if not installed / not macOS).
nerl_brew_prefix()
{
    nerl_have brew || return 1
    local p
    p="$(brew --prefix "$1" 2>/dev/null)" || return 1
    [ -d "$p" ] || return 1
    echo "$p"
}
