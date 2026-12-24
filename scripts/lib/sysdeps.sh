# shellcheck shell=bash
# -----------------------------------------------------------------------------
# sysdeps.sh - system packages Nerlnet needs, detected by capability, and the
# one exact command that installs the missing ones on this distribution.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
#
# This is the only part of the installation that may need root. On macOS the
# packages come from Homebrew (no root). On Debian/Ubuntu, in an interactive
# terminal, the installer shows the exact `sudo apt-get ...` command and runs it
# only after you confirm (sudo then asks for your password); without a terminal,
# or when you decline, it prints the command and exits with code 2. Other
# distributions: the command is printed (exit code 2). Root inside a container
# installs directly. Nothing else in Nerlnet ever runs sudo.
#
# Modes (NerlnetInstall.sh --system-deps): check | print | install | skip
# Capabilities: cxx make cmake git curl unzip tar pkgconfig python erlang iproute
#               (+ otpbuild with --erlang-from-source; optional: graphviz, rustgui)
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_SYSDEPS_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_SYSDEPS_SH_LOADED=1

NERLNET_OTP_MIN=25
NERLNET_OTP_RECOMMENDED=28
NERLNET_CMAKE_MIN="3.16.3"
NERLNET_PYTHON_MIN="3.8"

# Human readable name of a capability.
nerl_sysdep_label()
{
    case "$1" in
        cxx) echo "C++17 compiler" ;;
        make) echo "make" ;;
        cmake) echo "CMake >= $NERLNET_CMAKE_MIN" ;;
        git) echo "git" ;;
        curl) echo "curl" ;;
        unzip) echo "unzip" ;;
        tar) echo "tar" ;;
        pkgconfig) echo "pkg-config" ;;
        python) echo "Python >= $NERLNET_PYTHON_MIN with venv" ;;
        erlang) echo "Erlang/OTP >= $NERLNET_OTP_MIN with erl_nif.h" ;;
        iproute) echo "iproute2 (ip)" ;;
        otpbuild) echo "OTP build deps (ncurses, OpenSSL headers)" ;;
        xcode) echo "Xcode Command Line Tools" ;;
        graphviz) echo "graphviz (optional)" ;;
        rustgui) echo "GUI libraries for NerlDesigner/NerlWorld (optional)" ;;
        *) echo "$1" ;;
    esac
}

# nerl_sysdep_pkgs CAP FAMILY - package names providing CAP (empty: none / not via packages).
nerl_sysdep_pkgs()
{
    local cap="$1" fam="$2"
    case "$fam:$cap" in
        apt:cxx) echo "build-essential" ;;   dnf:cxx) echo "gcc-c++" ;;
        pacman:cxx) echo "base-devel" ;;     zypper:cxx) echo "gcc-c++" ;;
        brew:cxx|brew:make|brew:git|brew:curl|brew:unzip|brew:tar) echo "" ;;  # Xcode CLT / macOS base
        *:make) echo "make" ;;
        *:cmake) echo "cmake" ;;
        *:git) echo "git" ;;
        *:curl) echo "curl" ;;
        *:unzip) echo "unzip" ;;
        *:tar) echo "tar" ;;
        apt:pkgconfig) echo "pkg-config" ;; dnf:pkgconfig) echo "pkgconf-pkg-config" ;;
        pacman:pkgconfig) echo "pkgconf" ;; zypper:pkgconfig) echo "pkg-config" ;;
        brew:pkgconfig) echo "pkgconf" ;;
        apt:python) echo "python3 python3-venv python3-pip" ;;
        dnf:python|zypper:python) echo "python3 python3-pip" ;;
        pacman:python) echo "python python-pip" ;;
        brew:python) echo "python" ;;
        apt:erlang) echo "erlang-nox erlang-dev" ;;
        *:erlang) echo "erlang" ;;
        apt:iproute|pacman:iproute|zypper:iproute) echo "iproute2" ;;
        dnf:iproute) echo "iproute" ;;
        brew:iproute) echo "" ;;
        apt:otpbuild) echo "libncurses-dev libssl-dev" ;;
        dnf:otpbuild) echo "ncurses-devel openssl-devel" ;;
        pacman:otpbuild) echo "ncurses openssl" ;;
        zypper:otpbuild) echo "ncurses-devel libopenssl-devel" ;;
        brew:otpbuild) echo "openssl" ;;
        *:graphviz) echo "graphviz" ;;
        apt:rustgui) echo "libgtk-3-dev libxkbcommon-dev libgl1-mesa-dev" ;;
        dnf:rustgui) echo "gtk3-devel libxkbcommon-devel mesa-libGL-devel" ;;
        pacman:rustgui) echo "gtk3 libxkbcommon mesa" ;;
        zypper:rustgui) echo "gtk3-devel libxkbcommon-devel Mesa-libGL-devel" ;;
        *) echo "" ;;
    esac
}

# Path of erl_nif.h for the erl on PATH, or return 1.
nerl_erl_nif_header()
{
    local root f
    root="$(nerl_erlang_root 2>/dev/null)" || return 1
    [ -n "$root" ] || return 1
    for f in "$root/usr/include/erl_nif.h" "$root"/erts-*/include/erl_nif.h; do
        if [ -f "$f" ]; then echo "$f"; return 0; fi
    done
    return 1
}

# nerl_sysdep_check CAP - 0 when present. Sets NERL_SYSDEP_DETAIL (version / reason).
nerl_sysdep_check()
{
    local cap="$1" v py
    NERL_SYSDEP_DETAIL=""
    case "$cap" in
        xcode)
            if xcode-select -p >/dev/null 2>&1; then NERL_SYSDEP_DETAIL="$(xcode-select -p)"; return 0; fi
            return 1 ;;
        cxx)
            if nerl_is_macos && ! xcode-select -p >/dev/null 2>&1; then NERL_SYSDEP_DETAIL="needs the Xcode Command Line Tools"; return 1; fi
            v="$(nerl_cxx 2>/dev/null)" || { NERL_SYSDEP_DETAIL="no c++/g++/clang++"; return 1; }
            if ! printf 'int main(){ if constexpr (true) { return 0; } }\n' \
                | "$v" -std=c++17 -x c++ - -o /dev/null >/dev/null 2>&1; then
                NERL_SYSDEP_DETAIL="$v cannot compile C++17"; return 1
            fi
            NERL_SYSDEP_DETAIL="$(nerl_cxx_version 2>/dev/null)"; return 0 ;;
        make) nerl_have make || nerl_have gmake ;;
        cmake)
            nerl_have cmake || return 1
            v="$(nerl_cmake_version)"
            NERL_SYSDEP_DETAIL="$v"
            if ! nerl_version_ge "${v:-0}" "$NERLNET_CMAKE_MIN"; then NERL_SYSDEP_DETAIL="$v (too old)"; return 1; fi ;;
        git|curl|unzip|tar) nerl_have "$cap" ;;
        pkgconfig) nerl_have pkg-config || nerl_have pkgconf ;;
        python)
            py="$(nerl_find_python 2>/dev/null)" || return 1
            v="$(nerl_python_version "$py")"; NERL_SYSDEP_DETAIL="$v"
            if ! nerl_python_at_least "$py" "$NERLNET_PYTHON_MIN"; then NERL_SYSDEP_DETAIL="$v (too old)"; return 1; fi
            if ! "$py" -c 'import venv, ensurepip' >/dev/null 2>&1; then NERL_SYSDEP_DETAIL="$v (venv/ensurepip missing)"; return 1; fi ;;
        erlang)
            v="$(nerl_erlang_otp 2>/dev/null)" || { NERL_SYSDEP_DETAIL="erl not found"; return 1; }
            [ -n "$v" ] || { NERL_SYSDEP_DETAIL="erl not working"; return 1; }
            NERL_SYSDEP_DETAIL="OTP $v"
            if ! nerl_is_uint "$v" || [ "$v" -lt "$NERLNET_OTP_MIN" ]; then
                NERL_SYSDEP_DETAIL="OTP $v (too old)"; NERL_SYSDEP_OTP_TOO_OLD=1; return 1
            fi
            if ! nerl_erl_nif_header >/dev/null; then NERL_SYSDEP_DETAIL="OTP $v without erl_nif.h (headers)"; return 1; fi
            if [ "$v" -lt "$NERLNET_OTP_RECOMMENDED" ]; then NERL_SYSDEP_DETAIL="OTP $v ($NERLNET_OTP_RECOMMENDED recommended)"; fi ;;
        iproute) nerl_have ip ;;
        otpbuild)
            local inc found_n=0 found_s=0
            for inc in /usr/include /usr/local/include /opt/homebrew/include; do
                if [ -f "$inc/ncurses.h" ] || [ -f "$inc/curses.h" ]; then found_n=1; fi
                if [ -f "$inc/openssl/ssl.h" ]; then found_s=1; fi
            done
            if nerl_is_macos && nerl_brew_prefix openssl >/dev/null 2>&1; then found_s=1; fi
            [ "$found_n" = 1 ] && [ "$found_s" = 1 ] ;;
        graphviz) nerl_have dot ;;
        rustgui)
            nerl_is_linux || return 0
            nerl_have pkg-config && pkg-config --exists gtk+-3.0 xkbcommon 2>/dev/null ;;
        *) return 1 ;;
    esac
}

# nerl_sysdeps_required_caps NEED_ERLANG NEED_CMAKE NEED_OTPBUILD
nerl_sysdeps_required_caps()
{
    local need_erl="${1:-1}" need_cmake="${2:-1}" need_otpbuild="${3:-0}" caps=""
    if nerl_is_macos; then caps="xcode"; fi
    caps="$caps cxx make"
    [ "$need_cmake" = 1 ] && caps="$caps cmake"
    caps="$caps git curl unzip tar pkgconfig python"
    [ "$need_erl" = 1 ] && caps="$caps erlang"
    [ "$need_otpbuild" = 1 ] && caps="$caps otpbuild"
    nerl_is_linux && caps="$caps iproute"
    echo "$caps"
}

nerl_sysdeps_optional_caps()
{
    local apps="${1:-0}" caps="graphviz"
    if [ "$apps" = 1 ] && nerl_is_linux; then caps="$caps rustgui"; fi
    echo "$caps"
}

# nerl_sysdeps_command FAMILY PACKAGES... - the one exact install command.
# The sudo prefix is part of the printed text only (dropped when already root).
nerl_sysdeps_command()
{
    local fam="$1"; shift
    local pkgs="$*" s="sudo "
    [ -n "$pkgs" ] || return 1
    if [ "$(id -u)" -eq 0 ]; then s=""; fi
    case "$fam" in
        apt)    echo "${s}apt-get update && ${s}env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends $pkgs" ;;
        dnf)    echo "${s}dnf install -y $pkgs" ;;
        pacman) echo "${s}pacman -S --needed --noconfirm $pkgs" ;;
        zypper) echo "${s}zypper install -y $pkgs" ;;
        brew)   echo "brew install $pkgs" ;;
        *)      echo "Install with your package manager: $pkgs"; return 1 ;;
    esac
}

# Unique package list for a set of capabilities.
nerl__sysdeps_pkgs_for()
{
    local fam="$1"; shift
    local cap p out=""
    for cap in "$@"; do
        for p in $(nerl_sysdep_pkgs "$cap" "$fam"); do
            case " $out " in *" $p "*) ;; *) out="$out $p" ;; esac
        done
    done
    echo "${out# }"
}

# True when the distribution's own erlang package is older than OTP $NERLNET_OTP_MIN
# (Ubuntu < 24.04 ships OTP 24 or older, Debian < 12 OTP 23 or older).
nerl_distro_erlang_too_old()
{
    local id ver
    nerl_is_linux || return 1
    id="$(nerl_distro_id)"; ver="$(nerl_distro_version)"
    [ -n "$ver" ] || return 1
    case "$id" in
        ubuntu) ! nerl_version_ge "$ver" 24.04 ;;
        debian|raspbian) ! nerl_version_ge "$ver" 12 ;;
        *) return 1 ;;
    esac
}

# Interactive terminal for the consent prompts (NERLNET_SYSDEPS_NO_PROMPT=1 disables them).
nerl__sysdeps_can_ask()
{
    [ "${NERLNET_SYSDEPS_NO_PROMPT:-0}" != 1 ] && [ -t 0 ] && [ -t 1 ]
}

# The official Homebrew install command (printed, never run by Nerlnet).
# shellcheck disable=SC2016  # printed literally
NERLNET_BREW_INSTALL_CMD='/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"'

# Advice when the available Erlang is too old or the distro ships an old one.
nerl__sysdeps_erlang_advice()
{
    local fam="$1" ver
    ver="$(nerl_distro_version)"
    nerl_hint "Nerlnet needs Erlang/OTP >= $NERLNET_OTP_MIN ($NERLNET_OTP_RECOMMENDED recommended). Options without touching system files:"
    if nerl_is_linux; then
        nerl_hint "  ./NerlnetInstall.sh --erlang-from-source   # builds OTP into <prefix>/lib/nerlnet/tools (no root)"
        nerl_hint "  or a newer package repository: Erlang Solutions (https://www.erlang-solutions.com/downloads/)"
        nerl_hint "  or RabbitMQ's Erlang packages (https://www.rabbitmq.com/docs/which-erlang)"
    else
        nerl_hint "  brew upgrade erlang"
    fi
    if nerl_distro_erlang_too_old; then
        nerl_hint "$(nerl_os_pretty) ships OTP < $NERLNET_OTP_MIN: installing 'erlang' from its archive is not enough."
    fi
}

# nerl_sysdeps_run MODE NEED_ERLANG NEED_CMAKE NEED_OTPBUILD APPS
# Returns 0 when every required capability is present (or after installing it),
# 2 when required packages are missing (the exact command was printed).
nerl_sysdeps_run()
{
    local mode="${1:-check}" need_erl="${2:-1}" need_cmake="${3:-1}" need_otpbuild="${4:-0}" apps="${5:-0}"
    local fam req opt cap missing_req="" missing_opt="" pkgs_req pkgs_opt cmd
    [ "$mode" = skip ] && { nerl_info "System packages: not checked (--system-deps skip)"; return 0; }
    fam="$(nerl_distro_family)"
    req="$(nerl_sysdeps_required_caps "$need_erl" "$need_cmake" "$need_otpbuild")"
    opt="$(nerl_sysdeps_optional_caps "$apps")"
    NERL_SYSDEP_OTP_TOO_OLD=0
    if [ "${NERLNET_SYSDEPS_ALL:-0}" = 1 ]; then
        missing_req="$req"; missing_opt="$opt"
    else
        for cap in $req; do
            if nerl_sysdep_check "$cap"; then
                [ "$mode" = print ] || printf '  %s%s%s %-46s %s%s%s\n' "$C_GREEN" "$S_OK" "$C_RESET" "$(nerl_sysdep_label "$cap")" "$C_DIM" "$NERL_SYSDEP_DETAIL" "$C_RESET"
            else
                missing_req="$missing_req $cap"
                [ "$mode" = print ] || printf '  %s%s%s %-46s %s%s%s\n' "$C_RED" "$S_ERR" "$C_RESET" "$(nerl_sysdep_label "$cap")" "$C_YELLOW" "${NERL_SYSDEP_DETAIL:-missing}" "$C_RESET"
            fi
        done
        for cap in $opt; do
            if nerl_sysdep_check "$cap"; then
                [ "$mode" = print ] || printf '  %s%s%s %-46s %s%s%s\n' "$C_GREEN" "$S_OK" "$C_RESET" "$(nerl_sysdep_label "$cap")" "$C_DIM" "$NERL_SYSDEP_DETAIL" "$C_RESET"
            else
                missing_opt="$missing_opt $cap"
                [ "$mode" = print ] || printf '  %s%s%s %-46s %s%s%s\n' "$C_YELLOW" "$S_WARN" "$C_RESET" "$(nerl_sysdep_label "$cap")" "$C_DIM" "missing" "$C_RESET"
            fi
        done
    fi
    # An installed but too old Erlang is not fixed by the distro package: see the advice.
    local pkg_caps="$missing_req"
    if [ "${NERLNET_SYSDEPS_ALL:-0}" != 1 ] && case " $missing_req " in *" erlang "*) true ;; *) false ;; esac \
        && { [ "$NERL_SYSDEP_OTP_TOO_OLD" = 1 ] || nerl_distro_erlang_too_old; }; then
        NERL_SYSDEP_OTP_TOO_OLD=1
        pkg_caps="$(printf '%s' " $missing_req " | sed 's/ erlang / /')"
    fi
    # shellcheck disable=SC2086
    pkgs_req="$(nerl__sysdeps_pkgs_for "$fam" $pkg_caps)"
    # shellcheck disable=SC2086
    pkgs_opt="$(nerl__sysdeps_pkgs_for "$fam" $missing_opt)"

    if [ "$mode" = print ]; then
        # stdout: only the command (usable in Dockerfiles / CI); notes on stderr.
        local all="$pkgs_req${pkgs_opt:+ $pkgs_opt}"
        case " $missing_req " in *" xcode "*) echo "xcode-select --install" ;; esac
        if [ -n "$all" ]; then
            # shellcheck disable=SC2086
            nerl_sysdeps_command "$fam" $all || true
        elif [ -z "$missing_req" ]; then
            nerl_info "all required system packages are present" >&2
        fi
        return 0
    fi

    if [ -z "$missing_req" ]; then
        if [ -n "$pkgs_opt" ]; then
            # shellcheck disable=SC2086
            nerl_note "optional packages: $(nerl_sysdeps_command "$fam" $pkgs_opt || true)"
        fi
        return 0
    fi

    nerl_error "required system packages are missing:$(for cap in $missing_req; do printf ' [%s]' "$(nerl_sysdep_label "$cap")"; done)"
    if [ "$NERL_SYSDEP_OTP_TOO_OLD" = 1 ]; then nerl__sysdeps_erlang_advice "$fam"; fi
    case " $missing_req " in
        *" xcode "*)
            nerl_hint "Install the Xcode Command Line Tools first:  xcode-select --install   (then run the installer again)"
            return 2 ;;
    esac
    if [ "$fam" = unknown ]; then
        nerl_hint "No supported package manager found. Install: C++17 compiler, make, cmake >= $NERLNET_CMAKE_MIN, git, curl, unzip, tar, pkg-config, python3 (+venv), Erlang/OTP >= $NERLNET_OTP_MIN with headers, iproute2"
        return 2
    fi
    [ -n "$pkgs_req" ] || return 2
    # shellcheck disable=SC2086
    cmd="$(nerl_sysdeps_command "$fam" $pkgs_req)"

    # macOS: Homebrew is required (installing it is up to you).
    if [ "$fam" = brew ] && ! nerl_have brew; then
        nerl_info "Nerlnet uses Homebrew (https://brew.sh) for these packages on macOS, and Homebrew is not installed."
        nerl_info "Install Homebrew with its official command, open a new terminal, and run the Nerlnet installer again:"
        printf '\n    %s\n\n' "$NERLNET_BREW_INSTALL_CMD"
        nerl_note "then the installer runs: $cmd"
        return 2
    fi
    # Consent in an interactive terminal: Homebrew (no root) or apt-get through sudo.
    if [ "$mode" = check ] && [ "$(id -u)" -ne 0 ] && nerl__sysdeps_can_ask; then
        case "$fam" in
            brew)
                nerl_info "Homebrew can install them (no sudo):"
                printf '\n    %s\n\n' "$cmd"
                if nerl_confirm "Install the missing packages with Homebrew now?" y; then mode=install; fi ;;
            apt)
                nerl_info "They can be installed with this command (the only step of the installation that uses sudo):"
                printf '\n    %s\n\n' "$cmd"
                if nerl_confirm "Install the missing packages with sudo apt-get? (sudo asks for your password)" y; then
                    nerl__sysdeps_apt_sudo "$pkgs_req" || return 2
                    [ "$NERLNET_DRY_RUN" = 1 ] && return 0
                    nerl__sysdeps_recheck "$need_erl" "$need_cmake" "$need_otpbuild" "$apps"
                    return $?
                fi
                nerl_info "Not installing. Run the command above yourself (or ask your administrator), then re-run the installer."
                return 2 ;;
        esac
    fi

    if [ "$mode" = install ]; then
        if [ "$fam" = brew ]; then
            # shellcheck disable=SC2086
            nerl_run brew install $pkgs_req || return 2
            [ "$NERLNET_DRY_RUN" = 1 ] && return 0
            nerl__sysdeps_recheck "$need_erl" "$need_cmake" "$need_otpbuild" "$apps"
            return $?
        fi
        if [ "$fam" = apt ] && [ "$(id -u)" -ne 0 ] && nerl__sysdeps_can_ask; then
            # --system-deps install in a terminal: show the command, then sudo asks for the password.
            nerl_info "Installing the missing packages (the only step of the installation that uses sudo):"
            printf '\n    %s\n\n' "$cmd"
            nerl__sysdeps_apt_sudo "$pkgs_req" || return 2
            [ "$NERLNET_DRY_RUN" = 1 ] && return 0
            nerl__sysdeps_recheck "$need_erl" "$need_cmake" "$need_otpbuild" "$apps"
            return $?
        fi
        if [ "$(id -u)" -eq 0 ] && nerl_in_docker; then
            nerl_info "Running as root in a container - installing the packages"
            # shellcheck disable=SC2086
            case "$fam" in
                apt)
                    nerl_run apt-get update || return 2
                    nerl_run env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends $pkgs_req || return 2 ;;
                dnf) nerl_run dnf install -y $pkgs_req || return 2 ;;
                pacman) nerl_run pacman -S --needed --noconfirm $pkgs_req || return 2 ;;
                zypper) nerl_run zypper install -y $pkgs_req || return 2 ;;
            esac
            [ "$NERLNET_DRY_RUN" = 1 ] && return 0
            if [ "$NERL_SYSDEP_OTP_TOO_OLD" = 1 ] || ! nerl_sysdep_check erlang; then
                if [ "$need_erl" = 1 ] && ! nerl_sysdep_check erlang; then
                    nerl__sysdeps_erlang_advice "$fam"; return 2
                fi
            fi
            return 0
        fi
        nerl_warn "no terminal to confirm sudo: install the system packages yourself (this is the only step that needs root):"
    else
        nerl_info "Install them with this command (the only step that needs root), then re-run the installer:"
    fi
    printf '\n    %s\n\n' "$cmd"
    if [ "$fam" = dnf ] && case " $missing_req " in *" erlang "*) true ;; *) false ;; esac; then
        nerl_hint "RHEL/Rocky/Alma: enable EPEL and CRB first: sudo dnf install -y epel-release && sudo dnf config-manager --set-enabled crb"
    fi
    if [ "$fam" = zypper ]; then nerl_hint "openSUSE package names are a best guess - adjust if zypper cannot find one."; fi
    return 2
}

# Run the apt-get commands through sudo (only after the user confirmed, in a terminal).
nerl__sysdeps_apt_sudo()
{
    local pkgs="$1"
    # shellcheck disable=SC2086
    nerl_run sudo apt-get update || { nerl_error "sudo apt-get update failed"; return 1; }
    # shellcheck disable=SC2086
    nerl_run sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends $pkgs \
        || { nerl_error "sudo apt-get install failed"; return 1; }
}

# Check again after installing; 0 when everything required is present now.
nerl__sysdeps_recheck()
{
    if NERLNET_SYSDEPS_NO_PROMPT=1 nerl_sysdeps_run check "$@" >/dev/null 2>&1; then
        nerl_ok "system packages installed"
        return 0
    fi
    nerl_error "some required packages are still missing:"
    NERLNET_SYSDEPS_NO_PROMPT=1 nerl_sysdeps_run check "$@" || true
    return 2
}
