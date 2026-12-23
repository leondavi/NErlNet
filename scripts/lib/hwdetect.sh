# shellcheck shell=bash disable=SC2034
# -----------------------------------------------------------------------------
# hwdetect.sh - hardware / OS detection and the backend recommendation used by
# the guided setup of NerlnetInstall.sh ("Detected ... Recommended ...").
# Part of the Nerlnet script helpers; sourced by NerlnetInstall.sh after
# scripts/lib/nerlnet_common.sh and scripts/lib/onnx.sh.
# bash 3.2 compatible (macOS /bin/bash). Detection never needs root and never
# changes anything.
#
# Inputs that tests can replace (all optional):
#   NERLNET_UNAME_S / NERLNET_UNAME_M   uname -s / -m           (platform.sh)
#   NERLNET_OS_RELEASE                  /etc/os-release
#   NERLNET_MACOS_VERSION               sw_vers -productVersion
#   NERLNET_SYSFS_ROOT                  prefix for /proc/... and /etc/nv_tegra_release
#   NERLNET_HW_MEM_MB, NERLNET_HW_DISK_FREE_MB, NERLNET_HW_CPU_MODEL
#   NERLNET_HW_IGNORE_CONFIGURED=1      ignore this checkout's build/torch_env.sh / onnx_env.sh
#   NERLNET_HW_NO_BREW=1                do not look for Homebrew's onnxruntime
#   nvidia-smi / ldconfig               fake executables first on PATH
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_HWDETECT_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_HWDETECT_SH_LOADED=1
# The HW_* / REC_* variables are read by the sourcing scripts and the tests.
# shellcheck disable=SC2034

# CUDA builds of the default libtorch that are pinned in checksums.txt, newest first.
NERLNET_HW_TORCH_CUDA_PINNED="cu124 cu121 cu118"

# Download / installed size in MB of the default builds: nerl_hw_size torch|onnx VARIANT
# prints "DOWNLOAD INSTALLED" (measured from the official archives; rounded up).
nerl_hw_size()
{
    case "$1:$2:$NERL_OS:$NERL_ARCH" in
        torch:mps:macos:*|torch:cpu:macos:arm64) echo "60 280" ;;
        torch:cpu:macos:*) echo "175 520" ;;
        torch:cpu:linux:x86_64) echo "165 750" ;;
        torch:cu118:*) echo "2510 4300" ;;
        torch:cu121:*) echo "2360 4100" ;;
        torch:cu124:*) echo "2410 4200" ;;
        torch:cu*:*) echo "2500 4300" ;;
        torch:pip:*) echo "250 1100" ;;
        torch:*) echo "200 800" ;;
        onnx:coreml:macos:*|onnx:cpu:macos:arm64) echo "36 110" ;;
        onnx:cpu:macos:*) echo "11 40" ;;
        onnx:cpu:linux:x86_64) echo "12 45" ;;
        onnx:cpu:linux:*) echo "10 40" ;;
        onnx:cuda12:*|onnx:cuda:*) echo "445 1100" ;;
        onnx:cuda13:*) echo "235 620" ;;
        onnx:training:*) echo "15 60" ;;
        *) echo "0 0" ;;
    esac
}

nerl_hw_fmt_mb() { awk -v m="${1:-0}" 'BEGIN { if (m >= 1024) printf "%.1f GB", m / 1024; else printf "%d MB", m }'; }

# Free MB on the filesystem holding PATH (nearest existing ancestor).
nerl_hw_free_mb()
{
    if [ -n "${NERLNET_HW_DISK_FREE_MB:-}" ]; then echo "$NERLNET_HW_DISK_FREE_MB"; return 0; fi
    local d="$1"
    while [ ! -d "$d" ] && [ "$d" != "/" ]; do d="$(dirname "$d")"; done
    df -Pk "$d" 2>/dev/null | awk 'NR == 2 { printf "%d\n", $4 / 1024 }'
}

nerl__hw_sysfs() { printf '%s%s' "${NERLNET_SYSFS_ROOT:-}" "$1"; }

nerl__hw_mem_mb()
{
    if [ -n "${NERLNET_HW_MEM_MB:-}" ]; then echo "$NERLNET_HW_MEM_MB"; return 0; fi
    local b f
    if nerl_is_macos; then
        b="$(sysctl -n hw.memsize 2>/dev/null || true)"
        nerl_is_uint "$b" && { echo $((b / 1048576)); return 0; }
    fi
    f="$(nerl__hw_sysfs /proc/meminfo)"
    if [ -r "$f" ]; then awk '/^MemTotal:/ { printf "%d\n", $2 / 1024; exit }' "$f"; return 0; fi
    echo ""
}

nerl__hw_cpu_model()
{
    if [ -n "${NERLNET_HW_CPU_MODEL:-}" ]; then echo "$NERLNET_HW_CPU_MODEL"; return 0; fi
    local m="" f
    if nerl_is_macos; then
        m="$(sysctl -n machdep.cpu.brand_string 2>/dev/null || true)"
    fi
    f="$(nerl__hw_sysfs /proc/cpuinfo)"
    if [ -z "$m" ] && [ -r "$f" ]; then
        m="$(awk -F': *' '/^(model name|Model|Hardware)[[:space:]]*:/ { print $2; exit }' "$f")"
    fi
    if [ -z "$m" ] && nerl_have lscpu && [ -z "${NERLNET_SYSFS_ROOT:-}" ]; then
        m="$(lscpu 2>/dev/null | awk -F': *' '/^Model name/ { print $2; exit }')"
    fi
    printf '%s' "${m:-unknown}" | sed 's/[[:space:]][[:space:]]*/ /g'
}

# ldconfig -p (Linux) or nothing.
nerl__hw_ldconfig()
{
    local lc
    lc="$(command -v ldconfig 2>/dev/null || true)"
    [ -n "$lc" ] || { [ -x /sbin/ldconfig ] && lc=/sbin/ldconfig; }
    [ -n "$lc" ] || return 0
    "$lc" -p 2>/dev/null || true
}

# First torch CMake root found in the site-packages of common Pythons (no import: fast).
nerl__hw_pip_torch()
{
    local c
    for c in ${VIRTUAL_ENV:+"$VIRTUAL_ENV"/lib/python3*/site-packages/torch} \
             "$(nerl_libdir)"/venv/lib/python3*/site-packages/torch \
             "$HOME"/.local/lib/python3*/site-packages/torch \
             /usr/lib/python3*/dist-packages/torch /usr/local/lib/python3*/dist-packages/torch; do
        if [ -f "$c/share/cmake/Torch/TorchConfig.cmake" ]; then echo "$c"; return 0; fi
    done
    return 1
}

# ----------------------------------------------------------------------------
# Detection: fills the HW_* variables
# ----------------------------------------------------------------------------
nerl_hw_detect()
{
    local v f
    HW_OS="$NERL_OS"; HW_ARCH="$NERL_ARCH"
    HW_OS_NAME="$(nerl_os_pretty)"; HW_OS_ID="$(nerl_distro_id)"; HW_OS_VERSION=""
    HW_OS_SUPPORT="supported"; HW_OS_NOTE=""
    HW_ROSETTA=0; HW_APPLE_SILICON=0
    if nerl_is_macos; then
        HW_OS_VERSION="${NERLNET_MACOS_VERSION:-$(sw_vers -productVersion 2>/dev/null || true)}"
        if [ "$HW_ARCH" = arm64 ]; then HW_APPLE_SILICON=1
        elif [ "$(sysctl -n hw.optional.arm64 2>/dev/null || echo 0)" = 1 ]; then HW_APPLE_SILICON=1; fi
        if [ "$(sysctl -n sysctl.proc_translated 2>/dev/null || echo 0)" = 1 ]; then HW_ROSETTA=1; fi
        case "${HW_OS_VERSION%%.*}" in
            ''|1[0-2]) HW_OS_SUPPORT="best-effort"; HW_OS_NOTE="macOS 13 or newer is recommended" ;;
        esac
    elif nerl_is_linux; then
        HW_OS_VERSION="$(nerl_distro_version)"
        case "$HW_OS_ID" in
            ubuntu)
                if ! nerl_version_ge "${HW_OS_VERSION:-0}" 22.04; then HW_OS_SUPPORT="best-effort"; HW_OS_NOTE="Ubuntu 22.04 or newer is recommended"; fi ;;
            debian|raspbian)
                if ! nerl_version_ge "${HW_OS_VERSION:-0}" 12; then HW_OS_SUPPORT="best-effort"; HW_OS_NOTE="Debian 12 or newer is recommended"; fi ;;
            *)
                HW_OS_SUPPORT="best-effort"
                HW_OS_NOTE="tested on Ubuntu, Debian and macOS; other Linux distributions work on a best-effort basis (package hints for $(nerl_distro_family))" ;;
        esac
    else
        HW_OS_SUPPORT="unsupported"; HW_OS_NOTE="Nerlnet supports Linux and macOS"
    fi

    HW_CPU_MODEL="$(nerl__hw_cpu_model)"
    HW_CPU_CORES="$(nerl_nproc)"
    HW_MEM_MB="$(nerl__hw_mem_mb)"
    HW_DISK_PREFIX_MB="$(nerl_hw_free_mb "$(nerl_prefix)")"
    HW_DISK_CACHE_MB="$(nerl_hw_free_mb "$(nerl_cache_dir)")"

    # NVIDIA GPU (driver) and the CUDA libraries ONNX Runtime's CUDA build needs.
    HW_GPU_NAME=""; HW_GPU_DRIVER=""; HW_GPU_CUDA=""; HW_CUDART=""; HW_CUDNN=""
    if nerl_is_linux && nerl_have nvidia-smi; then
        v="$(nvidia-smi --query-gpu=name,driver_version --format=csv,noheader 2>/dev/null | head -n 1 || true)"
        if [ -n "$v" ]; then
            HW_GPU_NAME="$(printf '%s' "${v%,*}" | sed 's/^ *//; s/ *$//')"
            HW_GPU_DRIVER="$(printf '%s' "${v##*,}" | sed 's/^ *//; s/ *$//')"
        fi
        HW_GPU_CUDA="$(nerl_cuda_driver_version 2>/dev/null || true)"
        if [ -n "$HW_GPU_NAME$HW_GPU_CUDA" ]; then
            local ldc
            ldc="$(nerl__hw_ldconfig)"
            HW_CUDART="$(printf '%s\n' "$ldc" | sed -n 's/.*libcudart\.so\.\([0-9][0-9]*\)[ .].*/\1/p' | sort -rn | head -n 1)"
            HW_CUDNN="$(printf '%s\n' "$ldc" | sed -n 's/.*libcudnn\.so\.\([0-9][0-9]*\)[ .].*/\1/p' | sort -rn | head -n 1)"
        fi
    fi

    # Boards.
    HW_JETSON=""; HW_RPI=""
    f="$(nerl__hw_sysfs /etc/nv_tegra_release)"
    if nerl_is_linux && [ -r "$f" ]; then HW_JETSON="$(head -n 1 "$f" | sed 's/^# *//' | cut -c1-60)"; fi
    f="$(nerl__hw_sysfs /proc/device-tree/model)"
    if nerl_is_linux && [ -r "$f" ]; then
        v="$(tr -d '\000' < "$f" 2>/dev/null || true)"
        case "$v" in *Raspberry*) HW_RPI="$v" ;; esac
        if [ -z "$HW_JETSON" ]; then case "$v" in *Jetson*|*NVIDIA*Orin*) HW_JETSON="$v" ;; esac; fi
    fi

    # Existing libtorch / ONNX Runtime.
    HW_TORCH_ROOT=""; HW_TORCH_DESC=""; HW_TORCH_PIP=""; HW_TORCH_CONFIGURED=0
    v=""; [ "${NERLNET_HW_IGNORE_CONFIGURED:-0}" = 1 ] || v="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
    if [ -n "$v" ] && nerl_torch_dir_valid "$v"; then
        HW_TORCH_ROOT="$v"; HW_TORCH_CONFIGURED=1
        HW_TORCH_DESC="$(nerl_torch_env_get TORCH_VERSION 2>/dev/null || echo '?') ($(nerl_torch_env_get TORCH_VARIANT 2>/dev/null || echo '?')) configured at $v"
    elif [ -n "${TORCH_ROOT:-}" ] && nerl_torch_dir_valid "$TORCH_ROOT"; then
        HW_TORCH_ROOT="$TORCH_ROOT"; HW_TORCH_DESC="$(nerl_torch_dir_version "$TORCH_ROOT" 2>/dev/null || echo '?') at \$TORCH_ROOT=$TORCH_ROOT"
    else
        for f in "$(nerl_torch_default_dir)"/*; do
            if [ -d "$f" ] && nerl_torch_dir_valid "$f"; then HW_TORCH_ROOT="$f"; HW_TORCH_DESC="$(basename "$f") at $f (not configured for this checkout)"; break; fi
        done
    fi
    HW_TORCH_PIP="$(nerl__hw_pip_torch 2>/dev/null || true)"

    HW_ONNX_ROOT=""; HW_ONNX_DESC=""; HW_ONNX_BREW=""; HW_ONNX_CONFIGURED=0
    v=""; [ "${NERLNET_HW_IGNORE_CONFIGURED:-0}" = 1 ] || v="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
    if [ -n "$v" ] && nerl_onnx_dir_valid "$v"; then
        HW_ONNX_ROOT="$v"; HW_ONNX_CONFIGURED=1
        HW_ONNX_DESC="$(nerl_onnx_env_get ONNXRUNTIME_VERSION 2>/dev/null || echo '?') ($(nerl_onnx_env_get ONNXRUNTIME_VARIANT 2>/dev/null || echo '?')) configured at $v"
    elif [ -n "${ONNXRUNTIME_ROOT:-}" ] && nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
        HW_ONNX_ROOT="$ONNXRUNTIME_ROOT"; HW_ONNX_DESC="at \$ONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT"
    else
        for f in "$(nerl_onnx_default_dir)"/*; do
            if [ -d "$f" ] && nerl_onnx_dir_valid "$f"; then HW_ONNX_ROOT="$f"; HW_ONNX_DESC="$(basename "$f") at $f (not configured for this checkout)"; break; fi
        done
    fi
    if nerl_is_macos && [ "${NERLNET_HW_NO_BREW:-0}" != 1 ]; then
        v="$(nerl_brew_prefix onnxruntime 2>/dev/null || true)"
        if [ -n "$v" ] && nerl_onnx_dir_valid "$v"; then HW_ONNX_BREW="$v"; fi
    fi

    # Toolchain.
    HW_OTP="$(nerl_erlang_otp 2>/dev/null || true)"
    HW_CMAKE="$(nerl_cmake_version 2>/dev/null || true)"
    HW_CXX="$(nerl_cxx_version 2>/dev/null | cut -c1-60 || true)"
    HW_CARGO="$(nerl_find_cargo 2>/dev/null || true)"
    HW_BREW=""; if nerl_have brew; then HW_BREW="$(command -v brew)"; fi
    v="$(nerl_find_python 2>/dev/null || true)"
    HW_PYTHON=""; if [ -n "$v" ]; then HW_PYTHON="$(nerl_python_version "$v") ($v)"; fi
}

# ----------------------------------------------------------------------------
# Recommendation: fills the REC_* variables from HW_*
# ----------------------------------------------------------------------------
# REC_INFRA        torch | onnx | all | "" (nothing prebuilt for this platform)
# REC_TORCH        "" | download | pip | frompip   REC_TORCH_VARIANT / REC_TORCH_VERSION
# REC_ONNX         "" | download                   REC_ONNX_VARIANT / REC_ONNX_VERSION
# REC_JOBS         parallel build jobs that fit the memory
# REC_NOTES        newline separated explanations
nerl__rec_note() { REC_NOTES="${REC_NOTES:+$REC_NOTES
}$1"; }

# Newest pinned CUDA build of libtorch that the driver's CUDA version supports.
nerl_hw_torch_cuda_for_driver()
{
    local drv v
    [ -n "${1:-}" ] || return 1
    drv="$(nerl__cuda_num "$1")"
    for v in $NERLNET_HW_TORCH_CUDA_PINNED; do
        if [ "$(nerl__cuda_num "$v")" -le "$drv" ]; then echo "$v"; return 0; fi
    done
    return 1
}

# Total MB (download + installed) of the recommended backends.
nerl_hw_rec_need_mb()
{
    local t=0 a b
    if [ -n "$REC_TORCH" ] && [ "$REC_TORCH" != frompip ] && [ "$REC_TORCH" != keep ]; then
        read -r a b <<EOF
$(nerl_hw_size torch "$([ "$REC_TORCH" = pip ] && echo pip || echo "$REC_TORCH_VARIANT")")
EOF
        t=$((t + a + b))
    fi
    if [ -n "$REC_ONNX" ] && [ "$REC_ONNX" != keep ]; then
        read -r a b <<EOF
$(nerl_hw_size onnx "$REC_ONNX_VARIANT")
EOF
        t=$((t + a + b))
    fi
    echo "$t"
}

nerl_hw_recommend()
{
    REC_INFRA=""; REC_TORCH=""; REC_TORCH_VARIANT=""; REC_TORCH_VERSION="$(nerl_torch_default_version)"
    REC_ONNX=""; REC_ONNX_VARIANT=""; REC_ONNX_VERSION="$(nerl_onnx_default_version)"
    REC_NOTES=""; REC_JOBS="$(nerl_default_jobs)"
    local mem="${HW_MEM_MB:-0}" disk="${HW_DISK_PREFIX_MB:-0}" cuda drvnum

    case "$NERL_OS:$NERL_ARCH" in
        macos:arm64)
            REC_TORCH=download; REC_TORCH_VARIANT=mps
            REC_ONNX=download; REC_ONNX_VARIANT=coreml
            nerl__rec_note "Apple Silicon: libtorch with the Metal GPU (MPS) and ONNX Runtime with CoreML (GPU / Neural Engine)." ;;
        macos:x86_64)
            REC_TORCH=download; REC_TORCH_VARIANT=cpu
            REC_ONNX=download; REC_ONNX_VARIANT=cpu
            if [ "$HW_ROSETTA" = 1 ]; then
                nerl__rec_note "This terminal runs under Rosetta 2 on an Apple Silicon Mac: open a native (arm64) terminal and re-run to get the MPS / CoreML builds."
            else
                nerl__rec_note "Intel Mac: libtorch $REC_TORCH_VERSION and ONNX Runtime $REC_ONNX_VERSION are the last releases for x86_64 macOS (CPU)."
            fi ;;
        linux:x86_64)
            REC_TORCH=download; REC_TORCH_VARIANT=cpu
            REC_ONNX=download; REC_ONNX_VARIANT=cpu
            if [ -n "$HW_GPU_CUDA" ]; then
                if cuda="$(nerl_hw_torch_cuda_for_driver "$HW_GPU_CUDA")"; then
                    REC_TORCH_VARIANT="$cuda"
                    nerl__rec_note "NVIDIA ${HW_GPU_NAME:-GPU}: the driver supports CUDA $HW_GPU_CUDA, so libtorch's $cuda build (CUDA libraries included) is recommended."
                else
                    nerl__rec_note "NVIDIA ${HW_GPU_NAME:-GPU}: the driver supports only CUDA $HW_GPU_CUDA (libtorch needs >= 11.8) - CPU builds recommended; update the NVIDIA driver for GPU training."
                fi
                drvnum="$(nerl__cuda_num "$HW_GPU_CUDA")"
                if [ "$drvnum" -ge 130 ] && [ "${HW_CUDART:-0}" -ge 13 ] && [ "${HW_CUDNN:-0}" -ge 9 ]; then
                    REC_ONNX_VARIANT=cuda13
                elif [ "$drvnum" -ge 120 ] && [ "${HW_CUDART:-0}" = 12 ] && [ "${HW_CUDNN:-0}" -ge 9 ]; then
                    REC_ONNX_VARIANT=cuda12
                elif [ "$drvnum" -ge 120 ]; then
                    nerl__rec_note "ONNX Runtime's CUDA build needs the CUDA 12 runtime and cuDNN 9 installed on the system (not found: cudart ${HW_CUDART:-none}, cuDNN ${HW_CUDNN:-none}) - its CPU build is recommended; install them and re-run with --onnx cuda12."
                fi
            fi ;;
        linux:aarch64|linux:arm64)
            REC_ONNX=download; REC_ONNX_VARIANT=cpu
            if [ -n "$HW_TORCH_PIP" ]; then
                REC_TORCH=frompip; REC_TORCH_VARIANT=pip
                nerl__rec_note "Found torch in $(dirname "$(dirname "$HW_TORCH_PIP")") - its libtorch is used (--torch-from-pip)."
            else
                nerl__rec_note "Linux $NERL_ARCH: there is no official libtorch download. ONNX Runtime ($REC_ONNX_VERSION, aarch64) is recommended; for libtorch workers choose [2]/[4] (torch from pip into a private venv, ~1 GB) or use an existing build with --torch-root DIR."
            fi
            if [ -n "$HW_JETSON" ]; then
                nerl__rec_note "Jetson: for GPU training install NVIDIA's PyTorch for JetPack (docs.nvidia.com/deeplearning/frameworks/install-pytorch-jetson-platform), then re-run with --torch-from-pip."
            fi
            if [ -n "$HW_RPI" ]; then
                nerl__rec_note "Raspberry Pi: ONNX Runtime runs well on the CPU; the build is tuned for the Pi automatically (-DNERL_RASPI=ON)."
            fi ;;
        *)
            nerl__rec_note "No prebuilt libtorch or ONNX Runtime exists for $NERL_OS/$NERL_ARCH: bring your own with --torch-root DIR or --onnx-root DIR." ;;
    esac

    # Already configured for this checkout: keep it (no download), but say when the
    # configured build is not the one recommended for this hardware.
    local cur
    if [ -n "$REC_TORCH" ] && [ "$HW_TORCH_CONFIGURED" = 1 ]; then
        cur="$(nerl_torch_env_get TORCH_VARIANT 2>/dev/null || true)"
        if [ "$REC_TORCH" = download ] && [ -n "$cur" ] && [ "$cur" != "$REC_TORCH_VARIANT" ]; then
            nerl__rec_note "The configured libtorch is the $cur build; $REC_TORCH_VARIANT suits this machine better: choose Customize (or --torch $REC_TORCH_VARIANT --torch-force) to switch."
        fi
        REC_TORCH=keep
    fi
    if [ -n "$REC_ONNX" ] && [ "$HW_ONNX_CONFIGURED" = 1 ]; then
        cur="$(nerl_onnx_env_get ONNXRUNTIME_VARIANT 2>/dev/null || true)"
        if [ -n "$cur" ] && [ "$cur" != "$REC_ONNX_VARIANT" ]; then
            nerl__rec_note "The configured ONNX Runtime is the $cur build; the official $REC_ONNX_VARIANT build suits this machine better: choose Customize (or --onnx $REC_ONNX_VARIANT --onnx-force) to switch."
        fi
        REC_ONNX=keep
    fi

    # Little memory: building against libtorch needs ~2 GB per compiler job.
    if nerl_is_uint "$mem" && [ "$mem" -gt 0 ]; then
        if [ "$mem" -lt 2048 ] && [ "$REC_TORCH" = download ]; then
            REC_TORCH=""; REC_TORCH_VARIANT=""
            nerl__rec_note "Only $(nerl_hw_fmt_mb "$mem") of RAM: compiling the libtorch workers would likely run out of memory - ONNX Runtime only is recommended."
        fi
        if [ "$mem" -lt 6144 ]; then
            REC_JOBS=$((mem / 2048)); [ "$REC_JOBS" -ge 1 ] || REC_JOBS=1
            [ "$REC_JOBS" -le "$(nerl_default_jobs)" ] || REC_JOBS="$(nerl_default_jobs)"
        fi
    fi

    # Little disk: CUDA -> CPU libtorch -> ONNX Runtime only.
    if nerl_is_uint "$disk" && [ "$disk" -gt 0 ] && [ -n "$REC_TORCH$REC_ONNX" ]; then
        local reserve=2500   # Python venv, build tree, slack
        case "$REC_TORCH_VARIANT" in cu*)
            if [ $(( $(nerl_hw_rec_need_mb) + reserve )) -gt "$disk" ]; then
                REC_TORCH_VARIANT=cpu
                [ "$REC_ONNX_VARIANT" = cpu ] || REC_ONNX_VARIANT=cpu
                nerl__rec_note "Only $(nerl_hw_fmt_mb "$disk") free: the CUDA builds (~5 GB) do not fit - CPU builds recommended."
            fi ;;
        esac
        if [ -n "$REC_TORCH" ] && [ $(( $(nerl_hw_rec_need_mb) + reserve )) -gt "$disk" ]; then
            REC_TORCH=""; REC_TORCH_VARIANT=""
            nerl__rec_note "Only $(nerl_hw_fmt_mb "$disk") free on the install disk - ONNX Runtime only is recommended (the smallest setup)."
        fi
    fi

    if [ -n "$REC_TORCH" ] && [ -n "$REC_ONNX" ]; then REC_INFRA=all
    elif [ -n "$REC_TORCH" ]; then REC_INFRA=torch
    elif [ -n "$REC_ONNX" ]; then REC_INFRA=onnx; fi
}

# ----------------------------------------------------------------------------
# Presentation
# ----------------------------------------------------------------------------
nerl__hw_line() { printf '  %s%-14s%s %s\n' "$C_BOLD" "$1" "$C_RESET" "$2"; }

nerl_hw_print_detected()
{
    local s
    printf '%sDetected%s\n' "$C_BOLD" "$C_RESET"
    s="$HW_OS_NAME"
    case "$HW_OS_SUPPORT" in
        best-effort) s="$s ${C_YELLOW}(best effort: $HW_OS_NOTE)${C_RESET}" ;;
        unsupported) s="$s ${C_RED}(unsupported: $HW_OS_NOTE)${C_RESET}" ;;
        *) [ -n "$HW_OS_NOTE" ] && s="$s ${C_DIM}($HW_OS_NOTE)${C_RESET}" ;;
    esac
    nerl__hw_line "System" "$s"
    s="$HW_ARCH"
    if nerl_is_macos; then
        if [ "$HW_APPLE_SILICON" = 1 ]; then s="$s, Apple Silicon"; else s="$s, Intel"; fi
        [ "$HW_ROSETTA" = 1 ] && s="$s ${C_YELLOW}(running under Rosetta 2)${C_RESET}"
    fi
    nerl__hw_line "CPU" "$HW_CPU_MODEL - $HW_CPU_CORES cores ($s)"
    nerl__hw_line "Memory" "$( [ -n "$HW_MEM_MB" ] && nerl_hw_fmt_mb "$HW_MEM_MB" || echo unknown)"
    nerl__hw_line "Free disk" "$(nerl_hw_fmt_mb "${HW_DISK_PREFIX_MB:-0}") at $(nerl_prefix)$( [ "${HW_DISK_CACHE_MB:-}" != "${HW_DISK_PREFIX_MB:-}" ] && printf ', %s at the download cache' "$(nerl_hw_fmt_mb "${HW_DISK_CACHE_MB:-0}")")"
    if nerl_is_macos; then
        if [ "$HW_APPLE_SILICON" = 1 ]; then nerl__hw_line "GPU" "Apple GPU (Metal / MPS) + Neural Engine (CoreML)"; fi
    elif [ -n "$HW_GPU_NAME$HW_GPU_CUDA" ]; then
        s="${HW_GPU_NAME:-NVIDIA GPU}"
        [ -n "$HW_GPU_DRIVER" ] && s="$s, driver $HW_GPU_DRIVER"
        [ -n "$HW_GPU_CUDA" ] && s="$s, CUDA up to $HW_GPU_CUDA"
        nerl__hw_line "GPU" "$s"
        nerl__hw_line "CUDA libs" "runtime ${HW_CUDART:-not found}, cuDNN ${HW_CUDNN:-not found} ${C_DIM}(only ONNX Runtime's CUDA build needs them)${C_RESET}"
    else
        nerl__hw_line "GPU" "${C_DIM}no NVIDIA GPU (nvidia-smi not found)${C_RESET}"
    fi
    [ -n "$HW_JETSON" ] && nerl__hw_line "Board" "NVIDIA Jetson ($HW_JETSON)"
    [ -n "$HW_RPI" ] && nerl__hw_line "Board" "$HW_RPI"
    nerl__hw_line "libtorch" "${HW_TORCH_DESC:-${C_DIM}none installed${C_RESET}}$( [ -n "$HW_TORCH_PIP" ] && printf '; pip torch in %s' "$(dirname "$(dirname "$HW_TORCH_PIP")")")"
    nerl__hw_line "ONNX Runtime" "${HW_ONNX_DESC:-${C_DIM}none installed${C_RESET}}$( [ -n "$HW_ONNX_BREW" ] && printf '; Homebrew %s (CPU only)' "$HW_ONNX_BREW")"
    s="${HW_OTP:+OTP $HW_OTP}"
    if [ -z "$s" ]; then s="${C_YELLOW}not found${C_RESET}"
    elif nerl_is_uint "$HW_OTP" && [ "$HW_OTP" -lt "$NERLNET_OTP_MIN" ]; then s="$s ${C_RED}(too old, >= $NERLNET_OTP_MIN needed)${C_RESET}"
    elif nerl_is_uint "$HW_OTP" && [ "$HW_OTP" -lt "$NERLNET_OTP_RECOMMENDED" ]; then s="$s ${C_DIM}($NERLNET_OTP_RECOMMENDED recommended)${C_RESET}"; fi
    nerl__hw_line "Erlang" "$s"
    nerl__hw_line "Toolchain" "cmake ${HW_CMAKE:-${C_YELLOW}missing${C_RESET}} · ${HW_CXX:-${C_YELLOW}no C++ compiler${C_RESET}} · python ${HW_PYTHON:-${C_YELLOW}missing${C_RESET}}"
    nerl__hw_line "Rust" "${HW_CARGO:-${C_DIM}not found (desktop apps start from the checkout instead)${C_RESET}}"
}

# One line describing a backend choice with its sizes: nerl_hw_backend_text torch|onnx MODE VARIANT VERSION
nerl_hw_backend_text()
{
    local kind="$1" mode="$2" variant="$3" version="$4" a b label
    case "$kind:$mode" in
        torch:keep) printf 'keep libtorch %s (no download)' "$HW_TORCH_DESC"; return ;;
        onnx:keep) printf 'keep ONNX Runtime %s (no download)' "$HW_ONNX_DESC"; return ;;
        torch:frompip) printf 'use the torch of the Python environment (no download)'; return ;;
        torch:pip) read -r a b <<EOF
$(nerl_hw_size torch pip)
EOF
            printf 'torch %s from pip into a private venv (%s download, %s on disk)' "$version" "$(nerl_hw_fmt_mb "$a")" "$(nerl_hw_fmt_mb "$b")"; return ;;
        *:"") printf '%s' "${C_DIM}skip${C_RESET}"; return ;;
    esac
    read -r a b <<EOF
$(nerl_hw_size "$kind" "$variant")
EOF
    case "$kind:$variant" in
        torch:mps) label="Apple GPU / MPS" ;;
        torch:cpu|onnx:cpu) label="CPU" ;;
        torch:cu*) label="CUDA $(printf '%s' "${variant#cu}" | sed 's/\(.*\)\(.\)$/\1.\2/')" ;;
        onnx:coreml) label="CoreML + CPU" ;;
        onnx:cuda12) label="CUDA 12" ;;
        onnx:cuda13) label="CUDA 13" ;;
        onnx:training) label="CPU + Training API" ;;
        *) label="$variant" ;;
    esac
    if [ "$kind" = torch ]; then printf 'libtorch %s' "$version"; else printf 'ONNX Runtime %s' "$version"; fi
    printf ' (%s) - %s download, %s on disk' "$label" "$(nerl_hw_fmt_mb "$a")" "$(nerl_hw_fmt_mb "$b")"
}

nerl_hw_print_recommendation()
{
    printf '\n%sRecommended for this machine%s\n' "$C_BOLD" "$C_RESET"
    if [ -z "$REC_INFRA" ]; then
        nerl__hw_line "Backends" "${C_YELLOW}no prebuilt backend for $NERL_OS/$NERL_ARCH${C_RESET}"
    else
        nerl__hw_line "libtorch" "$(nerl_hw_backend_text torch "$REC_TORCH" "$REC_TORCH_VARIANT" "$REC_TORCH_VERSION")"
        nerl__hw_line "ONNX Runtime" "$(nerl_hw_backend_text onnx "$REC_ONNX" "$REC_ONNX_VARIANT" "$REC_ONNX_VERSION")"
    fi
    if [ "$REC_JOBS" != "$(nerl_default_jobs)" ]; then nerl__hw_line "Build jobs" "$REC_JOBS (limited by the memory)"; fi
    local n
    printf '%s\n' "$REC_NOTES" | while IFS= read -r n; do
        if [ -n "$n" ]; then printf '  %s%s%s %s\n' "$C_CYAN" "$S_INFO" "$C_RESET" "$n"; fi
    done
    return 0
}

# Machine readable dump (tests, --print-detection): KEY=VALUE lines.
nerl_hw_dump()
{
    local k
    for k in HW_OS HW_ARCH HW_OS_ID HW_OS_VERSION HW_OS_SUPPORT HW_APPLE_SILICON HW_ROSETTA \
             HW_CPU_CORES HW_MEM_MB HW_DISK_PREFIX_MB HW_GPU_NAME HW_GPU_DRIVER HW_GPU_CUDA HW_CUDART HW_CUDNN \
             HW_JETSON HW_RPI HW_TORCH_ROOT HW_TORCH_CONFIGURED HW_TORCH_PIP HW_ONNX_ROOT HW_ONNX_CONFIGURED HW_ONNX_BREW HW_OTP \
             REC_INFRA REC_TORCH REC_TORCH_VARIANT REC_TORCH_VERSION REC_ONNX REC_ONNX_VARIANT REC_ONNX_VERSION REC_JOBS; do
        eval "printf '%s=%s\n' \"\$k\" \"\${$k:-}\""
    done
}

# Variants offered by the customize menu on this platform (space separated).
nerl_hw_torch_variants()
{
    case "$NERL_OS:$NERL_ARCH" in
        macos:arm64) echo "mps" ;;
        macos:*) echo "cpu" ;;
        linux:x86_64) echo "cpu $NERLNET_HW_TORCH_CUDA_PINNED" ;;
        linux:aarch64|linux:arm64) echo "pip" ;;
        *) echo "" ;;
    esac
}

nerl_hw_onnx_variants()
{
    case "$NERL_OS:$NERL_ARCH" in
        macos:arm64) echo "coreml" ;;
        macos:*) echo "cpu" ;;
        linux:x86_64) echo "cpu cuda12 cuda13 training" ;;
        linux:aarch64|linux:arm64) echo "cpu training" ;;
        *) echo "" ;;
    esac
}
