# syntax=docker/dockerfile:1
#
# Nerlnet development image: Ubuntu 24.04, build tools, Erlang/OTP 28, rebar3.
#
# Nerlnet itself is NOT installed in the image (libtorch / ONNX Runtime are large
# and per user). Inside a container run the per-user installer, e.g.:
#
#   docker build -t nerlnet .
#   docker run --rm -it nerlnet
#   ./NerlnetInstall.sh --infra all --torch cpu --onnx cpu --system-deps skip --yes
#   ./NerlnetBuild.sh --infra all && nerlnet doctor
#
# The default user is the unprivileged `nerlnet` user (UID 1000 by default,
# override with --build-arg NERLNET_UID=$(id -u) to match bind mounts).
# Use `docker run --user root ...` for a root shell.

FROM ubuntu:24.04

ARG DEBIAN_FRONTEND=noninteractive

# Erlang/OTP from RabbitMQ's Launchpad PPA (Erlang Solutions publishes no OTP 28
# packages for Ubuntu 24.04). The key is fetched by its full fingerprint and the
# fingerprint is verified before apt trusts it.
ARG OTP_SERIES=28
ARG ERLANG_PPA_FINGERPRINT=B279943D2A549531E144B875F77F1EDA57EBB1CC

# rebar3 escript, pinned (scripts/lib/checksums.txt: rebar3-3.24.0)
ARG REBAR3_VERSION=3.24.0
ARG REBAR3_SHA256=d2d31cfb98904b8e4917300a75f870de12cb5167cd6214d1043e973a56668a54

ARG NERLNET_UID=1000

SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# System packages: the Ubuntu list of `./NerlnetInstall.sh --system-deps print`
# (C++17 compiler, make, cmake, git, curl, unzip, tar, pkg-config, python3 with venv,
# iproute2) plus gnupg / ca-certificates for the Erlang repository key.
# Versions follow the pinned ubuntu:24.04 release (no per-package pins).
# hadolint ignore=DL3008
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      build-essential cmake git curl ca-certificates gnupg unzip tar pkg-config \
      python3 python3-venv python3-pip iproute2 \
 && rm -rf /var/lib/apt/lists/*

# Erlang/OTP ${OTP_SERIES} (erlang-dev provides erl_nif.h for the NIFs); latest ${OTP_SERIES}.x of the PPA
# hadolint ignore=DL3008
RUN install -d -m 0755 /etc/apt/keyrings \
 && curl -fsSL "https://keyserver.ubuntu.com/pks/lookup?op=get&search=0x${ERLANG_PPA_FINGERPRINT}" -o /tmp/erlang-ppa.asc \
 && test "$(gpg --batch --with-colons --show-keys /tmp/erlang-ppa.asc | awk -F: '/^fpr:/ {print $10; exit}')" = "${ERLANG_PPA_FINGERPRINT}" \
 && gpg --batch --dearmor -o /etc/apt/keyrings/rabbitmq-erlang.gpg /tmp/erlang-ppa.asc \
 && rm -f /tmp/erlang-ppa.asc \
 && echo "deb [signed-by=/etc/apt/keyrings/rabbitmq-erlang.gpg] https://ppa.launchpadcontent.net/rabbitmq/rabbitmq-erlang-${OTP_SERIES}/ubuntu noble main" \
      > /etc/apt/sources.list.d/rabbitmq-erlang.list \
 && apt-get update \
 && apt-get install -y --no-install-recommends erlang-nox erlang-dev \
 && rm -rf /var/lib/apt/lists/* \
 && erl -noshell -eval 'io:format("Erlang/OTP ~s~n", [erlang:system_info(otp_release)]), halt().'

# rebar3 (checksum verified)
RUN curl -fsSL "https://github.com/erlang/rebar3/releases/download/${REBAR3_VERSION}/rebar3" -o /usr/local/bin/rebar3 \
 && echo "${REBAR3_SHA256}  /usr/local/bin/rebar3" | sha256sum -c - \
 && chmod 0755 /usr/local/bin/rebar3

# Unprivileged user (the image's default `ubuntu` user holds UID 1000)
RUN if id ubuntu >/dev/null 2>&1; then userdel -r ubuntu; fi \
 && useradd -l -m -u "${NERLNET_UID}" -s /bin/bash nerlnet

ENV RUNNING_IN_DOCKER=true \
    PATH=/home/nerlnet/.local/bin:${PATH}

# hadolint ignore=DL3066
USER nerlnet
WORKDIR /home/nerlnet/NErlNet
COPY --chown=nerlnet:nerlnet . /home/nerlnet/NErlNet

CMD ["/bin/bash"]
