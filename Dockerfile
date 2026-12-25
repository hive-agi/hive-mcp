# hive-mcp container image
#
# Runs the MCP server FROM SOURCE with the Clojure CLI, exactly as
# bin/hive-mcp-foss does on a workstation. There is no uberjar stage:
# hive-build ships jar/deploy tasks only, and the server composes its
# addons at boot from deps.edn plus an optional overlay (starter.deps.edn).
#
# Build:
#   docker build -t hive-mcp .                                   # starter pack
#   docker build --build-arg DEPS_OVERLAY= -t hive-mcp:core .    # bare core
#   docker build --build-arg DEPS_OVERLAY=cluster.deps.edn \
#     --secret id=m2settings,src=$HOME/.m2/settings.xml \
#     -t hive-mcp:cluster .                                      # cluster side
#
# Run:
#   docker run -p 7910:7910 -p 9999:9999 -p 7911:7911 -p 7912:7912 hive-mcp
#   docker run -e HIVE_PROFILE=k8s-minimal -e HIVE_HEAP=4g hive-mcp
#
# Private addons:
#   This image names public coordinates only. To add others, build a second
#   image FROM this one that copies its own overlay to /app, sets
#   HIVE_DEPS_OVERLAY to it, prepares it (`-P -M:mcp`, with the m2settings
#   secret below) and runs `clojure -Sdeps ... -X:mcp:aot-boot`. The last step
#   matters for addons published as AOT jars: their classes name protocol
#   interfaces of libraries that ship source only, and those interfaces exist
#   as class files only after the boot closure is compiled. The entrypoint
#   picks the compiled classes up by their stamp.
#
# Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
# SPDX-License-Identifier: AGPL-3.0-or-later

# ---- Common base: JDK, Clojure CLI, git, the non-root user ----
FROM eclipse-temurin:21-jdk AS base

ARG CLOJURE_VERSION=1.12.4.1618

# git: tools.deps git coordinates; lynx: hive-crawl HTML-to-text; curl: probes
RUN apt-get update \
    && apt-get install -y --no-install-recommends curl git lynx rlwrap \
    && rm -rf /var/lib/apt/lists/* \
    && curl -fsSLO https://download.clojure.org/install/linux-install-${CLOJURE_VERSION}.sh \
    && chmod +x linux-install-${CLOJURE_VERSION}.sh \
    && ./linux-install-${CLOJURE_VERSION}.sh \
    && rm linux-install-${CLOJURE_VERSION}.sh \
    && clojure -e "(clojure-version)"

# Non-root user; ~/.m2 and .cpcache below belong to it.
RUN groupadd -r hive && useradd -r -g hive -m -d /home/hive hive \
    && mkdir -p /app /home/hive/.config/hive-mcp /app/data \
    && chown -R hive:hive /app /home/hive

# ---- Toolchain: what a hive server on a workspace volume and its worker pods
# need, and no hive source. Both run this one image, so a tool a ling uses is
# at the same path on either side. Every download is pinned by version and
# checksum.
#   docker build --target toolchain -t hive-toolchain .
FROM base AS toolchain
LABEL org.opencontainers.image.title="hive-toolchain"
LABEL org.opencontainers.image.description="Clojure, Go and Rust toolchains for a hive server and its worker pods; no hive source"
LABEL org.opencontainers.image.source="https://github.com/hive-agi/hive-mcp"

ARG BABASHKA_VERSION=1.13.232
ARG BABASHKA_SHA256=37fac9e46e36c6675a91154f047c19d5924085c9f9b99c93f602db6c3671e571
ARG CLJW_VERSION=1.15.10
ARG CLJW_SHA256=cf018658b69086aeb999e3734ef63cd6700c365f59307c7ee751d61a010c90cd
ARG GO_VERSION=1.27.5
ARG GO_SHA256=174b28eaedab04ef98bf14ee72d24122d14f66fcde618c76028b61d9f88fff91
ARG KUBECTL_VERSION=1.34.0
ARG KUBECTL_SHA256=cfda68cba5848bc3b6c6135ae2f20ba2c78de20059f68789c090166d6abc3e2c
ARG RUSTUP_VERSION=1.29.4
ARG RUSTUP_SHA256=dd881cd289f588cae10e098b675fe77e2dc66cba7246a2ef2381f33a0f363c13
ARG RUST_VERSION=1.98.1

# gcc: cargo links through it; openssh-server: the tunnel sidecar; ripgrep: the
# grep tool; procps: ps and pkill in a worker.
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
         gcc jq libc6-dev make openssh-client openssh-server procps ripgrep unzip \
    && rm -rf /var/lib/apt/lists/* /etc/ssh/ssh_host_*

RUN set -eu; cd /tmp; \
    fetch() { curl -fsSL --retry 3 -o "$3" "$1"; echo "$2  $3" | sha256sum -c - >/dev/null; }; \
    gh=https://github.com; \
    fetch $gh/babashka/babashka/releases/download/v$BABASHKA_VERSION/babashka-$BABASHKA_VERSION-linux-amd64-static.tar.gz $BABASHKA_SHA256 bb.tgz; \
    tar -xzf bb.tgz -C /usr/local/bin bb; \
    fetch $gh/BuddhiLW/ClojureWasm/releases/download/v$CLJW_VERSION/cljw-linux-x86_64.tar.gz $CLJW_SHA256 cljw.tgz; \
    mkdir cljw; tar -xzf cljw.tgz -C cljw; \
    install -m 0755 "$(find cljw -type f -name cljw | head -n1)" /usr/local/bin/cljw; \
    fetch https://dl.k8s.io/release/v$KUBECTL_VERSION/bin/linux/amd64/kubectl $KUBECTL_SHA256 kubectl; \
    install -m 0755 kubectl /usr/local/bin/kubectl; \
    fetch https://go.dev/dl/go$GO_VERSION.linux-amd64.tar.gz $GO_SHA256 go.tgz; \
    tar -xzf go.tgz -C /usr/local; \
    ln -s /usr/local/go/bin/go /usr/local/go/bin/gofmt /usr/local/bin/; \
    fetch https://static.rust-lang.org/rustup/archive/$RUSTUP_VERSION/x86_64-unknown-linux-gnu/rustup-init $RUSTUP_SHA256 rustup-init; \
    chmod +x rustup-init; \
    RUSTUP_HOME=/usr/local/rustup CARGO_HOME=/usr/local/cargo \
      ./rustup-init -y -q --no-modify-path --profile minimal -c clippy,rustfmt --default-toolchain $RUST_VERSION; \
    ln -s /usr/local/cargo/bin/* /usr/local/bin/; \
    rm -rf /tmp/*

# CARGO_HOME stays the user's own: crates are cached there, never in the image.
ENV RUSTUP_HOME=/usr/local/rustup
USER hive
# Fails the build, not a pod, when a tool is missing or does not run.
RUN bb --version && cljw --version && kubectl version --client && go version \
    && cargo --version && rg --version | head -n1 && clojure -M -e '(clojure-version)' \
    && test -x /usr/sbin/sshd
CMD ["bash"]

# ---- The server image (default target) ----
FROM base
# deps.edn fragment merged through -Sdeps at prep time and at boot.
# Empty keeps the bare core: no vessel, no code tools, in-memory KG.
ARG DEPS_OVERLAY=starter.deps.edn

LABEL org.opencontainers.image.title="hive-mcp"
LABEL org.opencontainers.image.description="Hive MCP server: agent coordination, memory and knowledge graph"
LABEL org.opencontainers.image.source="https://github.com/hive-agi/hive-mcp"
LABEL org.opencontainers.image.licenses="AGPL-3.0-or-later"

WORKDIR /app
USER hive

# ---- Layer 1: dependency cache (changes rarely) ----
COPY --chown=hive:hive deps.edn VERSION version.edn starter.deps.edn cluster.deps.edn ./
ENV HIVE_DEPS_OVERLAY=${DEPS_OVERLAY}
# An overlay naming a private registry (cluster.deps.edn) needs a Maven
# settings.xml at PREP time only: the jars land in ~/.m2 and the boot resolves
# offline. It comes in as a BuildKit secret, so it is in no layer and no
# history; the symlink that points at it is removed in the same step.
#   docker build --secret id=m2settings,src=$HOME/.m2/settings.xml ...
RUN --mount=type=secret,id=m2settings,mode=0444,required=false \
    mkdir -p /home/hive/.m2 \
    && if [ -f /run/secrets/m2settings ]; then \
         ln -sf /run/secrets/m2settings /home/hive/.m2/settings.xml; \
       fi \
    && if [ -n "$HIVE_DEPS_OVERLAY" ]; then \
         clojure -Sdeps "$(cat "$HIVE_DEPS_OVERLAY")" -P -M:mcp; \
       else \
         clojure -P -M:mcp; \
       fi \
    && rm -f /home/hive/.m2/settings.xml

# ---- Layer 2: source (changes often) ----
COPY --chown=hive:hive src/ src/
COPY --chown=hive:hive resources/ resources/
COPY --chown=hive:hive bin/docker-entrypoint.sh bin/docker-entrypoint.sh

# 7910 nREPL, 9999 WebSocket channel, 7911 Olympus, 7912 A2A gateway
EXPOSE 7910 9999 7911 7912

ENV HIVE_HEAP=2g
ENV HIVE_PROFILE=k8s-headless
# The socket channels default to loopback on a host; inside the container
# the network namespace is the boundary, so listen where EXPOSE can reach.
ENV HIVE_MCP_WS_CHANNEL_HOST=0.0.0.0
ENV HIVE_MCP_OLYMPUS_WS_HOST=0.0.0.0
ENV HIVE_MCP_CHANNEL_HOST=0.0.0.0

# nREPL is the first server up and the last down; a TCP probe on it is
# the readiness signal. bash /dev/tcp needs no extra package.
HEALTHCHECK --interval=30s --timeout=5s --start-period=120s --retries=3 \
  CMD bash -c ": < /dev/tcp/localhost/7910" || exit 1

# The JVM shutdown hook handles Olympus stop, coordinator marking and
# session auto-wrap on SIGTERM.
STOPSIGNAL SIGTERM

ENTRYPOINT ["/app/bin/docker-entrypoint.sh"]
