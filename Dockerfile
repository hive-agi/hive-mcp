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
# SPDX-License-Identifier: LicenseRef-MITNC-1.1

FROM eclipse-temurin:21-jdk

ARG CLOJURE_VERSION=1.12.4.1618
# deps.edn fragment merged through -Sdeps at prep time and at boot.
# Empty keeps the bare core: no vessel, no code tools, in-memory KG.
ARG DEPS_OVERLAY=starter.deps.edn

LABEL org.opencontainers.image.title="hive-mcp"
LABEL org.opencontainers.image.description="Hive MCP server: agent coordination, memory and knowledge graph"
LABEL org.opencontainers.image.source="https://github.com/hive-agi/hive-mcp"
LABEL org.opencontainers.image.licenses="LicenseRef-MITNC-1.1"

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
