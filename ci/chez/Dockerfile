# Chez Scheme 10, the reference of part 1's golden tests: Debian 13 pinned by digest, its
# packages by a snapshot of the Debian archive, so the version is the same on every machine.
ARG BASE=debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
ARG SNAPSHOT=20261123T000000Z
FROM ${BASE}
ARG BASE
ARG SNAPSHOT
ENV REFERENCE_IMAGE="${BASE}, Debian archive snapshot ${SNAPSHOT}"
# The snapshot fixes every package version: no per package pin needed.
# hadolint ignore=DL3008
RUN sed -i -e "s|^URIs: http://deb.debian.org/debian\$|URIs: http://snapshot.debian.org/archive/debian/${SNAPSHOT}|" \
        -e "s|^URIs: http://deb.debian.org/debian-security\$|URIs: http://snapshot.debian.org/archive/debian-security/${SNAPSHOT}|" \
        /etc/apt/sources.list.d/debian.sources \
    && apt-get -o Acquire::Check-Valid-Until=false -o Acquire::Retries=5 update -qq \
    && apt-get install -y -qq --no-install-recommends chezscheme >/dev/null \
    && rm -rf /var/lib/apt/lists/*
