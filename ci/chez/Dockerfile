# Chez Scheme 10, the reference of part 1's golden tests: Debian 13 pinned by digest.
ARG BASE=debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
FROM ${BASE}
ARG BASE
ENV REFERENCE_IMAGE="${BASE}"
# hadolint ignore=DL3008
RUN apt-get -o Acquire::Retries=5 update -qq \
    && apt-get install -y -qq --no-install-recommends chezscheme >/dev/null \
    && rm -rf /var/lib/apt/lists/*
