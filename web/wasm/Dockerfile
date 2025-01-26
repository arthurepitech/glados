# GHC's WebAssembly backend, from ghc-wasm-meta pinned by commit: GHC 9.10 for wasm32-wasi (the
# compiler of the native build is 9.10.3 too), wasi-sdk, cabal and binaryen. Every archive its
# setup.sh downloads goes through verified-curl, which checks it against the hash autogen.json
# records for that commit, and refuses anything else. The build needs no package index (only
# the packages that ship with GHC), so setup.sh's last step, cabal update, is left out.
FROM debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0

ARG GHC_WASM_META=06c106b3e9c0fbed4376931773a4aee80c3f5698
ARG GHC_WASM_META_SHA256=b8229c97c21ab3bf968ad1f6cfc1e130bfd270e5739ebe3a5ace80919b7643a5

# The versions come from the Debian release of the image; the toolchain itself is pinned above.
# hadolint ignore=DL3008
RUN apt-get update -qq \
    && apt-get install -y -qq --no-install-recommends bash ca-certificates curl gcc jq libc6-dev make openssl python3 unzip xz-utils zstd >/dev/null \
    && rm -rf /var/lib/apt/lists/*

COPY verified-curl /usr/local/bin/verified-curl
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
RUN curl -fsSL -o /tmp/meta.tar.gz "https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta/-/archive/${GHC_WASM_META}/ghc-wasm-meta-${GHC_WASM_META}.tar.gz" \
    && echo "${GHC_WASM_META_SHA256}  /tmp/meta.tar.gz" | sha256sum -c - \
    && mkdir /tmp/meta && tar -xzf /tmp/meta.tar.gz -C /tmp/meta --strip-components=1 \
    && mkdir -p /opt/verified-bin && ln -s /usr/local/bin/verified-curl /opt/verified-bin/curl \
    && cd /tmp/meta \
    && sed -i '/wasm32-wasi-cabal" update$/d' setup.sh \
    && AUTOGEN=/tmp/meta/autogen.json PATH="/opt/verified-bin:$PATH" FLAVOUR=9.10 PREFIX=/opt/ghc-wasm ./setup.sh >/dev/null \
    && rm -rf /tmp/meta /tmp/meta.tar.gz /opt/ghc-wasm/nodejs /opt/ghc-wasm/wasmtime \
    && chmod -R a+rwX /opt/ghc-wasm/.cabal

ENV PATH="/opt/ghc-wasm/wasm32-wasi-cabal/bin:/opt/ghc-wasm/wasm32-wasi-ghc/bin:/opt/ghc-wasm/binaryen/bin:${PATH}" \
    LANG=C.UTF-8
