# Where CI builds, tests and checks GLaDOS: GHC 9.10.3, the compiler of the Stackage snapshot
# in stack.yaml, with Stack and cabal-install, pinned by digest. hlint and ormolu are the
# upstream release binaries, checked against their SHA-256. See ci/docker.sh.
FROM haskell:9.14.1-slim-bookworm@sha256:c81e5b148480cd1b72da75b948d49e513787b6f5f768de981a9ef81f82f55e17

ARG HLINT_VERSION=3.10
ARG HLINT_SHA256=ccabc8802a58154699a3583b8dddc5ea2e6d65753a62c45c0e80088ebb16b42b
ARG ORMOLU_VERSION=0.9.0.0
ARG ORMOLU_SHA256=367eb4969986504cf171f71f91e24ea5d7d9d97c41701e8e6eef9b642fd0d201

# The versions come from the Debian release of the image; the check records them.
# hadolint ignore=DL3008
RUN apt-get update -qq \
    && apt-get install -y -qq --no-install-recommends python3 unzip xz-utils \
    && rm -rf /var/lib/apt/lists/*

RUN curl -fsSL -o /tmp/hlint.tar.gz "https://github.com/ndmitchell/hlint/releases/download/v${HLINT_VERSION}/hlint-${HLINT_VERSION}-x86_64-linux.tar.gz" \
    && echo "${HLINT_SHA256}  /tmp/hlint.tar.gz" | sha256sum -c - \
    && mkdir -p /opt/hlint && tar -xzf /tmp/hlint.tar.gz -C /opt/hlint --strip-components=1 \
    && ln -s /opt/hlint/hlint /usr/local/bin/hlint \
    && curl -fsSL -o /tmp/ormolu.zip "https://github.com/tweag/ormolu/releases/download/${ORMOLU_VERSION}/ormolu-x86_64-linux.zip" \
    && echo "${ORMOLU_SHA256}  /tmp/ormolu.zip" | sha256sum -c - \
    && unzip -q /tmp/ormolu.zip -d /usr/local/bin && chmod 755 /usr/local/bin/ormolu \
    && rm /tmp/hlint.tar.gz /tmp/ormolu.zip

ENV LANG=C.UTF-8 LC_ALL=C.UTF-8
