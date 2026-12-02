#!/bin/sh
# Runs a shell command in the CI image (ci/env/Dockerfile): GHC 9.10.3, Stack, hlint and ormolu,
# pinned by digest and checksum. The repository is mounted at /work and the command runs as
# the calling user, so that what it writes stays the user's. Stack keeps its packages in
# build/stack-root, which CI caches between runs.
#
# Usage: ci/docker.sh COMMAND
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
docker build -q -t glados-ci "$root/ci/env" > /dev/null
base=$(sed -n 's/^FROM \([^ ]*\).*/\1/p' "$root/ci/env/Dockerfile")
commit=${GITHUB_SHA:-$(git -C "$root" rev-parse HEAD 2> /dev/null || echo unknown)}
mkdir -p "$root/build/stack-root"
# The image's GHC is the snapshot's: Stack uses it and never downloads another.
[ -f "$root/build/stack-root/config.yaml" ] || printf 'system-ghc: true\ninstall-ghc: false\n' > "$root/build/stack-root/config.yaml"
exec docker run --rm --user "$(id -u):$(id -g)" \
    -e HOME=/tmp -e CI="${CI:-}" -e STACK_ROOT=/work/build/stack-root \
    -e GITHUB_SHA="$commit" -e CHECK_IMAGE="$base" -v "$root:/work" -w /work \
    glados-ci sh -c "$1"
