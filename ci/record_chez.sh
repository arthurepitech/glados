#!/bin/sh
# Records what Chez Scheme prints for every program of tests/golden/lisp, through
# tests/golden/driver.ss, in the pinned image of ci/chez/Dockerfile: standard
# output, error output and exit status, in tests/golden/chez/. CI records again and fails
# when the committed recording differs.
#
# Usage: ci/record_chez.sh
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
docker build -q -t glados-chez "$root/ci/chez" > /dev/null
exec docker run --rm --user "$(id -u):$(id -g)" -v "$root:/work" -w /work glados-chez sh -c '
    set -eu
    out=tests/golden/chez
    rm -rf "$out" && mkdir -p "$out"
    printf "Chez Scheme %s, %s\n" "$(scheme --version 2>&1)" "$REFERENCE_IMAGE" > "$out/RECORDED"
    for program in tests/golden/lisp/*.scm; do
        name=$(basename "$program" .scm)
        status=0
        scheme -q tests/golden/driver.ss < "$program" > "$out/$name.out" 2> "$out/$name.err" || status=$?
        echo "$status" > "$out/$name.code"
    done'
