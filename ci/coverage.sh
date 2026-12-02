#!/bin/sh
# Coverage of the language code (src/): the unit tests, and the integration tests running the
# binaries built with coverage, each binary writing its own .tix file through a wrapper. The
# counts are summed with hpc, then ci/coverage.py gives lines and branches per module, fails
# under 80 % of either, and records the figures the page shows in tests.json.
#
# Usage: ci/coverage.sh  (at the root, in the CI image; make coverage)
set -eu
out=build/coverage
rm -rf "$out" && mkdir -p "$out"
stack build --coverage --test --no-run-tests
bin=$(stack path --local-install-root)/bin
for name in glados glados-vm; do
    printf '#!/bin/sh\nHPCTIXFILE=%s/%s.tix exec %s/%s "$@"\n' "$PWD/$out" "$name" "$bin" "$name" > "$out/$name"
    chmod +x "$out/$name"
done
# Each suite's log is kept for the number of examples it ran, and shown.
suite() {
    log="$out/$1.log"
    shift
    "$@" > "$log" 2>&1 || { cat "$log"; exit 1; }
    cat "$log"
}
suite unit stack test --coverage glados:test:unit
# Stack clears its coverage files on the next run: the unit tests' counts are kept apart.
cp "$(find .stack-work -name unit.tix -path '*hpc*' | head -n 1)" "$out/unit.tix"
suite integration env GLADOS="$PWD/$out/glados" GLADOS_VM="$PWD/$out/glados-vm" stack test --coverage glados:test:integration
hpc sum --union --output="$out/all.tix" "$out/unit.tix" "$out/glados.tix" "$out/glados-vm.tix"
python3 ci/coverage.py "$out/all.tix" "$(dirname "$(find .stack-work/dist -name 'Glados.Cli.mix' | head -n 1)")" 80 \
    --record tests.json --suite unit="$out/unit.log" --suite integration="$out/integration.log"
