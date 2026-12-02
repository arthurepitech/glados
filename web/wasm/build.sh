#!/bin/sh
# Compiles glados to WebAssembly (a WASI command) from the same sources and cabal file as the
# native build, then lets binaryen shrink it. Runs in the image of web/wasm/Dockerfile, the
# repository mounted at /work; cabal reads web/wasm/cabal.project from where it runs.
set -eu
cd /work/web/wasm
wasm32-wasi-cabal build exe:glados
built=$(wasm32-wasi-cabal list-bin exe:glados)
mkdir -p ../src/wasm
wasm-opt -O2 --strip-debug --strip-producers "$built" -o ../src/wasm/glados.wasm
ls -l ../src/wasm/glados.wasm
