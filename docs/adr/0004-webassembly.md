# 4. The page runs the real binary

Status: accepted

## Context

The page must run the real interpreter, compiler and virtual machine, never an imitation in
JavaScript.

## Decision

- GHC's WebAssembly backend compiles the same sources and cabal file to a WASI command: GHC
  9.10 like the native build, from ghc-wasm-meta pinned by commit, every archive checked
  against the hash its `autogen.json` records (`web/wasm/Dockerfile`).
- browser_wasi_shim gives `glados.wasm` its arguments, its standard input, a directory with
  the program's file, and collects its outputs; each run is a worker, ended after twenty
  seconds, and a run is stopped past a megabyte of output, so a program that loops forever
  never freezes the page.
- The 9.10 flavour uses GMP for big integers. GMP is under the LGPL: the page names it with
  its licences and its source, and the source of GLaDOS and of this build are public, so the
  program can be rebuilt with another GMP.

## Consequences

Vitest runs `glados.wasm` in Node, through the same runner, on every program the native
tests check, and expects the same outputs.
